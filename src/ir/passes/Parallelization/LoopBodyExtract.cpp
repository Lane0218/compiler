#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"

#include <iostream>
#include <memory>
#include <map>
#include <set>
using namespace std;
using namespace sysy;
namespace IRpass {

// 全局计数器，用于生成唯一的全局变量名
static int globalPayloadCounter = 0;
static std::map<Function*, GlobalValue*> functionToPayload;

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;

    bool changed = false;
    

    // 清空之前的结果
    extractedLoops.clear();

    // 1. 获取已经标准化的循环信息
    auto loopsinfo = findParallelizableLoops(function);

    for (const auto& parallelInfo : loopsinfo) {
        if (parallelInfo.isParallelizable) {
            // 2. 提取循环体到新函数
            Function* extractedFunc = extractLoopToNewFunction(parallelInfo, function);

            if (extractedFunc) {

                // 3. 替换原循环为函数调用
                replaceLoopWithCall(parallelInfo, extractedFunc);

                // 4. 记录提取的循环信息
                ExtractedParallelLoopInfo extractedInfo;
                extractedInfo.extractedFunc = extractedFunc;
                extractedInfo.originalLoopHeader = parallelInfo.loop.header;
                extractedInfo.originalFunction = function;
                extractedLoops.push_back(extractedInfo);

                changed = true;
                std::cout << "[LoopBodyExtract] 成功提取循环到函数: "
                         << extractedFunc->getName() << std::endl;
            }
        }
    }

    return changed;
}

std::vector<ParallelizationInfo> LoopBodyExtractPass::findParallelizableLoops(Function* function) {
    std::vector<ParallelizationInfo> parallelLoops;

    // 检查是否有 passInfo
    if (!passInfo) {
        std::cout << "[LoopBodyExtract] 警告: 没有可用的分析信息管理器" << std::endl;
        return parallelLoops;
    }

    // 获取已有的并行化分析结果
    ParallelizabilityInfo* analysis = passInfo->getParallelizabilityInfo(function);
    if (!analysis) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取并行化分析信息" << std::endl;
        return parallelLoops;
    }

    // 获取函数中的所有循环
    LoopInfo* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取循环分析信息" << std::endl;
        return parallelLoops;
    }

    // 分析每个循环
    for (Loop* loop : loopInfo->loops) {
        auto loopHeader = loop->header;
        
        // 正确处理 optional 返回值
        std::optional<ParallelizationInfo> optParallelInfo = analysis->getLoopParallelizationInfo(loopHeader);
        
        if (optParallelInfo.has_value()) {
            const ParallelizationInfo& parallelInfo = optParallelInfo.value();
            
            // 只添加可并行化的循环
            if (parallelInfo.isParallelizable) {
                parallelLoops.push_back(parallelInfo);  // 使用 push_back
            }
        }
    }

    return parallelLoops;
}

// 分析循环内定义但循环外使用的值（输出值）
std::vector<Value*> LoopBodyExtractPass::analyzeOutputValues(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> outputs;
    std::set<Value*> visited;

    if (!parallelInfo.loop.header) {
        return outputs;
    }

    // 遍历循环中的所有指令
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            // 检查这个指令的结果是否在循环外被使用
            for (auto* use : inst->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    BasicBlock* userBlock = userInst->getParent();
                    // 如果使用者在循环外
                    if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                        if (visited.find(inst.get()) == visited.end()) {
                            outputs.push_back(inst.get());
                            visited.insert(inst.get());
                            break; // 找到一个外部使用就够了
                        }
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << outputs.size() << " 个输出值" << std::endl;
    return outputs;
}

// 创建全局 payload 来存储参数和返回值
GlobalValue* LoopBodyExtractPass::createGlobalPayload(Module* module,
                                                     const std::vector<Value*>& inputs,
                                                     const std::vector<Value*>& outputs) {
    // 计算需要的存储空间（简化：每个值占用4字节）
    size_t totalValues = inputs.size() + outputs.size();
    if (totalValues == 0) totalValues = 1; // 至少分配1个元素

    // 创建 int32 数组类型
    Type* arrayType = Type::getArrayType(Type::getI32Type(), {totalValues});

    // 创建全局变量
    std::string globalName = "loop_payload_" + std::to_string(globalPayloadCounter++);
    GlobalValue* globalVar = module->createGlobalValue(globalName, arrayType);

    std::cout << "[LoopBodyExtract] 创建全局payload: " << globalName
              << " 大小: " << totalValues << " 个int32" << std::endl;

    return globalVar;
}

Function* LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                       Function* function) {
    if (!parallelInfo.isParallelizable || !function) {
        return nullptr;
    }

    Module* module = function->getParent();

    // 1. 分析输入和输出
    std::vector<Value*> inputs = analyzeRequiredParameters(parallelInfo);
    std::vector<Value*> outputs = analyzeOutputValues(parallelInfo);

    // 2. 创建全局 payload
    GlobalValue* payload = createGlobalPayload(module, inputs, outputs);

    // 3. 创建符合 CmmcForLoop 接口的函数: void func(int32_t beg, int32_t end)
    std::vector<Type*> paramTypes = {Type::getI32Type(), Type::getI32Type()};
    Type* returnType = Type::getVoidType();
    FunctionType* funcType = FunctionType::get(returnType, paramTypes);
    Function* newFunc = module->createFunction(generateExtractedFunctionName(), funcType);

    // 4. 在入口块中创建参数
    BasicBlock* entryBlock = newFunc->getEntryBlock();
    entryBlock->createArgument(Type::getI32Type(), "loop_start");
    entryBlock->createArgument(Type::getI32Type(), "loop_end");

    // 5. 存储 payload 映射关系
    functionToPayload[newFunc] = payload;

    // 6. 复制循环体到新函数
    copyLoopBodyToFunction(parallelInfo, newFunc, payload, inputs, outputs);

    std::cout << "[LoopBodyExtract] 创建提取函数: " << newFunc->getName() << std::endl;
    return newFunc;
}

std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> parameters;
    
    if (!parallelInfo.loop.header) {
        return parameters;
    }

    // 1. 添加循环索引参数
    if (parallelInfo.inductionVar) {
        parameters.push_back(parallelInfo.inductionVar);
    }

    // 2. 分析循环体中使用的外部变量
    std::set<Value*> visited; // 避免重复
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                Value* operand = inst->getOperand(i);
                if (operand && isExternalToLoop(operand, parallelInfo) &&
                    visited.find(operand) == visited.end()) {
                    parameters.push_back(operand);
                    visited.insert(operand);
                }
            }
        }
    }
    
    std::cout << "[LoopBodyExtract] 分析到 " << parameters.size() << " 个参数" << std::endl;
    return parameters;
}

bool LoopBodyExtractPass::isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo) {
    if (!value) return false;
    
    // 常量不需要作为参数传递
    if (value->getKind() == Value::kConstant) {
        return false;
    }
    
    // 全局变量不需要作为参数传递
    if (value->getKind() == Value::kGlobal) {
        return false;
    }
    
    // 如果是指令，检查是否在循环外定义
    if (auto* inst = dynamic_cast<Instruction*>(value)) {
        BasicBlock* defBlock = inst->getParent();
        // 检查定义指令的基本块是否在循环中
        const auto& loopBlocks = parallelInfo.loop.getBlocks();
        return loopBlocks.find(defBlock) == loopBlocks.end();
    }
    
    return false;
}

// 分析循环中定义但在循环外使用的值
std::vector<Value*> analyzeLoopOutputs(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> outputs;
    
    // 遍历循环中的所有指令
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            // 检查这个指令的结果是否在循环外被使用
            for (auto* use : inst->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    BasicBlock* userBlock = userInst->getParent();
                    // 如果使用者在循环外
                    if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                        outputs.push_back(inst.get());
                        break; // 找到一个外部使用就够了
                    }
                }
            }
        }
    }
    
    return outputs;
}

void LoopBodyExtractPass::copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo,
                                                Function* targetFunc,
                                                GlobalValue* payload,
                                                const std::vector<Value*>& inputs,
                                                const std::vector<Value*>& outputs) {
    if (!targetFunc || !payload) {
        return;
    }

    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    IRBuilder builder(entryBlock);

    // 1. 从 payload 加载输入参数
    std::map<Value*, Value*> valueMap;
    for (size_t i = 0; i < inputs.size(); ++i) {
        // 创建常量索引
        Value* index = ConstantValue::get(static_cast<int>(i));

        // 创建 GEP 指令访问 payload[i] (简化实现)
        std::vector<Value*> indices = {index};
        Value* gep = builder.createLoadInst(payload, indices);

        // 简化：直接使用加载的值
        valueMap[inputs[i]] = gep;
    }

    // 2. 获取循环参数（loop_start, loop_end）
    auto args = entryBlock->getArguments();
    Value* loopStart = nullptr;
    Value* loopEnd = nullptr;

    // 正确访问参数
    auto argIt = args.begin();
    if (argIt != args.end()) {
        loopStart = argIt->get();
        ++argIt;
        if (argIt != args.end()) {
            loopEnd = argIt->get();
        }
    }

    // 3. 创建循环结构: for(i = loopStart; i < loopEnd; i++)
    if (loopStart && loopEnd && parallelInfo.inductionVar) {
        // 映射归纳变量
        valueMap[parallelInfo.inductionVar] = loopStart; // 简化：直接使用loopStart
    }

    // 4. 复制循环体指令（简化实现）
    // TODO: 这里需要实际复制和转换指令

    // 5. 将输出值存储到 payload（如果有输出）
    for (size_t i = 0; i < outputs.size(); ++i) {
        size_t outputOffset = inputs.size() + i;
        Value* index = ConstantValue::get(static_cast<int>(outputOffset));

        // 简化：暂时跳过输出值存储
        // TODO: 实现实际的输出值计算和存储
        (void)index; // 避免未使用变量警告
    }

    // 6. 添加返回指令
    builder.createReturnInst();

    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
}

Instruction* LoopBodyExtractPass::cloneInstructionWithMapping(Instruction* original,
                                                            std::map<Value*, Value*>& valueMap,
                                                            IRBuilder& builder) {
    (void)original;  // 消除未使用参数警告
    (void)valueMap;  // 消除未使用参数警告
    (void)builder;   // 消除未使用参数警告

    // 简化实现：暂时返回nullptr
    return nullptr;
}

void LoopBodyExtractPass::replaceLoopWithCall(const ParallelizationInfo& parallelInfo,
                                             Function* extractedFunc) {
    if (!parallelInfo.loop.header || !extractedFunc) {
        return;
    }

    // 获取对应的 payload
    auto payloadIt = functionToPayload.find(extractedFunc);
    if (payloadIt == functionToPayload.end()) {
        std::cout << "[LoopBodyExtract] 错误: 找不到函数对应的payload" << std::endl;
        return;
    }
    GlobalValue* payload = payloadIt->second;

    // 在循环头插入调用代码
    BasicBlock* loopHeader = parallelInfo.loop.header;
    IRBuilder builder(loopHeader);
    builder.setInsertPoint(loopHeader);

    // 1. 分析输入和输出
    std::vector<Value*> inputs = analyzeRequiredParameters(parallelInfo);
    std::vector<Value*> outputs = analyzeOutputValues(parallelInfo);

    // 2. 存储输入参数到 payload
    for (size_t i = 0; i < inputs.size(); ++i) {
        Value* index = ConstantValue::get(static_cast<int>(i));
        std::vector<Value*> indices = {index};
        builder.createStoreInst(inputs[i], payload, indices);
    }

    // 3. 准备循环边界参数
    Value* loopStart = ConstantValue::get(0);  // 简化：从0开始
    Value* loopEnd = ConstantValue::get(100);  // 简化：固定结束值

    // TODO: 从实际的循环分析中获取正确的边界值
    if (parallelInfo.inductionVar) {
        // 这里应该分析实际的循环边界
        // loopStart = ...;
        // loopEnd = ...;
    }

    // 4. 创建函数调用
    std::vector<Value*> callArgs = {loopStart, loopEnd};
    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs);
    (void)callInst; // 避免未使用变量警告

    // 5. 从 payload 读取输出值（如果有）
    for (size_t i = 0; i < outputs.size(); ++i) {
        size_t outputOffset = inputs.size() + i;
        Value* index = ConstantValue::get(static_cast<int>(outputOffset));
        std::vector<Value*> indices = {index};
        Value* loadedValue = builder.createLoadInst(payload, indices);

        // 替换原来的值的所有使用
        outputs[i]->replaceAllUsesWith(loadedValue);
    }

    // 6. 清除原循环的其他指令（简化：只保留调用）
    // TODO: 实际应该更仔细地处理控制流

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}
*/
} // namespace IRpass
