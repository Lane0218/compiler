#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "IRUtils.h"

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
        std::cout << "[LoopBodyExtract] 没有并行化分析信息，创建临时分析..." << std::endl;
        // 创建临时的并行化分析
        analysis = new ParallelizabilityInfo(function, passInfo);
        std::cout << "[LoopBodyExtract] 临时并行化分析创建完成" << std::endl;
    }

    std::cout << "\n========== [LoopBodyExtract] 并行化分析结果测试 ==========" << std::endl;
    std::cout << "[LoopBodyExtract] 成功获取并行化分析信息" << std::endl;
    std::cout << "[LoopBodyExtract] 分析对象地址: " << analysis << std::endl;

    // 获取所有分析结果进行测试
    const auto& allResults = analysis->getAllResults();
    std::cout << "[LoopBodyExtract] 总共分析了 " << allResults.size() << " 个循环" << std::endl;

    // 打印每个循环的分析结果
    for (const auto& [header, info] : allResults) {
        std::cout << "[LoopBodyExtract] 循环 " << header->getName() << ":" << std::endl;
        std::cout << "  - 可并行化: " << (info.isParallelizable ? "✓ 是" : "✗ 否") << std::endl;
        std::cout << "  - 策略: " << static_cast<int>(info.strategy) << std::endl;
        std::cout << "  - 选择层次: " << info.selectedLevel << std::endl;
        std::cout << "  - 收益分数: " << info.benefitScore << std::endl;
        std::cout << "  - 归纳变量数量: " << info.detailedInductionVars.size() << std::endl;
        // std::cout << "  - 归约变量数量: " << info.reductionVars.size() << std::endl;
        std::cout << "  - 归约变量数量: 已禁用" << std::endl;

        // 打印决策原因
        if (!info.reasons.empty()) {
            std::cout << "  - 决策原因:" << std::endl;
            for (const auto& reason : info.reasons) {
                std::cout << "    * " << reason << std::endl;
            }
        }
        std::cout << std::endl;
    }
    std::cout << "========================================================\n" << std::endl;

    // 获取函数中的所有循环
    LoopInfo* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取循环分析信息" << std::endl;
        return parallelLoops;
    }

    // 分析每个循环
    std::cout << "[LoopBodyExtract] 找到 " << loopInfo->loops.size() << " 个循环" << std::endl;
    for (Loop* loop : loopInfo->loops) {
        auto loopHeader = loop->header;
        std::cout << "[LoopBodyExtract] 分析循环头: " << (loopHeader ? loopHeader->getName() : "null") << std::endl;

        // 正确处理 optional 返回值
        std::optional<ParallelizationInfo> optParallelInfo = analysis->getLoopParallelizationInfo(loopHeader);

        if (optParallelInfo.has_value()) {
            const ParallelizationInfo& parallelInfo = optParallelInfo.value();
            std::cout << "[LoopBodyExtract] 循环 " << loopHeader->getName() << " 可并行化: "
                      << (parallelInfo.isParallelizable ? "是" : "否") << std::endl;

            // 只添加可并行化的循环
            if (parallelInfo.isParallelizable) {
                parallelLoops.push_back(parallelInfo);  // 使用 push_back
                std::cout << "[LoopBodyExtract] 添加可并行化循环: " << loopHeader->getName() << std::endl;
            }
        } else {
            std::cout << "[LoopBodyExtract] 循环 " << loopHeader->getName() << " 没有并行化信息" << std::endl;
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
    // 计算需要的存储空间
    size_t totalValues = inputs.size() + outputs.size();
    if (totalValues == 0) totalValues = 1; // 至少分配1个元素

    // 创建 void* 指针数组类型
    Type* voidPtrType = Type::getPointerType(Type::getVoidType());
    Type* arrayType = Type::getArrayType(voidPtrType, {totalValues});
    Type* arrayPtrType = Type::getPointerType(arrayType);  // 数组的指针类型

    // 创建全局变量
    std::string globalName = "loop_payload_" + std::to_string(globalPayloadCounter++);
    GlobalValue* globalVar = module->createGlobalValue(globalName, arrayPtrType);

    std::cout << "[LoopBodyExtract] 创建全局payload: " << globalName
              << " 大小: " << totalValues << " 个void*指针" << std::endl;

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
    entryBlock->createArgument(Type::getI32Type(), "induc_start");
    entryBlock->createArgument(Type::getI32Type(), "induc_end");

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
    if (!parallelInfo.detailedInductionVars.empty() && parallelInfo.detailedInductionVars[0].phi) {
        parameters.push_back(parallelInfo.detailedInductionVars[0].phi);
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
        Value* arrayIndex = ConstantValue::get(0);      // 数组基址索引
        Value* elementIndex = ConstantValue::get(static_cast<int>(i)); // 元素索引

        // 创建 GEP 指令访问 payload[0][i]
        std::vector<Value*> indices = {arrayIndex, elementIndex};
        Type* voidPtrType = Type::getPointerType(Type::getVoidType());
        Value* gep = builder.createGetElementPtrInst(voidPtrType, payload, indices);

        // 从 payload 加载 void* 指针
        Value* voidPtr = builder.createLoadInst(gep);

        // 转换为正确的类型并加载实际值
        Type* originalType = inputs[i]->getType();
        if (originalType->getKind() == Type::kPointer) {
            // 如果原始值是指针类型，直接使用（简化：假设类型兼容）
            valueMap[inputs[i]] = voidPtr;
        } else {
            // 如果原始值是值类型，需要转换为指针类型再加载
            // 简化实现：直接使用 void* 指针，假设类型兼容
            Value* actualValue = builder.createLoadInst(voidPtr);
            valueMap[inputs[i]] = actualValue;
        }

        std::cout << "[LoopBodyExtract] 从 payload[" << i << "] 加载参数" << std::endl;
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
    if (loopStart && loopEnd && !parallelInfo.detailedInductionVars.empty() && parallelInfo.detailedInductionVars[0].phi) {
        // 映射归纳变量
        valueMap[parallelInfo.detailedInductionVars[0].phi] = loopStart; // 简化：直接使用loopStart
    }

    // 4. 使用基本块移动功能复制循环体
    // 4.1 准备要移动的基本块列表
    std::vector<BasicBlock*> blocksToMove;
    Function* sourceFunc = parallelInfo.loop.header->getParent();

    for (BasicBlock* block : parallelInfo.loop.blocks) {
        // 跳过循环控制相关的块
        /*if (block == parallelInfo.loop.header) {   // 跳过头块
            continue;
        }

        // 跳过出口块（出口块通常不在循环内，但为了安全起见检查一下）
        bool isExitBlock = false;
        for (BasicBlock* exitBlock : parallelInfo.loop.exits) {
            if (block == exitBlock) {
                isExitBlock = true;
                break;
            }
        }
        if (isExitBlock) {
            continue;
        }*/

        blocksToMove.push_back(block);
        std::cout << "[LoopBodyExtract] 准备移动循环体块: " << block->getName() << std::endl;
    }

    // 4.2 如果有基本块需要移动，使用基本块移动功能
    if (!blocksToMove.empty() && sourceFunc != targetFunc) {
        std::cout << "[LoopBodyExtract] 使用基本块移动功能..." << std::endl;

        BasicBlockMoveRequest moveRequest;
        moveRequest.sourceFunc = sourceFunc;
        moveRequest.targetFunc = targetFunc;
        moveRequest.blocksToMove = blocksToMove;
        moveRequest.insertAfter = nullptr; // 插入到目标函数末尾
        moveRequest.preserveOrder = true;

        BasicBlockMoveResult moveResult = moveBasicBlocks(moveRequest);

        if (moveResult.success) {
            std::cout << "[LoopBodyExtract] 基本块移动成功，移动了 "
                      << moveResult.blockMap.size() << " 个基本块" << std::endl;

            // 合并值映射
            for (const auto& pair : moveResult.valueMap) {
                valueMap[pair.first] = pair.second;
            }
        } else {
            std::cout << "[LoopBodyExtract] 基本块移动失败: " << moveResult.errorMessage
                      << "，回退到指令级复制" << std::endl;

            // 回退到原有的指令级复制方式
            for (BasicBlock* block : blocksToMove) {
                std::cout << "[LoopBodyExtract] 复制循环体块: " << block->getName() << std::endl;
                auto insertPos = entryBlock->getInstructions().end();
                cloneInstructionsAt(block, entryBlock, insertPos, valueMap);
            }
        }
    } else {
        // 使用原有的指令级复制方式
        std::cout << "[LoopBodyExtract] 使用指令级复制方式..." << std::endl;
        for (BasicBlock* block : blocksToMove) {
            std::cout << "[LoopBodyExtract] 复制循环体块: " << block->getName() << std::endl;
            auto insertPos = entryBlock->getInstructions().end();
            cloneInstructionsAt(block, entryBlock, insertPos, valueMap);
        }
    }
    // 5. 将输出值存储到 payload（如果有输出）
    for (size_t i = 0; i < outputs.size(); ++i) {
        size_t outputOffset = inputs.size() + i;
        Value* arrayIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));

        // 创建 GEP 指令访问 payload[0][outputOffset]
        std::vector<Value*> indices = {arrayIndex, elementIndex};
        Type* voidPtrType = Type::getPointerType(Type::getVoidType());
        Value* gep = builder.createGetElementPtrInst(voidPtrType, payload, indices);

        // 获取计算出的输出值（从 valueMap 中查找）
        Value* outputValue = valueMap[outputs[i]];
        if (outputValue) {
            // 简化：直接存储指针值
            builder.createStoreInst(outputValue, gep);
            std::cout << "[LoopBodyExtract] 存储输出值到 payload[" << outputOffset << "]" << std::endl;
        } else {
            std::cout << "[LoopBodyExtract] 警告: 找不到输出值 " << i << std::endl;
        }
    }

    // 6. 添加返回指令
    builder.createReturnInst();

    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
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
        Value* arrayIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(i));

        // 创建 GEP 指令访问 payload[0][i]
        std::vector<Value*> indices = {arrayIndex, elementIndex};
        Type* voidPtrType = Type::getPointerType(Type::getVoidType());
        Value* gep = builder.createGetElementPtrInst(voidPtrType, payload, indices);

        // 存储参数值
        Value* inputValue = inputs[i];
        if (inputValue->getType()->getKind() == Type::kPointer) {
            // 如果是指针类型，直接存储
            builder.createStoreInst(inputValue, gep);
        } else {
            // 如果是值类型，需要先分配内存存储值，再存储地址
            Value* allocaInst = builder.createAllocaInst(inputValue->getType(), {}, "input_alloca");
            builder.createStoreInst(inputValue, allocaInst);
            builder.createStoreInst(allocaInst, gep);
        }

        std::cout << "[LoopBodyExtract] 存储输入参数到 payload[" << i << "]" << std::endl;
    }

    // 3. 准备循环边界参数
    auto incudtionInfo=parallelInfo.detailedInductionVars[0];
    Value* loopStart = incudtionInfo.initValue;  // 简化：从0开始
    Value* loopEnd = incudtionInfo.boundValue;  // 简化：固定结束值

    // 4. 创建函数调用
    std::vector<Value*> callArgs = {loopStart, loopEnd};
    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs);
    (void)callInst; // 避免未使用变量警告

    // 5. 从 payload 读取输出值（如果有）
    for (size_t i = 0; i < outputs.size(); ++i) {
        size_t outputOffset = inputs.size() + i;
        Value* arrayIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));

        // 创建 GEP 指令访问 payload[0][outputOffset]
        std::vector<Value*> indices = {arrayIndex, elementIndex};
        Type* voidPtrType = Type::getPointerType(Type::getVoidType());
        Value* gep = builder.createGetElementPtrInst(voidPtrType, payload, indices);

        // 从 payload 加载输出值
        Value* loadedPtr = builder.createLoadInst(gep);

        // 如果输出值是值类型，需要再次加载
        Type* outputType = outputs[i]->getType();
        Value* finalValue;
        if (outputType->getKind() == Type::kPointer) {
            finalValue = loadedPtr;
        } else {
            finalValue = builder.createLoadInst(loadedPtr);
        }

        // 替换原来的值的所有使用
        outputs[i]->replaceAllUsesWith(finalValue);

        std::cout << "[LoopBodyExtract] 从 payload[" << outputOffset << "] 读取输出值" << std::endl;
    }

    // 6. 删除原循环的所有块（除了 header，header 已经被修改为包含函数调用）
    removeLoopBlocks(parallelInfo);

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成" << std::endl;
}

void LoopBodyExtractPass::removeLoopBlocks(const ParallelizationInfo& parallelInfo) {
    // 收集要删除的循环块（除了 header，因为 header 现在包含函数调用）
    std::vector<BasicBlock*> blocksToRemove;

    for (BasicBlock* block : parallelInfo.loop.blocks) {
        if (block != parallelInfo.loop.header) {
            blocksToRemove.push_back(block);
        }
    }

    // 使用 IRUtils 中的安全删除函数
    for (BasicBlock* block : blocksToRemove) {
        std::cout << "[LoopBodyExtract] 删除循环块: " << block->getName() << std::endl;
        removeBasicBlockSafe(block);
    }

    std::cout << "[LoopBodyExtract] 删除了 " << blocksToRemove.size() << " 个循环块" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}

} // namespace IRpass
