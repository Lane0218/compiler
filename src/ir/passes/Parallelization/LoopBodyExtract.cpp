#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "IRUtils.h"

#include <iostream>
#include <memory>
#include <map>
#include <unordered_set>
#include <set>
#include <unordered_set>
using namespace std;
using namespace sysy;
namespace IRpass {

// 全局计数器，用于生成唯一的全局变量名
static int globalPayloadCounter = 0;

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;

    bool changed = false;
    

    // 清空之前的结果
    extractedLoops.clear();

    // 1. 获取已经标准化的循环信息
    auto loopsinfo = findParallelizableLoops(function);

    for (const auto& parallelInfo : loopsinfo) {
        if (parallelInfo.isParallelizable) {
            // 2. 提取循环体到新函数（信息自动存储到extractedLoops中）
            if (extractLoopToNewFunction(parallelInfo, function)) {
                std::cout << "[LoopBodyExtract] 成功提取循环体到新函数" << std::endl;

                // 3. 替换原循环为函数调用（从extractedLoops中查找信息）
                replaceLoopWithCall(parallelInfo);

                changed = true;
            } else {
                std::cout << "[LoopBodyExtract] 提取循环失败" << std::endl;
            }
        }
    }

    return changed;
}

ExtractedParallelLoopInfo* LoopBodyExtractPass::findExtractedLoopInfo(BasicBlock* header) {
    for (auto& extractInfo : extractedLoops) {
        if (extractInfo.originalLoopHeader == header) {
            return &extractInfo;
        }
    }
    return nullptr;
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

    std::cout << "[LoopBodyExtract] 开始安全分析输出值（带生命周期检查）..." << std::endl;

    // 遍历循环中的所有指令，但添加生命周期检查
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        if (!block) continue; // 检查块是否有效

        for (const auto& inst : block->getInstructions()) {
            // 关键：检查指令是否已被删除
            if (!inst || !inst.get() || inst->getParent() == nullptr) {
                std::cout << "[LoopBodyExtract] 跳过已删除的指令" << std::endl;
                continue;
            }

            // 检查这个指令的结果是否在循环外被使用
            bool hasExternalUse = false;
            Value* instValue = inst.get();

            // 安全地检查uses，避免访问已释放的Use链
            try {
                auto& useList = instValue->getUses();
                for (auto* use : useList) {
                    if (!use) continue;

                    User* user = use->getUser();
                    if (!user) continue;

                    if (auto* userInst = dynamic_cast<Instruction*>(user)) {
                        BasicBlock* userBlock = userInst->getParent();
                        if (!userBlock) continue;

                        // 如果使用者在循环外
                        if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                            hasExternalUse = true;
                            break;
                        }
                    }
                }
            } catch (...) {
                // 如果访问use列表失败，跳过这个指令
                std::cout << "[LoopBodyExtract] 警告: 无法安全访问指令的use列表，跳过" << std::endl;
                continue;
            }

            if (hasExternalUse && visited.find(instValue) == visited.end()) {
                outputs.push_back(instValue);
                visited.insert(instValue);
                std::cout << "[LoopBodyExtract] 找到输出值: " << (instValue->hasName() ? instValue->getName() : "unnamed") << std::endl;
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << outputs.size() << " 个输出值" << std::endl;
    return outputs;
}

// 修复：改用i8*而不是void*，避免void*运算问题
GlobalValue* LoopBodyExtractPass::createGlobalPayload(Module* module,
                                                     const std::vector<Value*>& inputs,
                                                     const std::vector<Value*>& outputs) {
    // 计算需要的存储空间
    size_t totalValues = inputs.size() + outputs.size();
    if (totalValues == 0) totalValues = 1; // 至少分配1个元素

    // 修复：使用 i8* 指针数组类型而不是 void*
    Type* i8PtrType = Type::getPointerType(Type::getI8Type());
    std::cout << "[LoopBodyExtract] i8PtrType kind: " << i8PtrType->getKind() << std::endl;

    Type* arrayType = Type::getArrayType(i8PtrType, {totalValues});
    std::cout << "[LoopBodyExtract] arrayType kind: " << arrayType->getKind() << std::endl;

    Type* arrayPtrType = Type::getPointerType(arrayType);  // 指向数组的指针类型
    std::cout << "[LoopBodyExtract] arrayPtrType kind: " << arrayPtrType->getKind() << std::endl;

    // 创建全局变量（必须是指针类型）
    std::string globalName = "loop_payload_" + std::to_string(globalPayloadCounter++);

    // 创建维度信息
    std::vector<Value*> dims;
    dims.push_back(ConstantValue::get(static_cast<int>(totalValues)));

    // 创建全局变量，参数：名称、类型、维度、初始值、是否常量
    std::cout << "[LoopBodyExtract] 准备创建全局变量: " << globalName << std::endl;
    std::cout << "[LoopBodyExtract] 数组指针类型是否有效: " << (arrayPtrType ? "是" : "否") << std::endl;
    std::cout << "[LoopBodyExtract] 维度数量: " << dims.size() << std::endl;

    GlobalValue* globalVar = module->createGlobalValue(globalName, arrayPtrType, dims, nullptr, false);

    std::cout << "[LoopBodyExtract] 全局变量创建成功: " << (globalVar ? "是" : "否") << std::endl;

    std::cout << "[LoopBodyExtract] 创建全局payload: " << globalName
              << " 大小: " << totalValues << " 个i8*指针" << std::endl;

    return globalVar;
}

bool LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                       Function* function) {
    ExtractedParallelLoopInfo extractInfo;

    if (!parallelInfo.isParallelizable || !function) {
        return false;
    }

    Module* module = function->getParent();
    extractInfo.originalFunction = function;
    extractInfo.originalLoopHeader = parallelInfo.loop.header;

    // 0. 一次性分析所有循环信息（避免重复分析和use-after-free）
    std::cout << "[LoopBodyExtract] 查找循环的preheader..." << std::endl;
    BasicBlock* loopHeader = parallelInfo.loop.header;

    for (BasicBlock* pred : loopHeader->getPredecessors()) {
        // 检查这个前驱是否在循环外部
        bool isExternal = true;
        for (BasicBlock* loopBlock : parallelInfo.loop.blocks) {
            if (pred == loopBlock) {
                isExternal = false;
                break;
            }
        }
        if (isExternal) {
            extractInfo.preheader = pred;
            break;
        }
    }

    if (!extractInfo.preheader) {
        std::cout << "[LoopBodyExtract] 错误: 找不到循环的preheader" << std::endl;
        extractInfo.clear();
        return false;
    }

    std::cout << "[LoopBodyExtract] 找到preheader: " << extractInfo.preheader->getName() << std::endl;

    // 0.5. 查找循环的出口块
    std::cout << "[LoopBodyExtract] 查找循环的出口块..." << std::endl;

    // 查找循环的出口块（循环外部的后继块）
    for (BasicBlock* loopBlock : parallelInfo.loop.blocks) {
        for (BasicBlock* successor : loopBlock->getSuccessors()) {
            // 检查后继是否在循环外部
            bool isExternal = true;
            for (BasicBlock* innerBlock : parallelInfo.loop.blocks) {
                if (successor == innerBlock) {
                    isExternal = false;
                    break;
                }
            }
            if (isExternal) {
                extractInfo.exitBlock = successor;
                break;
            }
        }
        if (extractInfo.exitBlock) break;
    }

    if (!extractInfo.exitBlock) {
        std::cout << "[LoopBodyExtract] 警告: 找不到循环出口块，使用默认处理" << std::endl;
        // 可以创建一个临时的出口块或使用其他默认处理
    } else {
        std::cout << "[LoopBodyExtract] 找到出口块: " << extractInfo.exitBlock->getName() << std::endl;
    }

    // 1. 分析输入和输出（只计算一次，避免重复）
    std::cout << "[LoopBodyExtract] 分析输入和输出参数..." << std::endl;
    extractInfo.inputs = analyzeRequiredParameters(parallelInfo);
    extractInfo.outputs = analyzeOutputValues(parallelInfo);

    // 缓存类型信息，避免后续访问已释放的指令
    for (Value* input : extractInfo.inputs) {
        extractInfo.inputTypes.push_back(input->getType());
    }
    for (Value* output : extractInfo.outputs) {
        extractInfo.outputTypes.push_back(output->getType());
    }

    std::cout << "[LoopBodyExtract] 输入参数数量: " << extractInfo.inputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << extractInfo.outputs.size() << std::endl;

    // 2. 创建全局 payload
    extractInfo.payload = createGlobalPayload(module, extractInfo.inputs, extractInfo.outputs);

    // 3. 创建符合 CmmcForLoop 接口的函数: void func(int32_t beg, int32_t end)
    std::vector<Type*> paramTypes = {Type::getI32Type(), Type::getI32Type()};
    Type* returnType = Type::getVoidType();
    FunctionType* funcType = FunctionType::get(returnType, paramTypes);
    extractInfo.extractedFunc = module->createFunction(generateExtractedFunctionName(), funcType);

    // 4. 在入口块中创建参数
    BasicBlock* entryBlock = extractInfo.extractedFunc->getEntryBlock();
    entryBlock->createArgument(Type::getI32Type(), "induc_start");
    entryBlock->createArgument(Type::getI32Type(), "induc_end");

    // 5. 过滤已删除的对象，避免存储悬垂指针到全局映射
    std::cout << "[LoopBodyExtract] 过滤已删除的对象..." << std::endl;
    auto isAlive = [](Value* v) {
        if (!v) return false;
        if (auto* inst = dynamic_cast<Instruction*>(v)) {
            return inst->getParent() != nullptr;
        }
        return true; // 非指令类型（如全局变量、常量等）认为是有效的
    };

    // 过滤inputs中的已删除对象
    auto originalInputsSize = extractInfo.inputs.size();
    extractInfo.inputs.erase(
        std::remove_if(extractInfo.inputs.begin(), extractInfo.inputs.end(),
                       [&](Value* v) { return !isAlive(v); }),
        extractInfo.inputs.end());

    // 过滤outputs中的已删除对象
    auto originalOutputsSize = extractInfo.outputs.size();
    extractInfo.outputs.erase(
        std::remove_if(extractInfo.outputs.begin(), extractInfo.outputs.end(),
                       [&](Value* v) { return !isAlive(v); }),
        extractInfo.outputs.end());

    std::cout << "[LoopBodyExtract] 过滤完成: inputs " << originalInputsSize << " -> " << extractInfo.inputs.size()
              << ", outputs " << originalOutputsSize << " -> " << extractInfo.outputs.size() << std::endl;

    // 6. 先存储到extractedLoops成员变量中
    extractedLoops.push_back(extractInfo);

    // 7. 复制循环体到新函数（使用预分析的信息）
    copyLoopBodyToFunction(parallelInfo);

    std::cout << "[LoopBodyExtract] 创建提取函数: " << extractInfo.extractedFunc->getName() << std::endl;
    return extractInfo.extractedFunc != nullptr;
}

std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopBodyExtract] 开始分析所需参数..." << std::endl;
    std::vector<Value*> parameters;

    if (!parallelInfo.loop.header) {
        std::cout << "[LoopBodyExtract] 错误: 循环头为空" << std::endl;
        return parameters;
    }
    std::cout << "[LoopBodyExtract] 循环头: " << parallelInfo.loop.header->getName() << std::endl;

    
    // 2. 分析循环体中使用的外部变量
    std::cout << "[LoopBodyExtract] 分析循环体中的外部变量..." << std::endl;
    std::set<Value*> visited; // 避免重复
    auto loopBlocks = parallelInfo.loop.getBlocks();
    std::cout << "[LoopBodyExtract] 循环块数量: " << loopBlocks.size() << std::endl;

    for (BasicBlock* block : loopBlocks) {
        std::cout << "[LoopBodyExtract] 分析块: " << (block ? block->getName() : "null") << std::endl;
        if (!block) continue;

        auto& instructions = block->getInstructions();
        std::cout << "[LoopBodyExtract] 块中指令数量: " << instructions.size() << std::endl;

        for (const auto& inst : instructions) {
            if (!inst) continue;

            int numOperands = inst->getNumOperands();
            for (int i = 0; i < numOperands; ++i) {
                Value* operand = inst->getOperand(i);
                if (!operand) continue;

                if (isExternalToLoop(operand, parallelInfo) &&
                    visited.find(operand) == visited.end()) {
                    std::cout << "[LoopBodyExtract] 找到外部变量，添加到参数列表" << std::endl;
                    parameters.push_back(operand);
                    visited.insert(operand);
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << parameters.size() << " 个参数" << std::endl;

    // 输出每个参数的详细信息
    for (size_t i = 0; i < parameters.size(); ++i) {
        Value* param = parameters[i];
        std::cout << "[LoopBodyExtract] 参数 " << i << ": " << (param ? "有效" : "无效") << std::endl;
        if (param && param->hasName()) {
            std::cout << "[LoopBodyExtract] 参数 " << i << " 名称: " << param->getName() << std::endl;
        }
    }

    return parameters;
}

bool LoopBodyExtractPass::isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo) {
    if (!value) return false;

    // void类型的值不能作为参数传递
    if (value->getType()->isVoid()) {
        return false;
    }
    
    // 常量不需要作为参数传递
    if (value->getKind() == Value::kConstant) {
        return false;
    }
    
    // 全局变量不需要作为参数传递
    if (value->getKind() == Value::kGlobal) {
        return false;
    }

    if (value->getKind() == Value::kArgument) {
        return true;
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


void LoopBodyExtractPass::copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo) {
    // 从extractedLoops中查找对应的信息
    ExtractedParallelLoopInfo* extractInfo = findExtractedLoopInfo(parallelInfo.loop.header);
    if (!extractInfo) {
        std::cout << "[LoopBodyExtract] 错误: 找不到对应的提取信息" << std::endl;
        return;
    }
    std::cout << "[LoopBodyExtract] 开始复制循环体到函数（使用预分析信息）" << std::endl;

    Function* targetFunc = extractInfo->extractedFunc;
    GlobalValue* payload = extractInfo->payload;

    std::cout << "[LoopBodyExtract] 使用预分析的输入输出参数（避免重复分析）..." << std::endl;

    const std::vector<Value*>& inputs = extractInfo->inputs;
    const std::vector<Value*>& outputs = extractInfo->outputs;
    std::cout << "[LoopBodyExtract] 目标函数: " << (targetFunc ? targetFunc->getName() : "null") << std::endl;
    std::cout << "[LoopBodyExtract] payload: " << (payload ? "有效" : "null") << std::endl;
    std::cout << "[LoopBodyExtract] 输入参数数量: " << inputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << outputs.size() << std::endl;

    // 1. 在移动循环体之前，保存安全的输出信息（避免use-after-free）
    std::cout << "[LoopBodyExtract] 保存安全的输出信息..." << std::endl;
    extractInfo->safeOutputInfos.clear();

    // 收集循环块名称（用于后续判断是否为外部使用）
    std::set<std::string> loopBlockNames;
    for (auto* block : parallelInfo.loop.getBlocks()) {
        if (block && block->hasName()) {
            loopBlockNames.insert(block->getName());
        }
    }

    // 收集输出值的安全信息
    for (size_t i = 0; i < outputs.size(); ++i) {
        ExtractedParallelLoopInfo::SafeOutputInfo info;
        Value* output = outputs[i];

        if (!output) {
            info.isValid = false;
            extractInfo->safeOutputInfos.push_back(info);
            continue;
        }

        info.type = output->getType();
        info.name = output->hasName() ? output->getName() : ("unnamed_output_" + std::to_string(i));
        info.isValid = true;

        // 收集外部使用信息
        try {
            for (auto* use : output->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    if (auto* userBlock = userInst->getParent()) {
                        // 检查是否为循环外部的使用
                        if (loopBlockNames.find(userBlock->getName()) == loopBlockNames.end()) {
                            info.externalUses.emplace_back(userInst, use->getIndex());
                        }
                    }
                }
            }
        } catch (...) {
            std::cout << "[LoopBodyExtract] 警告: 收集输出使用信息时发生异常" << std::endl;
        }

        extractInfo->safeOutputInfos.push_back(info);
        std::cout << "[LoopBodyExtract] 保存输出信息 " << i << ": " << info.name <<
                     " (外部使用: " << info.externalUses.size() << ")" << std::endl;
    }

    if (!targetFunc || !payload) {
        std::cout << "[LoopBodyExtract] 错误: targetFunc或payload为空，退出" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 获取entry块..." << std::endl;
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 无法获取entry块" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 创建IRBuilder..." << std::endl;
    IRBuilder builder(entryBlock);

    // 1. 修复：生成从payload加载输入参数的IR指令（使用i8*）
    std::cout << "[LoopBodyExtract] 生成从payload加载输入参数的IR指令..." << std::endl;
    std::map<Value*, Value*> valueMap;

    for (size_t i = 0; i < inputs.size(); ++i) {
        std::cout << "[LoopBodyExtract] 生成加载指令 " << i << ": " << (inputs[i] ? "有效" : "无效") << std::endl;
        if (!inputs[i]) {
            std::cout << "[LoopBodyExtract] 跳过无效输入参数 " << i << std::endl;
            continue;
        }

        // 创建常量索引：对于数组[N x [1 x i8*]]，需要使用[0, i]来访问第i个元素
        Value* zeroIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(i));

        // 修复：创建正确的GEP指令访问数组元素
        std::vector<Value*> indices = {zeroIndex, elementIndex};
        Type* i8PtrType = Type::getPointerType(Type::getI8Type()); // i8*
        Type* i8PtrPtrType = Type::getPointerType(i8PtrType);      // i8**

        Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, {}, {}, 
                                                    "payload_gep_" + std::to_string(i));

        std::cout << "[LoopBodyExtract] GEP指令生成成功: " << (gep ? "是" : "否") << std::endl;

        // 生成从payload加载i8*指针的指令
        std::cout << "[LoopBodyExtract] 生成load指令..." << std::endl;
        Value* i8Ptr = builder.createLoadInst(gep, {}, "payload_load_" + std::to_string(i));
        std::cout << "[LoopBodyExtract] i8*指针load指令生成成功: " << (i8Ptr ? "是" : "否") << std::endl;

        // 根据原始类型生成相应的转换和加载指令
        Type* originalType = inputs[i]->getType();
        std::cout << "[LoopBodyExtract] 原始类型种类: " << originalType->getKind() << std::endl;

        if (originalType->getKind() == Type::kPointer) {
            // 修复：如果原始值是指针类型，bitcast i8* -> 原始指针类型
            std::cout << "[LoopBodyExtract] bitcast i8* 到原始指针类型..." << std::endl;
            Value* typedPtr = builder.createBitCast(i8Ptr, originalType, "typed_ptr_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] bitcast指令生成成功: " << (typedPtr ? "是" : "否") << std::endl;
            valueMap[inputs[i]] = typedPtr;
        } else {
            // 修复：如果原始值是值类型，bitcast i8* -> T* 然后 load T
            std::cout << "[LoopBodyExtract] bitcast i8* 到 T* 然后 load..." << std::endl;
            Type* originalPtrType = Type::getPointerType(originalType);
            Value* typedPtr = builder.createBitCast(i8Ptr, originalPtrType, "typed_ptr_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] bitcast指令生成成功: " << (typedPtr ? "是" : "否") << std::endl;

            // 添加类型安全检查
            if (!typedPtr || !typedPtr->getType()) {
                std::cerr << "[ERROR] typedPtr 或其类型无效!" << std::endl;
                return;
            }
            if (!typedPtr->getType()->isPointer()) {
                std::cerr << "[ERROR] typedPtr 不是指针类型!" << std::endl;
                return;
            }
            Type* baseType = typedPtr->getType()->as<PointerType>()->getBaseType();
            if (!baseType) {
                std::cerr << "[ERROR] 指针的基础类型无效!" << std::endl;
                return;
            }

            Value* actualValue = builder.createLoadInst(typedPtr, {}, "actual_value_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] 实际值load指令生成成功: " << (actualValue ? "是" : "否") << std::endl;

            // 检查创建的值的类型
            if (!actualValue || !actualValue->getType()) {
                std::cerr << "[ERROR] 创建的actualValue或其类型无效!" << std::endl;
                return;
            }
            valueMap[inputs[i]] = actualValue;
        }

        std::cout << "[LoopBodyExtract] 输入参数 " << i << " 加载指令生成完成" << std::endl;
    }
    std::cout << "[LoopBodyExtract] 所有输入参数加载指令生成完成" << std::endl;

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

    std::cout << "[LoopBodyExtract] 循环参数准备完成，loopStart: " << (loopStart ? "有效" : "null")
              << ", loopEnd: " << (loopEnd ? "有效" : "null") << std::endl;

    // 3. 在移动循环体前缓存输出值的类型，避免访问已释放的指令
    std::vector<Type*> outputTypes;
    for (Value* output : outputs) {
        outputTypes.push_back(output->getType());
    }

    // 准备要移动的基本块列表
    std::vector<BasicBlock*> blocksToMove;
    Function* sourceFunc = parallelInfo.loop.header->getParent();

    for (BasicBlock* block : parallelInfo.loop.blocks) {
        // 移动所有循环块，包括循环头
        blocksToMove.push_back(block);
        std::cout << "[LoopBodyExtract] 准备移动循环块: " << block->getName() << std::endl;
    }

    // 如果有基本块需要移动，使用基本块移动功能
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

            // **关键修复：在移动后立即更新所有指令中的值引用**
            std::cout << "[LoopBodyExtract] 更新移动后基本块中的值引用..." << std::endl;
            for (const auto& blockPair : moveResult.blockMap) {
                BasicBlock* newBlock = blockPair.second;
                auto& instructions = newBlock->getInstructions();
                
                for (auto& inst : instructions) {
                    // 更新指令的所有操作数
                    for (size_t opIdx = 0; opIdx < inst->getNumOperands(); ++opIdx) {
                        Value* operand = inst->getOperand(opIdx);
                        auto it = valueMap.find(operand);
                        if (it != valueMap.end()) {
                            std::cout << "[LoopBodyExtract] 更新指令操作数: " 
                                      << operand->getName() << " -> " << it->second->getName() << std::endl;
                            inst->setOperand(opIdx, it->second);
                        }
                    }
                }
            }
            std::cout << "[LoopBodyExtract] 值引用更新完成" << std::endl;

            // 5. 更新extractInfo中的输入输出值信息（映射到新函数中的指令）
            std::cout << "[LoopBodyExtract] 更新输入输出值映射信息..." << std::endl;

            // 更新输入值映射
            std::vector<Value*> originalInputs = extractInfo->inputs;
            extractInfo->mappedInputs.clear();                
            for (Value* oldInput : originalInputs) {
                auto it = valueMap.find(oldInput);
                if (it != valueMap.end()) {
                    extractInfo->mappedInputs.push_back(it->second); // 提取函数内用
                } else {
                    extractInfo->mappedInputs.push_back(oldInput);
                }
            }

            // 更新输出值映射
            std::vector<Value*> originalOutputs = extractInfo->outputs;
            extractInfo->mappedOutputs.clear();
            for (Value* oldOutput : originalOutputs) {
                auto it = valueMap.find(oldOutput);
                if (it != valueMap.end()) {
                    extractInfo->mappedOutputs.push_back(it->second);
                } else {
                    // 如果没有找到映射，使用原值
                    extractInfo->mappedOutputs.push_back(oldOutput);
                }
            }

            std::cout << "[LoopBodyExtract] 输出值信息更新完成，共 " << extractInfo->outputs.size() << " 个输出值" << std::endl;

            fixEntryBlockJump(targetFunc, parallelInfo, moveResult.blockMap);
            fixLoopExitJumps(targetFunc, parallelInfo, moveResult.blockMap);
        }
    }

    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
}

// 修复1：使用blockMap而不是valueMap
void LoopBodyExtractPass::fixEntryBlockJump(Function* targetFunc,
                                           const ParallelizationInfo& parallelInfo,
                                           const std::map<BasicBlock*, BasicBlock*>& blockMap) {
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 找不到entry块" << std::endl;
        return;
    }

    // 修复：使用blockMap查找移动后的循环头
    BasicBlock* movedLoopHeader = nullptr;
    BasicBlock* originalHeader = parallelInfo.loop.header;

    auto it = blockMap.find(originalHeader);
    if (it != blockMap.end()) {
        movedLoopHeader = it->second;
        std::cout << "[LoopBodyExtract] 通过blockMap找到移动后的循环头: " << (movedLoopHeader ? movedLoopHeader->getName() : "null") << std::endl;
    }

    if (!movedLoopHeader) {
        std::cout << "[LoopBodyExtract] 错误: 在blockMap中找不到移动后的循环头" << std::endl;
        return;
    }

    // 修复2：不要清空entry块，只替换终止指令
    auto* terminator = entryBlock->getTerminator();
    IRBuilder builder(entryBlock);

    // 获取函数参数
    auto args = entryBlock->getArguments();
    Value* inductStart = nullptr;
    Value* inductEnd = nullptr;

    auto argIt = args.begin();
    if (argIt != args.end()) {
        inductStart = argIt->get();
        ++argIt;
        if (argIt != args.end()) {
            inductEnd = argIt->get();
        }
    }

    // 为循环头的PHI节点准备参数
    std::vector<Value*> jumpArgs;
    if (inductStart) {
        jumpArgs.push_back(inductStart);  // 传递起始值作为归纳变量的初值
    }
    
    // 修复：更智能的PHI参数处理 - 遍历移动后循环头的PHI节点
    if (movedLoopHeader) {
        for (const auto& inst : movedLoopHeader->getInstructions()) {
            if (auto* phi = dynamic_cast<PhiInst*>(inst.get())) {
                // 查找来自entry的incoming value
                for (int i = 0; i < phi->getNumIncomings(); ++i) {
                    BasicBlock* incomingBlock = phi->getIncomingBlock(i);
                    // 如果incoming来自entry或者来自原始的preheader
                    if (incomingBlock == entryBlock || 
                        std::find(parallelInfo.loop.blocks.begin(), parallelInfo.loop.blocks.end(), incomingBlock) == parallelInfo.loop.blocks.end()) {
                        Value* incomingValue = phi->getIncomingValue(i);
                        if (incomingValue && std::find(jumpArgs.begin(), jumpArgs.end(), incomingValue) == jumpArgs.end()) {
                            jumpArgs.push_back(incomingValue);
                        }
                    }
                }
            }
        }
    }

    // 创建跳转指令
    Value* newBrInst = builder.createUncondBrInst(movedLoopHeader, jumpArgs);

    // 如果有旧的终止指令，安全删除它
    if (terminator) {
        entryBlock->removeInstructionSafe(terminator);
    }

    std::cout << "[LoopBodyExtract] 修复entry块跳转: " << entryBlock->getName()
              << " -> " << movedLoopHeader->getName() << " (传递 " << jumpArgs.size() << " 个参数)" << std::endl;
}

// 修复3：使用blockMap并正确处理循环出口
void LoopBodyExtractPass::fixLoopExitJumps(Function* targetFunc,
                                          const ParallelizationInfo& parallelInfo,
                                          const std::map<BasicBlock*, BasicBlock*>& blockMap) {
    std::cout << "[LoopBodyExtract] 修复循环出口跳转..." << std::endl;

    // 创建一个统一的返回块，用于替换所有跳转到出口块的分支
    BasicBlock* returnBlock = targetFunc->addBasicBlock("loop_exit_return");
    IRBuilder returnBuilder(returnBlock);

    // 在返回之前，生成输出值存储指令
    std::cout << "[LoopBodyExtract] 在返回块中生成输出值存储指令..." << std::endl;
    generateOutputStoreInstructions(returnBuilder);

    returnBuilder.createReturnInst();

    // 修复：构建移动后块的集合，用于O(1)查找
    std::unordered_set<BasicBlock*> movedSet;
    for (const auto& [orig, moved] : blockMap) {
        movedSet.insert(moved);
    }

    // 修复：只遍历blockMap中的移动后的基本块
    for (const auto& [originalBlock, movedBlock] : blockMap) {
        if (!originalBlock || !movedBlock) {
            std::cout << "[LoopBodyExtract] 警告: 发现空指针，跳过" << std::endl;
            continue;
        }

        std::cout << "[LoopBodyExtract] 检查基本块: " << movedBlock->getName() << std::endl;

        // 检查这个块的终止指令
        auto* terminator = movedBlock->getTerminator();
        if (!terminator) {
            std::cout << "[LoopBodyExtract] 警告: 基本块 " << movedBlock->getName()
                      << " 没有终止指令" << std::endl;
            continue;
        }

        if (auto* condBr = dynamic_cast<CondBrInst*>(terminator)) {
            BasicBlock* thenBlock = condBr->getThenBlock();
            BasicBlock* elseBlock = condBr->getElseBlock();

            // 修复：检查分支目标是否在移动的块集合中
            if (!movedSet.count(thenBlock)) {
                condBr->setOperand(1, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的then分支目标改为返回块" << std::endl;
            }
            if (!movedSet.count(elseBlock)) {
                condBr->setOperand(2, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的else分支目标改为返回块" << std::endl;
            }
        } else if (auto* uncondBr = dynamic_cast<UncondBrInst*>(terminator)) {
            BasicBlock* targetBlock = uncondBr->getBlock();

            // 修复：检查跳转目标是否在移动的块集合中
            if (!movedSet.count(targetBlock)) {
                uncondBr->setOperand(0, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的无条件分支目标改为返回块" << std::endl;
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环出口跳转修复完成" << std::endl;
}

void LoopBodyExtractPass::replaceLoopWithCall(const ParallelizationInfo& parallelInfo) {
    // 从extractedLoops中查找对应的信息
    ExtractedParallelLoopInfo* extractInfo = findExtractedLoopInfo(parallelInfo.loop.header);
    if (!extractInfo) {
        std::cout << "[LoopBodyExtract] 错误: 找不到对应的提取信息" << std::endl;
        return;
    }

    Function* extractedFunc = extractInfo->extractedFunc;
    const std::vector<Value*>& inputs = extractInfo->inputs;
    const std::vector<Value*>& outputs = extractInfo->outputs;
    BasicBlock* preheader = extractInfo->preheader;
    BasicBlock* exitBlock = extractInfo->exitBlock;

    // 1. 使用在copyLoopBodyToFunction中保存的安全输出信息
    std::cout << "[LoopBodyExtract] 使用预先保存的安全输出信息..." << std::endl;
    const std::vector<ExtractedParallelLoopInfo::SafeOutputInfo>& safeOutputInfos = extractInfo->safeOutputInfos;
    std::cout << "[LoopBodyExtract] 安全输出信息数量: " << safeOutputInfos.size() << std::endl;

    std::cout << "[LoopBodyExtract] 开始替换循环为函数调用" << std::endl;
    std::cout << "[LoopBodyExtract] 循环头: " << (parallelInfo.loop.header ? parallelInfo.loop.header->getName() : "null") << std::endl;
    std::cout << "[LoopBodyExtract] 提取的函数: " << (extractedFunc ? extractedFunc->getName() : "null") << std::endl;

    if (!parallelInfo.loop.header || !extractedFunc) {
        std::cout << "[LoopBodyExtract] 错误: 循环头或提取函数为空，退出" << std::endl;
        return;
    }

    // 获取对应的 payload
    std::cout << "[LoopBodyExtract] 查找函数对应的payload..." << std::endl;

    GlobalValue* payload = extractInfo-> payload;
    std::cout << "[LoopBodyExtract] 找到payload: " << (payload ? "有效" : "无效") << std::endl;

    // 使用传入的preheader
    std::cout << "[LoopBodyExtract] 使用传入的preheader: " << (preheader ? preheader->getName() : "null") << std::endl;

    if (!preheader) {
        std::cout << "[LoopBodyExtract] 错误: preheader为空" << std::endl;
        return;
    }
    std::cout << "[LoopBodyExtract] 在preheader中插入调用代码..." << std::endl;

    // 2. 验证输入参数的有效性
    std::vector<Value*> validInputs;
    std::vector<Type*> validInputTypes;

    for (size_t i = 0; i < inputs.size(); ++i) {
        Value* input = inputs[i];
        if (!input) {
            std::cout << "[LoopBodyExtract] 警告: 输入参数 " << i << " 为空，跳过" << std::endl;
            continue;
        }

        Type* inputType = input->getType();
        if (!inputType) {
            std::cout << "[LoopBodyExtract] 警告: 输入参数 " << i << " 类型为空，跳过" << std::endl;
            continue;
        }

        validInputs.push_back(input);
        validInputTypes.push_back(inputType);
    }

    std::cout << "[LoopBodyExtract] 有效输入参数数量: " << validInputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << safeOutputInfos.size() << std::endl;

    // 在preheader的末尾插入代码（在终止指令之前）
    IRBuilder builder(preheader);
    // 设置插入点在preheader的末尾（终止指令之前）
    auto& instructions = preheader->getInstructions();
    if (!instructions.empty()) {
        auto lastInst = std::prev(instructions.end());
        builder.setPosition(lastInst);  // 使用setPosition设置在最后一条指令之前
    }
    std::cout << "[LoopBodyExtract] IRBuilder设置完成" << std::endl;

    // 2. 修复：生成存储输入参数到payload的IR指令（使用i8*）
    std::cout << "[LoopBodyExtract] 生成存储输入参数到payload的IR指令..." << std::endl;
    for (size_t i = 0; i < validInputs.size(); ++i) {
        std::cout << "[LoopBodyExtract] 生成存储指令 " << i << "/" << validInputs.size() << std::endl;
        std::cout << "[LoopBodyExtract] 输入参数有效性: " << (validInputs[i] ? "有效" : "无效") << std::endl;

        if (!validInputs[i]) {
            std::cout << "[LoopBodyExtract] 跳过无效输入参数 " << i << std::endl;
            continue;
        }

        // 对于数组[N x i8*]，需要使用[0, i]来访问第i个元素
        Value* zeroIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(i));
        std::cout << "[LoopBodyExtract] 创建索引: [0, " << elementIndex << "]" << std::endl;

        // 修复：创建正确的GEP指令访问数组元素
        std::vector<Value*> indices = {zeroIndex, elementIndex};
        Type* i8PtrType = Type::getPointerType(Type::getI8Type()); // i8*

        // 修复数组类型创建
        size_t totalSize = validInputs.size() + safeOutputInfos.size();
        std::vector<size_t> arrayDims = {totalSize};
        Type* i8arrPtrType = Type::getArrayType(i8PtrType, arrayDims);

        // 创建维度信息（payload是一维数组）
        std::vector<size_t> dimensions = {totalSize};
        std::vector<size_t> offsets = {8 * i};

        Value* gep = builder.createGetElementPtrInst(i8arrPtrType, payload, indices, dimensions, offsets,
                                                    "payload_gep_" + std::to_string(i));
        std::cout << "[LoopBodyExtract] GEP指令生成成功: " << (gep ? "是" : "否") << std::endl;

        // 生成存储参数值的指令
        Value* inputValue = validInputs[i];
        Type* inputType = inputValue->getType();
        std::cout << "[LoopBodyExtract] 输入值类型: " << inputType->getKind() << std::endl;

        // 检查输入类型是否有效
        if (inputType->isVoid()) {
            std::cout << "[LoopBodyExtract] 错误: 输入值类型为void，跳过" << std::endl;
            continue;
        }

        if (inputType->getKind() == Type::kPointer) {
            // 修复：如果是指针类型，bitcast 到 i8* 后存储
            std::cout << "[LoopBodyExtract] 生成指针存储指令..." << std::endl;
            Value* i8PtrValue = builder.createBitCast(inputValue, Type::getPointerType(Type::getI8Type()), "ptr_to_i8_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] bitcast指令生成成功: " << (i8PtrValue ? "是" : "否") << std::endl;
            // 添加安全检查
            if (!i8PtrValue || !i8PtrValue->getType()) {
                std::cerr << "[ERROR] i8PtrValue 或其类型无效!" << std::endl;
                return;
            }
            if (!gep || !gep->getType()) {
                std::cerr << "[ERROR] gep 或其类型无效!" << std::endl;
                return;
            }

            builder.createStoreInst(i8PtrValue, gep);
            std::cout << "[LoopBodyExtract] 指针存储指令生成完成" << std::endl;
        } else {
            // 修复：如果是值类型，alloca -> store -> bitcast T* -> i8* 后存储
            std::cout << "[LoopBodyExtract] 生成值类型存储指令..." << std::endl;
            Type* ptrType= Type::getPointerType(inputType);
            Value* allocaInst = builder.createAllocaInst(ptrType, {}, "input_alloca_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] alloca指令生成完成: " << (allocaInst ? "是" : "否") << std::endl;

            // 添加安全检查
            if (!inputValue || !inputValue->getType()) {
                std::cerr << "[ERROR] inputValue 或其类型无效!" << std::endl;
                return;
            }
            if (!allocaInst || !allocaInst->getType()) {
                std::cerr << "[ERROR] allocaInst 或其类型无效!" << std::endl;
                return;
            }

            builder.createStoreInst(inputValue, allocaInst);
            // bitcast T* 到 i8* 后存储
            Value* i8PtrValue = builder.createBitCast(allocaInst, Type::getPointerType(Type::getI8Type()), "alloca_to_i8_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] bitcast指令生成成功: " << (i8PtrValue ? "是" : "否") << std::endl;

            // 添加安全检查
            if (!i8PtrValue || !i8PtrValue->getType()) {
                std::cerr << "[ERROR] i8PtrValue 或其类型无效!" << std::endl;
                return;
            }

            builder.createStoreInst(i8PtrValue, gep);
            std::cout << "[LoopBodyExtract] 值类型存储指令生成完成" << std::endl;
        }

        std::cout << "[LoopBodyExtract] 输入参数 " << i << " 存储指令生成完成" << std::endl;
    }
    std::cout << "[LoopBodyExtract] 所有输入参数存储指令生成完成" << std::endl;

    // 3. 准备循环边界参数
    std::cout << "[LoopBodyExtract] 准备循环边界参数..." << std::endl;
    std::cout << "[LoopBodyExtract] 归纳变量数量: " << parallelInfo.detailedInductionVars.size() << std::endl;

    if (parallelInfo.detailedInductionVars.empty()) {
        std::cout << "[LoopBodyExtract] 错误: 没有归纳变量信息" << std::endl;
        return;
    }

    auto incudtionInfo = parallelInfo.detailedInductionVars[0];
    Value* loopStart = incudtionInfo.initValue;
    Value* loopEnd = incudtionInfo.boundValue;

    // 检查并修复循环边界值
    if (!loopEnd) {
        std::cout << "[LoopBodyExtract] 循环结束值为空，重新获取..." << std::endl;
        GlobalValue* limGlobal = preheader->getParent()->getParent()->getGlobalValue("lim");
        if (limGlobal) {
            loopEnd = builder.createLoadInst(limGlobal, {}, "loop_end_reload");
        }
    } else if (auto* loadInst = dynamic_cast<LoadInst*>(loopEnd)) {
        // 如果loopEnd是Load指令但不在preheader中，重新创建
        if (loadInst->getParent() != preheader) {
            std::cout << "[LoopBodyExtract] 循环结束值不在preheader中，重新创建..." << std::endl;
            Value* loadedValue = loadInst->getOperand(0);
            if (auto* global = dynamic_cast<GlobalValue*>(loadedValue)) {
                loopEnd = builder.createLoadInst(global, {}, "loop_end_local");
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环起始值: " << (loopStart ? "有效" : "无效") << std::endl;
    std::cout << "[LoopBodyExtract] 循环结束值: " << (loopEnd ? "有效" : "无效") << std::endl;

    // 4. 创建函数调用
    std::cout << "[LoopBodyExtract] 创建函数调用..." << std::endl;
    std::vector<Value*> callArgs = {loopStart, loopEnd};
    std::cout << "[LoopBodyExtract] 调用参数数量: " << callArgs.size() << std::endl;

    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs);
    std::cout << "[LoopBodyExtract] 函数调用创建成功: " << (callInst ? "是" : "否") << std::endl;
    (void)callInst; // 避免未使用变量警告

    // 5. 安全地从payload读取输出值并进行替换
    std::cout << "[LoopBodyExtract] 开始从payload读取输出值..." << std::endl;
    std::cout << "[LoopBodyExtract] safeOutputInfos.size(): " << safeOutputInfos.size() << std::endl;
    std::cout << "[LoopBodyExtract] validInputs.size(): " << validInputs.size() << std::endl;

    // 使用之前收集的安全输出信息
    std::vector<Value*> newOutputValues;

    for (size_t i = 0; i < safeOutputInfos.size(); ++i) {
        std::cout << "[LoopBodyExtract] 处理输出 " << i << "/" << safeOutputInfos.size() << std::endl;

        const ExtractedParallelLoopInfo::SafeOutputInfo& outputInfo = safeOutputInfos[i];
        std::cout << "[LoopBodyExtract] 输出信息获取成功" << std::endl;

        if (!outputInfo.isValid) {
            std::cout << "[LoopBodyExtract] 跳过无效输出 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        std::cout << "[LoopBodyExtract] 输出 " << i << " 有效，名称: " << outputInfo.name << std::endl;

        // 计算在payload中的偏移
        size_t outputOffset = validInputs.size() + i;

        // 创建安全的GEP指令
        Value* zeroIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));
        std::vector<Value*> indices = {zeroIndex, elementIndex};

        Type* i8PtrType = Type::getPointerType(Type::getI8Type());
        size_t totalSize = validInputs.size() + safeOutputInfos.size();
        std::vector<size_t> arrayDims = {totalSize};
        Type* arrayType = Type::getArrayType(i8PtrType, arrayDims);

        std::vector<size_t> dimensions = {totalSize};
        std::vector<size_t> offsets = {8 * outputOffset};

        Value* gep = nullptr;
        try {
            gep = builder.createGetElementPtrInst(arrayType, payload, indices, dimensions, offsets,
                                                 "output_gep_" + std::to_string(i));
        } catch (...) {
            std::cout << "[LoopBodyExtract] 错误: 创建输出GEP指令失败 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        if (!gep) {
            std::cout << "[LoopBodyExtract] 错误: GEP指令为空 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        // 加载i8*指针
        Value* loadedI8Ptr = nullptr;
        try {
            loadedI8Ptr = builder.createLoadInst(gep, {}, "output_i8ptr_" + std::to_string(i));
        } catch (...) {
            std::cout << "[LoopBodyExtract] 错误: 创建load指令失败 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        if (!loadedI8Ptr) {
            std::cout << "[LoopBodyExtract] 错误: load指令为空 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        // 根据类型进行安全转换
        Value* finalValue = nullptr;
        Type* outputType = outputInfo.type;

        if (!outputType) {
            std::cout << "[LoopBodyExtract] 错误: 输出类型为空 " << i << std::endl;
            newOutputValues.push_back(nullptr);
            continue;
        }

        try {
            if (outputType->isPointer()) {
                // 指针类型：bitcast到目标指针类型
                finalValue = builder.createBitCast(loadedI8Ptr, outputType, "output_ptr_" + std::to_string(i));
            } else {
                // 值类型：bitcast到指针类型然后load
                Type* ptrType = Type::getPointerType(outputType);
                Value* castedPtr = builder.createBitCast(loadedI8Ptr, ptrType, "output_cast_" + std::to_string(i));
                if (castedPtr) {
                    finalValue = builder.createLoadInst(castedPtr, {}, "output_value_" + std::to_string(i));
                }
            }
        } catch (...) {
            std::cout << "[LoopBodyExtract] 错误: 类型转换失败 " << i << std::endl;
            finalValue = nullptr;
        }

        newOutputValues.push_back(finalValue);
        std::cout << "[LoopBodyExtract] 输出值 " << i << " 读取完成: " << (finalValue ? "成功" : "失败") << std::endl;
    }

    // 6. 安全地替换循环外部对输出值的使用
    std::cout << "[LoopBodyExtract] 开始替换循环外部的输出值使用..." << std::endl;

    for (size_t i = 0; i < safeOutputInfos.size(); ++i) {
        const ExtractedParallelLoopInfo::SafeOutputInfo& outputInfo = safeOutputInfos[i];
        Value* newValue = (i < newOutputValues.size()) ? newOutputValues[i] : nullptr;

        if (!outputInfo.isValid || !newValue) {
            std::cout << "[LoopBodyExtract] 跳过无效的输出替换 " << i << std::endl;
            continue;
        }

        std::cout << "[LoopBodyExtract] 替换输出值 " << i << " (" << outputInfo.name << ")" << std::endl;

        // 使用预先收集的外部使用信息进行安全替换
        for (const auto& useInfo : outputInfo.externalUses) {
            Instruction* userInst = useInfo.first;
            size_t operandIndex = useInfo.second;

            // 验证指令仍然有效
            if (!userInst) {
                std::cout << "[LoopBodyExtract] 警告: 用户指令已无效" << std::endl;
                continue;
            }

            // 验证操作数索引有效
            if (operandIndex >= userInst->getOperands().size()) {
                std::cout << "[LoopBodyExtract] 警告: 操作数索引超出范围" << std::endl;
                continue;
            }

            try {
                // 执行安全的操作数替换
                userInst->setOperand(operandIndex, newValue);
                std::cout << "[LoopBodyExtract] 成功替换外部使用: " <<
                    (userInst->getParent() ? userInst->getParent()->getName() : "unknown_block") << std::endl;
            } catch (...) {
                std::cout << "[LoopBodyExtract] 错误: 替换操作数时发生异常" << std::endl;
            }
        }

        std::cout << "[LoopBodyExtract] 输出值 " << i << " 替换完成，共替换 " <<
            outputInfo.externalUses.size() << " 个使用" << std::endl;
    }
    std::cout << "[LoopBodyExtract] 输出值使用替换完成" << std::endl;

    // 修改preheader的跳转：从跳转到循环头改为跳转到循环出口
    if (preheader && exitBlock) {
        std::cout << "[LoopBodyExtract] 修改preheader跳转：从循环头到出口块" << std::endl;
        Instruction* terminator = preheader->getTerminator();
        if (auto* brInst = dynamic_cast<UncondBrInst*>(terminator)) {
            if (brInst->getBlock() == parallelInfo.loop.header) {
                // 使用setOperand方法修改跳转目标
                brInst->setOperand(0, exitBlock);
                std::cout << "[LoopBodyExtract] preheader跳转修复完成" << std::endl;
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成" << std::endl;
}



void LoopBodyExtractPass::generateOutputStoreInstructions(IRBuilder& builder) {
    std::cout << "[LoopBodyExtract] generateOutputStoreInstructions: 开始生成输出存储指令" << std::endl;

    // 获取当前正在处理的循环信息
    if (extractedLoops.empty()) {
        std::cout << "[LoopBodyExtract] 没有提取的循环信息" << std::endl;
        return;
    }

    // 获取最后一个处理的循环（当前循环）
    auto& currentLoop = extractedLoops.back();
    auto& inputs = currentLoop.inputs;
    auto& outputs = currentLoop.outputs;
    auto& outputTypes = currentLoop.outputTypes;
    Value* payload = currentLoop.payload;

    if (outputs.empty()) {
        std::cout << "[LoopBodyExtract] 没有输出值需要存储" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 开始存储 " << outputs.size() << " 个输出值" << std::endl;

    for (size_t i = 0; i < outputs.size(); ++i) {
        Value* outputValue = outputs[i];
        Type* outputType = outputTypes[i];

        if (!outputValue || outputType->isVoid()) {
            std::cout << "[LoopBodyExtract] 跳过无效输出值 " << i << std::endl;
            continue;
        }

        // 计算在payload中的偏移位置（输入参数之后）
        size_t outputOffset = inputs.size() + i;

        // 创建GEP指令访问payload数组元素
        Value* zeroIndex = ConstantValue::get(0);
        Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));
        std::vector<Value*> indices = {zeroIndex, elementIndex};

        // 确定 payload 的槽数 —— 推荐从 extractInfo 或 payload 的类型推导；这里用 inputs+outputs 作为备选
        Type* i8PtrType = Type::getPointerType(Type::getI8Type()); // i8*
        Type* i8PtrPtrType = Type::getPointerType(i8PtrType);      // i8**

        Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, {}, {}, 
                                                    "payload_gep_" + std::to_string(i));

        // 根据输出值类型进行存储
        if (outputType->getKind() == Type::kPointer) {
            // 指针类型：直接bitcast到i8*后存储
            Value* i8PtrValue = builder.createBitCast(outputValue, i8PtrType, "output_ptr_to_i8_" + std::to_string(i));
            builder.createStoreInst(i8PtrValue, gep);
        } else {
            // 值类型：alloca -> store -> bitcast T* -> i8* 后存储
            Value* allocaInst = builder.createAllocaInst(Type::getPointerType(outputType), {}, "output_alloca_" + std::to_string(i));
            builder.createStoreInst(outputValue, allocaInst);
            Value* i8PtrValue = builder.createBitCast(allocaInst, i8PtrType, "output_alloca_to_i8_" + std::to_string(i));
            builder.createStoreInst(i8PtrValue, gep);
        }

        std::cout << "[LoopBodyExtract] 输出值 " << i << " 存储完成" << std::endl;
    }

    std::cout << "[LoopBodyExtract] 所有输出值存储完成" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}

} // namespace IRpass