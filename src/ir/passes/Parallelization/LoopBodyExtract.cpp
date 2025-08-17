#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "IRUtils.h"

#include <iostream>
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
            // 2. 在提取循环体之前，保存 preheader 和 exit 信息
            BasicBlock* preheader = nullptr;
            BasicBlock* exitBlock = nullptr;
            BasicBlock* loopHeader = parallelInfo.loop.header;

                // 查找循环头的外部前驱作为 preheader
                std::cout << "[LoopBodyExtract] 循环头 " << loopHeader->getName() << " 有 "
                          << loopHeader->getPredecessors().size() << " 个前驱" << std::endl;
                for (BasicBlock* pred : loopHeader->getPredecessors()) {
                    // 检查这个前驱是否在循环内
                    bool isInLoop = parallelInfo.loop.blocks.count(pred) > 0;
                    std::cout << "[LoopBodyExtract] 前驱 " << pred->getName()
                              << " 是否在循环内: " << (isInLoop ? "是" : "否") << std::endl;
                    if (!isInLoop) {
                        preheader = pred;
                        std::cout << "[LoopBodyExtract] 选择 " << pred->getName() << " 作为 preheader" << std::endl;
                        break;
                    }
                }

                // 查找循环的出口块
                if (!parallelInfo.loop.exits.empty()) {
                    exitBlock = *parallelInfo.loop.exits.begin(); // 取第一个出口块
                    std::cout << "[LoopBodyExtract] 选择 " << exitBlock->getName() << " 作为 exit 块" << std::endl;
                } else {
                    std::cout << "[LoopBodyExtract] 警告: 没有找到循环出口块" << std::endl;
                }

                if (!preheader) {
                    std::cout << "[LoopBodyExtract] 错误: 找不到循环的 preheader" << std::endl;
                    continue;
                }

                std::cout << "[LoopBodyExtract] 找到 preheader: " << preheader->getName() << std::endl;

                // 3. 先替换原循环为函数调用（在基本块移动之前）
                // 创建提取函数的声明
                Module* module = function->getParent();
                std::vector<Type*> paramTypes = {Type::getI32Type(), Type::getI32Type()};
                Type* returnType = Type::getVoidType();
                FunctionType* funcType = FunctionType::get(returnType, paramTypes);
                Function* extractedFunc = module->createFunction(generateExtractedFunctionName(), funcType);

                // 替换循环为函数调用
                replaceLoopWithCallBeforeMove(parallelInfo, extractedFunc, preheader);

                // 4. 提取循环体到新函数
                bool success = extractLoopToNewFunction(parallelInfo, extractedFunc);

                if (success && extractedFunc) {

                    // 5. 记录提取的循环信息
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

std::vector<IRpass::ParallelizationInfo> LoopBodyExtractPass::findParallelizableLoops(Function* function) {
    std::vector<IRpass::ParallelizationInfo> parallelLoops;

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
    std::cout << "[LoopBodyExtract] 开始分析循环输出值..." << std::endl;
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        std::cout << "[LoopBodyExtract] 分析输出块: " << block->getName() << std::endl;
        for (const auto& inst : block->getInstructions()) {
            // 检查这个指令的结果是否在循环外被使用
            for (auto* use : inst->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    BasicBlock* userBlock = userInst->getParent();
                    // 如果使用者在循环外
                    if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                        if (visited.find(inst.get()) == visited.end()) {
                            std::string instName = inst->hasName() ? inst->getName() : "unnamed";
                            std::string userBlockName = userBlock ? userBlock->getName() : "null";
                            std::cout << "[LoopBodyExtract] 发现输出值: " << instName
                                      << " 被循环外块 " << userBlockName << " 使用" << std::endl;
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

    // 调试：打印每个输出值的详细信息
    for (size_t i = 0; i < outputs.size(); ++i) {
        Value* output = outputs[i];
        if (output) {
            std::string outputName = output->hasName() ? output->getName() : "unnamed";
            std::cout << "[LoopBodyExtract] 输出[" << i << "]: " << outputName
                      << " (类型: " << static_cast<int>(output->getKind()) << ")" << std::endl;
        } else {
            std::cout << "[LoopBodyExtract] 输出[" << i << "]: null" << std::endl;
        }
    }

    return outputs;
}

// 为每个变量创建对应类型的全局变量
GlobalValue* LoopBodyExtractPass::createGlobalPayload(Module* module, Function* targetFunc,
                                                     const std::vector<Value*>& inputs,
                                                     const std::vector<Value*>& outputs) {
    std::cout << "[LoopBodyExtract] 开始为变量创建全局变量..." << std::endl;

    // 为输入变量创建全局变量
    std::vector<GlobalValue*> inputGlobals;
    for (size_t i = 0; i < inputs.size(); ++i) {
        Value* inputVar = inputs[i];
        if (inputVar && inputVar->getType()) {
            std::string globalName = "input_global_" + std::to_string(globalPayloadCounter) + "_" + std::to_string(i);
            // 创建指向该类型的指针类型，并提供初始值
            Type* ptrType = Type::getPointerType(inputVar->getType());
            Value* initValue = nullptr;
            if (inputVar->getType()->isI32()) {
                initValue = ConstantValue::get(0);  // 整型初始值为0
            } else if (inputVar->getType()->isFloat()) {
                initValue = ConstantValue::get(0.0f);  // 浮点型初始值为0.0
            }
            GlobalValue* globalVar = module->createGlobalValue(globalName, ptrType, {}, initValue);
            inputGlobals.push_back(globalVar);
            std::cout << "[LoopBodyExtract] 创建输入全局变量: " << globalName
                      << " (指向类型: " << static_cast<int>(inputVar->getType()->getKind()) << ")" << std::endl;
        }
    }

    // 为输出变量创建全局变量
    std::vector<GlobalValue*> outputGlobals;
    GlobalValue* firstOutputGlobal = nullptr;
    for (size_t i = 0; i < outputs.size(); ++i) {
        Value* outputVar = outputs[i];
        if (outputVar && outputVar->getType()) {
            std::string globalName = "output_global_" + std::to_string(globalPayloadCounter) + "_" + std::to_string(i);
            // 创建指向该类型的指针类型，并提供初始值
            Type* ptrType = Type::getPointerType(outputVar->getType());
            Value* initValue = nullptr;
            if (outputVar->getType()->isI32()) {
                initValue = ConstantValue::get(0);  // 整型初始值为0
            } else if (outputVar->getType()->isFloat()) {
                initValue = ConstantValue::get(0.0f);  // 浮点型初始值为0.0
            }
            GlobalValue* globalVar = module->createGlobalValue(globalName, ptrType, {}, initValue);
            outputGlobals.push_back(globalVar);
            std::cout << "[LoopBodyExtract] 创建输出全局变量: " << globalName
                      << " (指向类型: " << static_cast<int>(outputVar->getType()->getKind()) << ")" << std::endl;

            // 记录第一个输出变量的全局变量
            if (i == 0) {
                firstOutputGlobal = globalVar;
            }
        }
    }

    // 存储全局变量映射
    extractedFunctionInputGlobals[targetFunc] = inputGlobals;
    extractedFunctionOutputGlobals[targetFunc] = outputGlobals;

    globalPayloadCounter++;

    // 如果没有变量，创建一个占位符
    if (inputs.empty() && outputs.empty()) {
        std::string globalName = "placeholder_global_" + std::to_string(globalPayloadCounter++);
        GlobalValue* globalVar = module->createGlobalValue(globalName, Type::getI32Type());
        std::cout << "[LoopBodyExtract] 创建占位符全局变量: " << globalName << std::endl;
        return globalVar;
    }

    std::cout << "[LoopBodyExtract] 全局变量创建完成，输入: " << inputGlobals.size()
              << " 个，输出: " << outputGlobals.size() << " 个" << std::endl;

    return firstOutputGlobal; // 返回第一个输出变量的全局变量（兼容性）
}

bool LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                   Function* extractedFunc) {
    if (!parallelInfo.isParallelizable || !extractedFunc) {
        return false;
    }

    // 1. 在入口块中创建参数
    BasicBlock* entryBlock = extractedFunc->getEntryBlock();
    entryBlock->createArgument(Type::getI32Type(), "induc_start");
    entryBlock->createArgument(Type::getI32Type(), "induc_end");

    // 1.1 移除entry块中默认创建的返回指令（如果有的话）
    auto& instructions = entryBlock->getInstructions();
    while (!instructions.empty()) {
        Instruction* lastInst = instructions.back().get();
        entryBlock->removeInstructionSafe(lastInst);
    }

    // 2. 复制循环体到新函数（延迟参数分析到移动之后）
    copyLoopBodyToFunction(parallelInfo, extractedFunc, nullptr, {}, {});

    std::cout << "[LoopBodyExtract] 提取函数完成: " << extractedFunc->getName() << std::endl;
    return true;
}

std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> parameters;

    if (!parallelInfo.loop.header) {
        return parameters;
    }

    std::cout << "[LoopBodyExtract] 开始分析循环外部依赖..." << std::endl;

    // 不添加PHI节点作为参数，PHI节点是循环内部的
    // 只分析真正的外部变量

    // 分析整个循环中使用的外部变量
    std::set<Value*> visited; // 避免重复
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        std::cout << "[LoopBodyExtract] 分析块: " << block->getName() << std::endl;
        for (const auto& inst : block->getInstructions()) {
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                Value* operand = inst->getOperand(i);
                if (operand && isExternalToLoop(operand, parallelInfo) &&
                    visited.find(operand) == visited.end()) {

                    // 排除PHI节点 - PHI节点不应该作为外部参数
                    if (operand->getKind() != Value::kPhi) {
                        parameters.push_back(operand);
                        visited.insert(operand);

                        std::string operandName = operand->hasName() ? operand->getName() : "unnamed";
                        std::cout << "[LoopBodyExtract] 发现外部依赖: " << operandName
                                  << " (类型: " << static_cast<int>(operand->getKind()) << ")" << std::endl;
                    }
                }
            }
        }
    }
    
    std::cout << "[LoopBodyExtract] 分析到 " << parameters.size() << " 个参数" << std::endl;

    // 调试：打印每个参数的详细信息
    for (size_t i = 0; i < parameters.size(); ++i) {
        Value* param = parameters[i];
        if (param) {
            std::string paramName = param->hasName() ? param->getName() : "unnamed";
            std::cout << "[LoopBodyExtract] 参数[" << i << "]: " << paramName
                      << " (类型: " << static_cast<int>(param->getKind()) << ")" << std::endl;
        } else {
            std::cout << "[LoopBodyExtract] 参数[" << i << "]: null" << std::endl;
        }
    }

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



void LoopBodyExtractPass::copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo,
                                                Function* targetFunc,
                                                GlobalValue* /* payload */,
                                                const std::vector<Value*>& /* inputs */,
                                                const std::vector<Value*>& /* outputs */) {
    if (!targetFunc) {
        return;
    }

    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    IRBuilder builder(entryBlock);

    // 1. 初始化值映射
    std::map<Value*, Value*> valueMap;

    // 2. 获取循环参数（loop_start, loop_end）
    // 注意：这些参数在当前实现中未直接使用，但保留以备将来扩展

    // 3. 使用基本块移动功能复制循环体
    // 3.1 准备要移动的基本块列表
    std::vector<BasicBlock*> blocksToMove;
    Function* sourceFunc = parallelInfo.loop.header->getParent();

    for (BasicBlock* block : parallelInfo.loop.blocks) {
        // 移动所有循环块，包括循环头
        blocksToMove.push_back(block);
        std::cout << "[LoopBodyExtract] 准备移动循环块: " << block->getName() << std::endl;
    }

    // 3.2 准备要复制（但不移动）的出口块列表
    std::vector<BasicBlock*> exitBlocksToCopy;
    for (BasicBlock* exitBlock : parallelInfo.loop.exits) {
        exitBlocksToCopy.push_back(exitBlock);
        std::cout << "[LoopBodyExtract] 准备复制出口块: " << exitBlock->getName() << std::endl;
    }

    // 3.1.5 在基本块移动之前分析参数和输出值
    std::cout << "[LoopBodyExtract] 在基本块移动前分析参数和输出值..." << std::endl;
    std::vector<Value*> preInputs = analyzeRequiredParameters(parallelInfo);
    std::vector<Value*> preOutputs = analyzeOutputValues(parallelInfo);

    std::cout << "[LoopBodyExtract] 移动前分析完成，输入参数: " << preInputs.size()
              << "，输出参数: " << preOutputs.size() << std::endl;

    // 3.1.6 立即创建全局变量并在exit块中添加load指令，然后执行替换
    if (!preOutputs.empty()) {
        std::cout << "[LoopBodyExtract] 立即处理输出值替换..." << std::endl;

        // 创建全局变量
        Module* module = targetFunc->getParent();
        GlobalValue* newPayload = createGlobalPayload(module, targetFunc, preInputs, preOutputs);
        functionToPayload[targetFunc] = newPayload;
        extractedFunctionInputs[targetFunc] = preInputs;
        extractedFunctionOutputs[targetFunc] = preOutputs;

        // 立即在exit块中添加load并替换使用
        replaceOutputValuesInOriginalFunctionImmediate(parallelInfo, targetFunc, preOutputs);
    }

    // 3.2 如果有基本块需要移动，使用基本块移动功能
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

            // 4. 使用移动前分析的参数信息创建payload
            std::cout << "[LoopBodyExtract] payload已在前面创建完成" << std::endl;

            // 4.4 复制出口块（不移动，只复制）
            copyExitBlocks(exitBlocksToCopy, targetFunc, valueMap);

            // 4.5 修复entry块，添加跳转到循环头
            fixEntryBlockJump(targetFunc, parallelInfo, valueMap);

            // 4.6 输出值替换已经在循环体提取之前完成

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

    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}

void LoopBodyExtractPass::replaceLoopWithCallBeforeMove(const ParallelizationInfo& parallelInfo,
                                                       Function* extractedFunc,
                                                       BasicBlock* preheader) {
    if (!parallelInfo.loop.header || !extractedFunc || !preheader) {
        return;
    }
    std::cout << "[LoopBodyExtract] 在基本块移动前替换循环为函数调用..." << std::endl;
    IRBuilder builder(preheader);
    // 在 preheader 的末尾插入（在跳转指令之前）
    auto& instructions = preheader->getInstructions();
    if (!instructions.empty()) {
        // 设置插入点在最后一条指令之前
        auto lastIt = instructions.end();
        --lastIt; // 指向最后一条指令
        builder.setPosition(lastIt);
    } else {
        builder.setInsertPoint(preheader);
    }

    // 准备循环边界参数（简化版本）
    Value* loopStart = nullptr;
    Value* loopEnd = nullptr;

    if (!parallelInfo.detailedInductionVars.empty()) {
        auto inductionInfo = parallelInfo.detailedInductionVars[0];
        loopStart = inductionInfo.initValue;  // 循环起始值
        loopEnd = inductionInfo.boundValue;   // 循环结束值
    }

    // 如果没有找到归纳变量信息，使用默认值
    if (!loopStart) {
        loopStart = ConstantValue::get(0);
    }
    if (!loopEnd) {
        loopEnd = ConstantValue::get(100);
    }

    // 创建函数调用
    std::vector<Value*> callArgs = {loopStart, loopEnd};
    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs);
    (void)callInst; // 避免未使用变量警告

    std::cout << "[LoopBodyExtract] 函数调用创建完成，稍后处理输出值替换" << std::endl;

    // 修改 preheader 的跳转，让它直接跳转到循环出口
    BasicBlock* exitBlock = nullptr;
    if (!parallelInfo.loop.exits.empty()) {
        exitBlock = *parallelInfo.loop.exits.begin(); // 使用第一个出口块
    }

    if (exitBlock) {
        // 移除 preheader 的最后一条跳转指令
        auto& instructions = preheader->getInstructions();
        if (!instructions.empty()) {
            Instruction* lastInst = instructions.back().get();
            if (lastInst->getKind() == Value::kBr || lastInst->getKind() == Value::kCondBr) {
                // 移除最后的跳转指令
                preheader->removeInstructionSafe(lastInst);
            }
        }
        // 重新设置插入点到preheader的末尾
        builder.setInsertPoint(preheader);

        // 添加新的跳转指令，直接跳转到出口块
        std::vector<Value*> emptyArgs;
        builder.createUncondBrInst(exitBlock, emptyArgs);

        std::cout << "[LoopBodyExtract] 修改 preheader 跳转到出口块: " << exitBlock->getName() << std::endl;
    }

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成（简化版本）" << std::endl;
}



void LoopBodyExtractPass::replaceOutputValuesInOriginalFunctionImmediate(const ParallelizationInfo& parallelInfo,
                                                                        Function* extractedFunc,
                                                                        const std::vector<Value*>& outputs) {
    std::cout << "[LoopBodyExtract] 立即处理输出值替换..." << std::endl;

    if (outputs.empty()) {
        std::cout << "[LoopBodyExtract] 没有输出值需要处理" << std::endl;
        return;
    }

    // 获取对应的全局变量
    auto outputGlobalsIt = extractedFunctionOutputGlobals.find(extractedFunc);
    if (outputGlobalsIt == extractedFunctionOutputGlobals.end()) {
        std::cout << "[LoopBodyExtract] 没有找到输出全局变量映射" << std::endl;
        return;
    }

    const auto& outputGlobals = outputGlobalsIt->second;

    // 找到exit块
    BasicBlock* exitBlock = nullptr;
    if (!parallelInfo.loop.exits.empty()) {
        exitBlock = *parallelInfo.loop.exits.begin();
    }

    if (!exitBlock) {
        std::cout << "[LoopBodyExtract] 没有找到exit块" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 在exit块 " << exitBlock->getName() << " 中立即添加load并替换" << std::endl;

    // 在exit块的开头插入load指令
    auto& instructions = exitBlock->getInstructions();
    BasicBlock::iterator insertPos = instructions.begin();
    IRBuilder builder(exitBlock, insertPos);

    // 为每个输出值创建load指令并立即替换使用
    for (size_t i = 0; i < outputs.size() && i < outputGlobals.size(); ++i) {
        Value* originalOutput = outputs[i];
        GlobalValue* outputGlobal = outputGlobals[i];

        if (originalOutput && outputGlobal) {
            // 从全局变量加载值
            Value* loadedValue = builder.createLoadInst(outputGlobal, {});

            std::string originalName = originalOutput->hasName() ? originalOutput->getName() : "unnamed";
            std::cout << "[LoopBodyExtract] 创建load指令: " << loadedValue->getName()
                      << " = load " << outputGlobal->getName() << std::endl;

            // 立即替换所有使用原输出值的地方
            originalOutput->replaceAllUsesWith(loadedValue);

            std::cout << "[LoopBodyExtract] 立即替换所有使用: " << originalName
                      << " -> " << loadedValue->getName() << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] 立即输出值替换完成" << std::endl;
}

void LoopBodyExtractPass::copyExitBlocks(const std::vector<BasicBlock*>& exitBlocks,
                                        Function* targetFunc,
                                        const std::map<Value*, Value*>& valueMap) {
    if (exitBlocks.empty()) {
        std::cout << "[LoopBodyExtract] 没有出口块需要复制" << std::endl;
        return;
    }

    for (BasicBlock* originalExitBlock : exitBlocks) {
        // 创建新的出口块
        std::string newBlockName = originalExitBlock->getName() + "_exit";
        BasicBlock* newExitBlock = targetFunc->addBasicBlock(newBlockName);

        IRBuilder builder(newExitBlock);

        // === 新增：将循环内计算的结果存储到对应的全局变量 ===
        auto outputGlobalsIt = extractedFunctionOutputGlobals.find(targetFunc);
        auto outputsIt = extractedFunctionOutputs.find(targetFunc);

        if (outputGlobalsIt != extractedFunctionOutputGlobals.end() &&
            outputsIt != extractedFunctionOutputs.end()) {

            const auto& outputGlobals = outputGlobalsIt->second;
            const auto& outputs = outputsIt->second;

            std::cout << "[LoopBodyExtract] 在exit块中找到 " << outputGlobals.size() << " 个输出全局变量" << std::endl;

            // 为每个输出值存储到对应的全局变量
            for (size_t i = 0; i < outputs.size() && i < outputGlobals.size(); ++i) {
                Value* originalOutput = outputs[i];
                GlobalValue* outputGlobal = outputGlobals[i];

                // 获取要存储的输出值（通过valueMap映射）
                Value* outputValue = nullptr;
                auto mapIt = valueMap.find(originalOutput);
                if (mapIt != valueMap.end()) {
                    outputValue = mapIt->second;
                } else {
                    outputValue = originalOutput;  // 如果没有映射，使用原值
                }

                if (outputValue && outputGlobal) {
                    // 直接将输出值存储到全局变量
                    builder.createStoreInst(outputValue, outputGlobal);
                    std::cout << "[LoopBodyExtract] 存储输出值到全局变量: " << outputGlobal->getName() << std::endl;
                }
            }
        } else {
            std::cout << "[LoopBodyExtract] 在exit块中没有找到对应的输出全局变量" << std::endl;
        }

        // 添加返回指令
        builder.createReturnInst();

        std::cout << "[LoopBodyExtract] 复制出口块: " << originalExitBlock->getName()
                  << " -> " << newBlockName << std::endl;
    }
}

void LoopBodyExtractPass::fixEntryBlockJump(Function* targetFunc,
                                           const ParallelizationInfo& parallelInfo,
                                           const std::map<Value*, Value*>& valueMap) {
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 找不到entry块" << std::endl;
        return;
    }

    // 找到移动后的循环头
    BasicBlock* movedLoopHeader = nullptr;
    BasicBlock* originalHeader = parallelInfo.loop.header;

    // 在目标函数中查找移动后的循环头
    for (auto& block : targetFunc->getBasicBlocks()) {
        if (block->getName().find(originalHeader->getName()) != std::string::npos &&
            block->getName().find("_moved") != std::string::npos) {
            movedLoopHeader = block.get();
            break;
        }
    }

    if (!movedLoopHeader) {
        std::cout << "[LoopBodyExtract] 错误: 找不到移动后的循环头" << std::endl;
        return;
    }

    // 移除entry块中的所有现有指令（包括返回指令）
    auto& instructions = entryBlock->getInstructions();
    while (!instructions.empty()) {
        Instruction* lastInst = instructions.back().get();
        entryBlock->removeInstructionSafe(lastInst);
    }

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

    IRBuilder builder(entryBlock);

    // === 新增：从全局payload加载循环外定义的变量 ===
    GlobalValue* payload = nullptr;
    auto payloadIt = functionToPayload.find(targetFunc);
    if (payloadIt != functionToPayload.end()) {
        payload = payloadIt->second;
        std::cout << "[LoopBodyExtract] 找到payload: " << payload->getName() << std::endl;

        // 获取输入参数列表
        auto inputsIt = extractedFunctionInputs.find(targetFunc);
        if (inputsIt != extractedFunctionInputs.end() && !inputsIt->second.empty()) {
            const auto& inputs = inputsIt->second;
            std::cout << "[LoopBodyExtract] 从payload加载 " << inputs.size() << " 个外部变量" << std::endl;

            // 为每个输入参数从payload加载
            for (size_t i = 0; i < inputs.size(); ++i) {
                Value* arrayIndex = ConstantValue::get(0);
                Value* elementIndex = ConstantValue::get(static_cast<int>(i));

                // 创建 GEP 指令访问 payload[0][i]
                std::vector<Value*> indices = {arrayIndex, elementIndex};
                Type* voidPtrType = Type::getPointerType(Type::getVoidType());
                Value* gep = builder.createGetElementPtrInst(voidPtrType, payload, indices);

                // 从payload加载值（payload存储的是void*指针）
                Value* loadedPtr = builder.createLoadInst(gep, {});
                (void)loadedPtr; // 避免未使用变量警告

                // 根据原始值的类型进行适当的加载
                Value* originalValue = inputs[i];
                if (originalValue) {
                    std::string valueName = originalValue->hasName() ? originalValue->getName() : "unnamed";
                    std::cout << "[LoopBodyExtract] 处理外部变量[" << i << "], 名称: "
                              << valueName << std::endl;

                } else {
                    std::cout << "[LoopBodyExtract] 警告: 外部变量[" << i << "] 为空指针" << std::endl;
                }
            }
        } else {
            std::cout << "[LoopBodyExtract] 没有找到需要加载的外部变量" << std::endl;
        }
    } else {
        std::cout << "[LoopBodyExtract] 没有找到对应的payload" << std::endl;
    }

    // 添加跳转到循环头的指令，并传递参数
    std::vector<Value*> jumpArgs;

    // 为循环头的PHI节点准备参数
    if (inductStart) {
        jumpArgs.push_back(inductStart);  // 传递起始值作为归纳变量的初值
    }
    if (!parallelInfo.detailedInductionVars.empty()) {
        // 添加其他PHI节点需要的初值（如累加器等）
        jumpArgs.push_back(ConstantValue::get(0));  // 累加器初值
        jumpArgs.push_back(inductStart ? inductStart : ConstantValue::get(0));  // 循环索引初值
    }

    builder.createUncondBrInst(movedLoopHeader, jumpArgs);

    std::cout << "[LoopBodyExtract] 修复entry块跳转: " << entryBlock->getName()
              << " -> " << movedLoopHeader->getName() << " (传递 " << jumpArgs.size() << " 个参数)" << std::endl;

    // 使用已有的归纳变量信息来修复PHI节点和比较指令
    if (inductStart && inductEnd && !parallelInfo.detailedInductionVars.empty()) {
        auto& inductionVar = parallelInfo.detailedInductionVars[0]; // 主归纳变量

        // 1. 修复归纳变量PHI节点的初值
        if (inductionVar.phi) {
            std::cout << "[LoopBodyExtract] 尝试修复PHI节点: " << inductionVar.phi->getName() << std::endl;

            // 通过valueMap找到移动后的PHI节点
            auto phiIt = valueMap.find(inductionVar.phi);
            if (phiIt != valueMap.end()) {
                auto* movedPhi = static_cast<Instruction*>(phiIt->second);
                std::cout << "[LoopBodyExtract] 找到移动后的PHI节点，操作数数量: " << movedPhi->getNumOperands() << std::endl;

                // 修改PHI节点的初值（来自entry块的值）
                for (int i = 0; i < movedPhi->getNumOperands(); i += 2) {
                    Value* incomingValue = movedPhi->getOperand(i);
                    Value* incomingBlock = movedPhi->getOperand(i + 1);
                    std::cout << "[LoopBodyExtract] PHI操作数[" << i << "]: value=" << incomingValue->getName()
                              << ", block=" << incomingBlock->getName() << std::endl;

                    if (incomingBlock->getName() == "entry") {
                        movedPhi->setOperand(i, inductStart);
                        std::cout << "[LoopBodyExtract] 修复归纳变量PHI初值: "
                                  << inductionVar.phi->getName() << " -> inductStart" << std::endl;
                        break;
                    }
                }
            } else {
                std::cout << "[LoopBodyExtract] 警告: 在valueMap中找不到PHI节点" << std::endl;
            }
        }

        // 2. 修复比较指令的边界值
        if (inductionVar.cmpInst) {
            // 通过valueMap找到移动后的比较指令
            auto cmpIt = valueMap.find(inductionVar.cmpInst);
            if (cmpIt != valueMap.end()) {
                auto* movedCmp = static_cast<Instruction*>(cmpIt->second);

                // 修改比较指令的边界值（通常是第二个操作数）
                if (movedCmp->getNumOperands() >= 2) {
                    Value* boundOperand = movedCmp->getOperand(1);
                    if (boundOperand == inductionVar.boundValue) {
                        movedCmp->setOperand(1, inductEnd);
                        std::cout << "[LoopBodyExtract] 修复循环边界: "
                                  << inductionVar.cmpInst->getName() << " -> inductEnd" << std::endl;
                    }
                }
            }
        }
    }
}

} // namespace IRpass
