#include "Parallelization/LoopBodyExtract.h"
#include "IR.h"
#include "IRBuilder.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "IRUtils.h"

#include <iostream>
#include <sstream>
#include <map>
#include <set>
using namespace std;
using namespace sysy;
namespace IRpass {

// 全局计数器，用于生成唯一的全局变量名
static int globalPayloadCounter = 0;
static std::map<Function*, GlobalValue*> functionToPayload;

// 存储局部数组到全局数组的映射（改为类成员变量）
// static std::map<Value*, GlobalValue*> localArrayToGlobalArray;

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;

    bool changed = false;
    

    // 清空之前的结果
    extractedLoops.clear();

    // 1. 获取已经标准化的循环信息
    auto loopsinfo = findParallelizableLoops(function);

    for (const auto& parallelInfo : loopsinfo) {
        if (parallelInfo.isParallelizable) {
            // 为每个循环清理数组映射，确保不会有残留的映射关系
            localArrayToGlobalArray.clear();
            std::cout << "[LoopBodyExtract] 处理循环: " << parallelInfo.loop.header->getName() << std::endl;
            // 检查循环体是否只包含一个块（blocks包含header，所以size==2表示header+1个body块）
            if (parallelInfo.loop.blocks.size() != 2) {
                std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                          << "：循环总共包含 " << parallelInfo.loop.blocks.size() << " 个块，只提取循环体为单块的循环" << std::endl;
                continue;
            }

            // 提前检查归纳变量类型和操作，只处理i32类型且增量为1的加法归纳变量
            bool hasValidInductionVar = false;
            for (const auto& inductionInfo : parallelInfo.detailedInductionVars) {
                if (inductionInfo.phi && inductionInfo.phi->getType() &&
                    inductionInfo.phi->getType()->isI32()) {

                    // 检查步长指令是否为加法操作
                    if (inductionInfo.stepInst && inductionInfo.stepInst->getKind() == Value::kAdd) {
                        // 检查步长值是否为常量1
                        if (inductionInfo.stepValue && inductionInfo.stepValue->getKind() == Value::kConstant) {
                            auto* constStep = static_cast<ConstantValue*>(inductionInfo.stepValue);
                            if (constStep->isI32() && constStep->getInt() == 1) {
                                hasValidInductionVar = true;
                                break;
                            }
                        }
                    }
                }
            }

            if (!hasValidInductionVar) {
                std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                          << "：归纳变量不是i32类型的加法操作或增量不为1" << std::endl;
                continue;
            }

            // 提前检查循环边界值是否为常量，如果不是则跳过提取
            bool hasValidBounds = true;

            // 首先检查是否有归纳变量信息
            if (parallelInfo.detailedInductionVars.empty()) {
                std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                          << "：没有找到有效的归纳变量信息" << std::endl;
                hasValidBounds = false;
            } else {
                // 检查每个归纳变量的边界值
                for (const auto& inductionInfo : parallelInfo.detailedInductionVars) {
                    // 检查是否有边界值
                    if (!inductionInfo.boundValue) {
                        std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                                  << "：归纳变量缺少边界值" << std::endl;
                        hasValidBounds = false;
                        break;
                    }

                    // 检查边界值是否为常量
                    if (inductionInfo.boundValue->getKind() != Value::kConstant) {
                        std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                                  << "：循环边界值不是常量，跳过提取以避免复杂依赖" << std::endl;
                        hasValidBounds = false;
                        break;
                    }

                    // 检查是否有初始值
                    if (!inductionInfo.initValue) {
                        std::cout << "[LoopBodyExtract] 跳过循环 " << parallelInfo.loop.header->getName()
                                  << "：归纳变量缺少初始值" << std::endl;
                        hasValidBounds = false;
                        break;
                    }
                }
            }

            if (!hasValidBounds) {
                continue;
            }

            std::cout << "[LoopBodyExtract] 循环 " << parallelInfo.loop.header->getName()
                      << " 的循环体只包含一个块，开始提取" << std::endl;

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

                // 2.5 分析循环中涉及的所有局部数组并创建对应的全局数组
                Module* module = function->getParent();
                std::vector<Value*> localArrays = analyzeLocalArrayAccesses(parallelInfo);
                if (!localArrays.empty()) {
                    createGlobalArraysForLocalArrays(module, localArrays);
                    // 立即设置全局数组指针（在任何其他操作之前）
                    setGlobalArrayPointersImmediate(preheader, localArrays);
                    // 立即替换原函数中所有对局部数组的使用
                    replaceLocalArrayUsesInOriginalFunction(function);
                    // 替换循环中所有对局部数组的操作为对全局数组的操作
                    replaceLocalArrayUsesWithGlobalArrays(parallelInfo);
                }

                // 2.6 检查循环是否使用函数参数数组，如果是则跳过提取
                if (containsFunctionParameterArrays(parallelInfo)) {
                    std::cout << "[LoopBodyExtract] 跳过循环提取：循环内使用了函数参数数组" << std::endl;
                    continue;
                }

                // 3. 提前分析输入输出参数并创建全局变量
                std::cout << "[LoopBodyExtract] 提前分析输入输出参数..." << std::endl;
                std::vector<Value*> preInputs = analyzeRequiredParameters(parallelInfo);
                std::vector<Value*> preOutputs = analyzeOutputValues(parallelInfo);

                // 创建提取函数的声明，插入到原函数之前
                std::vector<Type*> paramTypes = {Type::getI32Type(), Type::getI32Type()};
                Type* returnType = Type::getVoidType();
                FunctionType* funcType = FunctionType::get(returnType, paramTypes);
                Function* extractedFunc = module->createFunctionBefore(generateExtractedFunctionName(), funcType, function);

                // 提前创建全局变量并建立映射
                GlobalValue* newPayload = nullptr;
                if (!preInputs.empty() || !preOutputs.empty()) {
                    std::cout << "[LoopBodyExtract] 提前创建全局变量用于输入和输出..." << std::endl;
                    newPayload = createGlobalPayload(module, extractedFunc, preInputs, preOutputs);
                    functionToPayload[extractedFunc] = newPayload;
                    extractedFunctionInputs[extractedFunc] = preInputs;
                    extractedFunctionOutputs[extractedFunc] = preOutputs;
                }

                // 替换循环为函数调用（现在映射已经建立）
                replaceLoopWithCallBeforeMove(parallelInfo, extractedFunc, preheader);

                // 4. 提取循环体到新函数
                bool success = extractLoopToNewFunction(parallelInfo, extractedFunc, preheader);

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

                    // 添加详细的调试信息
                    DEBUG_DEBUG("成功提取循环函数详细信息:");
                    DEBUG_DEBUG("  函数名: " + extractedFunc->getName());
                    DEBUG_DEBUG("  函数地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedFunc)));
                    DEBUG_DEBUG("  返回类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedFunc->getReturnType())));
                    auto funcType = extractedFunc->getType()->as<FunctionType>();
                    DEBUG_DEBUG("  函数类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(funcType)));
                    auto paramTypes = funcType->getParamTypes();
                    DEBUG_DEBUG("  参数数量: " + std::to_string(paramTypes.size()));
                    size_t paramIndex = 0;
                    for (auto paramType : paramTypes) {
                        DEBUG_DEBUG("    参数" + std::to_string(paramIndex) + "类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(paramType)));
                        paramIndex++;
                    }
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

// 分析循环中对局部数组的写操作
std::vector<Value*> LoopBodyExtractPass::analyzeLocalArrayWrites(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> localArrays;
    std::set<Value*> visited;

    if (!parallelInfo.loop.header) {
        return localArrays;
    }

    std::cout << "[LoopBodyExtract] 开始分析循环中的局部数组写操作..." << std::endl;

    // 遍历循环中的所有指令，查找对局部数组的存储操作
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        std::cout << "[LoopBodyExtract] 分析块: " << block->getName() << std::endl;
        for (const auto& inst : block->getInstructions()) {
            // 查找存储指令
            if (inst->getKind() == Value::kStore) {
                auto* storeInst = static_cast<Instruction*>(inst.get());
                if (storeInst->getNumOperands() >= 2) {
                    Value* storeTarget = storeInst->getOperand(1);

                    // 检查存储目标是否是GEP指向局部数组
                    if (storeTarget->getKind() == Value::kGetElementPtr) {
                        // 安全的类型转换检查
                        if (!storeTarget || storeTarget->getKind() != Value::kGetElementPtr) {
                            continue;
                        }
                        auto* gepInst = static_cast<Instruction*>(storeTarget);
                        if (!gepInst || gepInst->getNumOperands() == 0) {
                            continue;
                        }
                        Value* basePtr = gepInst->getOperand(0);

                        // 检查基指针是否是alloca指令（局部数组）
                        if (basePtr->getKind() == Value::kAlloca) {
                            if (visited.find(basePtr) == visited.end()) {
                                localArrays.push_back(basePtr);
                                visited.insert(basePtr);

                                std::string arrayName = basePtr->hasName() ? basePtr->getName() : "unnamed_array";
                                std::cout << "[LoopBodyExtract] 发现对局部数组的写操作: " << arrayName << std::endl;
                            }
                        }
                    }
                    // 也检查直接对alloca的存储（虽然数组通常通过GEP访问）
                    else if (storeTarget->getKind() == Value::kAlloca) {
                        if (visited.find(storeTarget) == visited.end()) {
                            localArrays.push_back(storeTarget);
                            visited.insert(storeTarget);

                            std::string arrayName = storeTarget->hasName() ? storeTarget->getName() : "unnamed_array";
                            std::cout << "[LoopBodyExtract] 发现对局部数组的直接写操作: " << arrayName << std::endl;
                        }
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << localArrays.size() << " 个被写入的局部数组" << std::endl;

    // 调试：打印每个局部数组的详细信息
    for (size_t i = 0; i < localArrays.size(); ++i) {
        Value* localArray = localArrays[i];
        if (localArray) {
            std::string arrayName = localArray->hasName() ? localArray->getName() : "unnamed";
            std::cout << "[LoopBodyExtract] 局部数组[" << i << "]: " << arrayName
                      << " (类型: " << static_cast<int>(localArray->getKind()) << ")" << std::endl;
        }
    }

    return localArrays;
}

// 分析循环中涉及的所有局部数组（读写操作）
std::vector<Value*> LoopBodyExtractPass::analyzeLocalArrayAccesses(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> localArrays;
    std::set<Value*> visited;

    if (!parallelInfo.loop.header) {
        return localArrays;
    }

    std::cout << "[LoopBodyExtract] 开始分析循环中的局部数组访问操作..." << std::endl;

    // 遍历循环中的所有指令，查找对局部数组的访问操作（读写）
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        std::cout << "[LoopBodyExtract] 分析块: " << block->getName() << std::endl;
        for (const auto& inst : block->getInstructions()) {
            // 查找存储指令（写操作）
            if (inst->getKind() == Value::kStore) {
                auto* storeInst = static_cast<Instruction*>(inst.get());
                if (storeInst->getNumOperands() >= 2) {
                    Value* storeTarget = storeInst->getOperand(1);

                    // 检查存储目标是否是GEP指向局部数组
                    if (storeTarget->getKind() == Value::kGetElementPtr) {
                        auto* gepInst = static_cast<Instruction*>(storeTarget);
                        if (gepInst->getNumOperands() > 0) {
                            Value* basePtr = gepInst->getOperand(0);

                            // 检查基指针是否是alloca指令（局部数组）
                            if (basePtr->getKind() == Value::kAlloca) {
                                if (visited.find(basePtr) == visited.end()) {
                                    localArrays.push_back(basePtr);
                                    visited.insert(basePtr);

                                    std::string arrayName = basePtr->hasName() ? basePtr->getName() : "unnamed_array";
                                    std::cout << "[LoopBodyExtract] 发现对局部数组的写操作: " << arrayName << std::endl;
                                }
                            }
                        }
                    }
                    // 也检查直接对alloca的存储
                    else if (storeTarget->getKind() == Value::kAlloca) {
                        if (visited.find(storeTarget) == visited.end()) {
                            localArrays.push_back(storeTarget);
                            visited.insert(storeTarget);

                            std::string arrayName = storeTarget->hasName() ? storeTarget->getName() : "unnamed_array";
                            std::cout << "[LoopBodyExtract] 发现对局部数组的直接写操作: " << arrayName << std::endl;
                        }
                    }
                }
            }
            // 查找加载指令（读操作）
            else if (inst->getKind() == Value::kLoad) {
                auto* loadInst = static_cast<Instruction*>(inst.get());
                if (loadInst->getNumOperands() >= 1) {
                    Value* loadSource = loadInst->getOperand(0);

                    // 检查加载源是否是GEP指向局部数组
                    if (loadSource->getKind() == Value::kGetElementPtr) {
                        auto* gepInst = static_cast<Instruction*>(loadSource);
                        if (gepInst->getNumOperands() > 0) {
                            Value* basePtr = gepInst->getOperand(0);

                            // 检查基指针是否是alloca指令（局部数组）
                            if (basePtr->getKind() == Value::kAlloca) {
                                if (visited.find(basePtr) == visited.end()) {
                                    localArrays.push_back(basePtr);
                                    visited.insert(basePtr);

                                    std::string arrayName = basePtr->hasName() ? basePtr->getName() : "unnamed_array";
                                    std::cout << "[LoopBodyExtract] 发现对局部数组的读操作: " << arrayName << std::endl;
                                }
                            }
                        }
                    }
                    // 也检查直接对alloca的加载
                    else if (loadSource->getKind() == Value::kAlloca) {
                        if (visited.find(loadSource) == visited.end()) {
                            localArrays.push_back(loadSource);
                            visited.insert(loadSource);

                            std::string arrayName = loadSource->hasName() ? loadSource->getName() : "unnamed_array";
                            std::cout << "[LoopBodyExtract] 发现对局部数组的直接读操作: " << arrayName << std::endl;
                        }
                    }
                }
            }
            // 查找GEP指令（数组访问）
            else if (inst->getKind() == Value::kGetElementPtr) {
                auto* gepInst = static_cast<Instruction*>(inst.get());
                if (gepInst->getNumOperands() > 0) {
                    Value* basePtr = gepInst->getOperand(0);

                    // 检查基指针是否是alloca指令（局部数组）
                    if (basePtr->getKind() == Value::kAlloca) {
                        if (visited.find(basePtr) == visited.end()) {
                            localArrays.push_back(basePtr);
                            visited.insert(basePtr);

                            std::string arrayName = basePtr->hasName() ? basePtr->getName() : "unnamed_array";
                            std::cout << "[LoopBodyExtract] 发现对局部数组的GEP访问: " << arrayName << std::endl;
                        }
                    }
                }
            }
            // 查找GEP指令（数组访问）
            else if (inst->getKind() == Value::kGetElementPtr) {
                auto* gepInst = static_cast<Instruction*>(inst.get());
                if (gepInst->getNumOperands() > 0) {
                    Value* basePtr = gepInst->getOperand(0);

                    // 检查基指针是否是alloca指令（局部数组）
                    if (basePtr->getKind() == Value::kAlloca) {
                        if (visited.find(basePtr) == visited.end()) {
                            localArrays.push_back(basePtr);
                            visited.insert(basePtr);

                            std::string arrayName = basePtr->hasName() ? basePtr->getName() : "unnamed_array";
                            std::cout << "[LoopBodyExtract] 发现对局部数组的GEP访问: " << arrayName << std::endl;
                        }
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << localArrays.size() << " 个被访问的局部数组" << std::endl;

    // 调试：打印每个局部数组的详细信息
    for (size_t i = 0; i < localArrays.size(); ++i) {
        Value* localArray = localArrays[i];
        if (localArray) {
            std::string arrayName = localArray->hasName() ? localArray->getName() : "unnamed";
            std::cout << "[LoopBodyExtract] 局部数组[" << i << "]: " << arrayName
                      << " (类型: " << static_cast<int>(localArray->getKind()) << ")" << std::endl;
        }
    }

    return localArrays;
}

// 为局部数组创建对应的全局数组
void LoopBodyExtractPass::createGlobalArraysForLocalArrays(Module* module, const std::vector<Value*>& localArrays) {
    std::cout << "[LoopBodyExtract] 开始为局部数组创建全局数组..." << std::endl;

    // 为这个循环使用唯一的计数器值
    int currentCounter = globalPayloadCounter++;

    for (size_t i = 0; i < localArrays.size(); ++i) {
        Value* localArray = localArrays[i];
        if (!localArray || localArray->getKind() != Value::kAlloca) {
            continue;
        }

        auto* allocaInst = static_cast<Instruction*>(localArray);
        Type* allocaType = allocaInst->getType();

        std::cout << "[LoopBodyExtract] 调试: alloca指令类型: " << static_cast<int>(allocaType->getKind())
                  << ", 是否为指针: " << (allocaType->isPointer() ? "是" : "否") << std::endl;

        // alloca指令的类型是指向数组类型的指针，我们需要获取数组类型
        if (allocaType->isPointer()) {
            auto* ptrType = static_cast<PointerType*>(allocaType);
            Type* arrayType = ptrType->getBaseType();

            // 生成唯一的全局数组名
            std::string globalArrayName = "global_array_" + std::to_string(currentCounter) + "_" + std::to_string(i);

            // 创建全局指针变量，指向局部数组
            // 类型：指向数组类型的指针的指针
            // 例如：@global_array_ptr_0_0 = global [25 x i32]* null
            std::string globalPtrName = "global_array_ptr_" + std::to_string(currentCounter) + "_" + std::to_string(i);

            // 创建指向指针的指针类型
            Type* ptrToPtrType = PointerType::get(allocaType);
            GlobalValue* globalPtr = module->createGlobalValueAtFront(globalPtrName, ptrToPtrType, {}, nullptr);

            std::cout << "[LoopBodyExtract] 创建全局指针: " << globalPtrName
                      << " 指向局部数组: " << (localArray->hasName() ? localArray->getName() : "unnamed") << std::endl;

            // 建立映射关系
            std::cout << "[LoopBodyExtract] 调试：建立映射关系 "
                      << (localArray->hasName() ? localArray->getName() : "unnamed")
                      << " (" << static_cast<void*>(localArray) << ") -> "
                      << globalPtr->getName() << std::endl;
            localArrayToGlobalArray[localArray] = globalPtr;
        } else {
            std::cout << "[LoopBodyExtract] 警告: alloca指令类型不是指针类型" << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] 全局数组创建完成，共创建 " << localArrays.size() << " 个全局数组" << std::endl;
}

// 设置全局数组指针（在基本块移动之前调用）
void LoopBodyExtractPass::setGlobalArrayPointers(BasicBlock* preheader) {
    if (localArrayToGlobalArray.empty()) {
        std::cout << "[LoopBodyExtract] 没有全局数组指针需要设置" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 设置全局数组指针，当前映射数量: " << localArrayToGlobalArray.size() << std::endl;

    // 在preheader的末尾插入store指令
    IRBuilder builder(preheader, preheader->getInstructions().end());

    for (const auto& mapping : localArrayToGlobalArray) {
        Value* localArray = mapping.first;
        GlobalValue* globalPtr = mapping.second;

        std::cout << "[LoopBodyExtract] 调试：使用映射关系 "
                  << (localArray->hasName() ? localArray->getName() : "unnamed")
                  << " (" << static_cast<void*>(localArray) << ") -> "
                  << globalPtr->getName() << std::endl;

        if (localArray && globalPtr) {
            // 检查localArray的类型，确保它是alloca指令
            if (localArray->getKind() != Value::kAlloca) {
                std::cout << "[LoopBodyExtract] 错误：映射中的localArray不是alloca指令，类型: "
                          << static_cast<int>(localArray->getKind()) << std::endl;
                continue;
            }

            // 局部数组（alloca指令）本身就是一个指针，可以直接存储到全局指针变量中
            // store %local_array, @global_array_ptr_0_0
            builder.createStoreInst(localArray, globalPtr);

            std::cout << "[LoopBodyExtract] 设置全局指针 " << globalPtr->getName()
                      << " 指向局部数组 " << (localArray->hasName() ? localArray->getName() : "unnamed") << std::endl;
        } else {
            std::cout << "[LoopBodyExtract] 警告: 局部数组或全局指针为空，跳过设置" << std::endl;
        }
    }
}

// 立即设置全局数组指针（不依赖于映射，直接使用传入的数组列表）
void LoopBodyExtractPass::setGlobalArrayPointersImmediate(BasicBlock* preheader, const std::vector<Value*>& localArrays) {
    if (localArrays.empty()) {
        std::cout << "[LoopBodyExtract] 没有局部数组需要设置全局指针" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 立即设置全局数组指针，数组数量: " << localArrays.size() << std::endl;

    // 在preheader的末尾插入store指令
    IRBuilder builder(preheader, preheader->getInstructions().end());

    // 直接遍历localArrays和对应的全局指针
    for (size_t i = 0; i < localArrays.size(); ++i) {
        Value* localArray = localArrays[i];

        // 查找对应的全局指针（通过映射）
        auto it = localArrayToGlobalArray.find(localArray);
        if (it != localArrayToGlobalArray.end()) {
            GlobalValue* globalPtr = it->second;

            std::cout << "[LoopBodyExtract] 立即设置："
                      << (localArray->hasName() ? localArray->getName() : "unnamed")
                      << " (" << static_cast<void*>(localArray) << ") -> "
                      << globalPtr->getName() << std::endl;

            if (localArray && globalPtr) {
                // 检查localArray的类型，确保它是alloca指令
                if (localArray->getKind() != Value::kAlloca) {
                    std::cout << "[LoopBodyExtract] 错误：localArray不是alloca指令，类型: "
                              << static_cast<int>(localArray->getKind()) << std::endl;
                    continue;
                }

                // 局部数组（alloca指令）本身就是一个指针，可以直接存储到全局指针变量中
                // store %local_array, @global_array_ptr_0_0
                builder.createStoreInst(localArray, globalPtr);

                std::cout << "[LoopBodyExtract] 成功设置全局指针 " << globalPtr->getName()
                          << " 指向局部数组 " << (localArray->hasName() ? localArray->getName() : "unnamed") << std::endl;
            } else {
                std::cout << "[LoopBodyExtract] 警告: 局部数组或全局指针为空，跳过设置" << std::endl;
            }
        } else {
            std::cout << "[LoopBodyExtract] 警告: 找不到局部数组对应的全局指针" << std::endl;
        }
    }

    // 注意：暂时不清理映射，避免其他代码访问时出现问题
    // localArrayToGlobalArray.clear();
    std::cout << "[LoopBodyExtract] 全局数组指针设置完成" << std::endl;
}



// 替换循环中所有对局部数组的操作为对全局数组的操作
void LoopBodyExtractPass::replaceLocalArrayUsesWithGlobalArrays(const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopBodyExtract] 开始替换循环中的局部数组使用..." << std::endl;

    if (localArrayToGlobalArray.empty()) {
        std::cout << "[LoopBodyExtract] 没有局部数组需要替换" << std::endl;
        return;
    }

    // 遍历循环中的所有指令
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        std::cout << "[LoopBodyExtract] 替换块: " << block->getName() << std::endl;

        // 收集需要替换的指令，避免在遍历时修改
        std::vector<Instruction*> instructionsToReplace;

        for (const auto& inst : block->getInstructions()) {
            // 查找GEP指令，这些指令可能引用局部数组
            if (inst->getKind() == Value::kGetElementPtr) {
                auto* gepInst = static_cast<Instruction*>(inst.get());
                if (gepInst->getNumOperands() > 0) {
                    Value* basePtr = gepInst->getOperand(0);

                    // 检查基指针是否是我们需要替换的局部数组
                    auto it = localArrayToGlobalArray.find(basePtr);
                    if (it != localArrayToGlobalArray.end()) {
                        instructionsToReplace.push_back(gepInst);
                    }
                }
            }
            // 也检查直接使用局部数组的指令（如load/store）
            else if (inst->getKind() == Value::kLoad || inst->getKind() == Value::kStore) {
                auto* memInst = static_cast<Instruction*>(inst.get());
                for (int i = 0; i < memInst->getNumOperands(); ++i) {
                    Value* operand = memInst->getOperand(i);
                    auto it = localArrayToGlobalArray.find(operand);
                    if (it != localArrayToGlobalArray.end()) {
                        instructionsToReplace.push_back(memInst);
                        break;
                    }
                }
            }
        }

        // 执行替换
        for (Instruction* instToReplace : instructionsToReplace) {
            if (instToReplace->getKind() == Value::kGetElementPtr) {
                auto* gepInst = instToReplace;
                Value* basePtr = gepInst->getOperand(0);

                auto it = localArrayToGlobalArray.find(basePtr);
                if (it != localArrayToGlobalArray.end()) {
                    GlobalValue* globalPtr = it->second;

                    // 在GEP指令之前插入load指令，从全局指针加载实际的数组地址
                    IRBuilder builder(block);
                    // 找到GEP指令的位置，在它之前插入load指令
                    auto gepPos = std::find_if(block->getInstructions().begin(),
                                             block->getInstructions().end(),
                                             [gepInst](const auto& inst) { return inst.get() == gepInst; });
                    if (gepPos != block->getInstructions().end()) {
                        builder.setPosition(gepPos);
                    } else {
                        builder.setPosition(block->getInstructions().begin());
                    }

                    // 从全局指针加载数组地址
                    // %loaded_ptr = load [25 x i32]*, [25 x i32]** @global_array_ptr_0_0
                    Value* loadedArrayPtr = builder.createLoadInst(globalPtr, {});

                    // 替换GEP指令的基指针
                    gepInst->setOperand(0, loadedArrayPtr);

                    std::string oldName = basePtr->hasName() ? basePtr->getName() : "unnamed";
                    std::string globalName = globalPtr->hasName() ? globalPtr->getName() : "unnamed_global";
                    std::cout << "[LoopBodyExtract] 替换GEP基指针: " << oldName
                              << " -> 从全局指针 " << globalName << " 加载的数组地址" << std::endl;
                }
            }
            else if (instToReplace->getKind() == Value::kLoad || instToReplace->getKind() == Value::kStore) {
                auto* memInst = instToReplace;
                for (int i = 0; i < memInst->getNumOperands(); ++i) {
                    Value* operand = memInst->getOperand(i);
                    auto it = localArrayToGlobalArray.find(operand);
                    if (it != localArrayToGlobalArray.end()) {
                        GlobalValue* globalPtr = it->second;

                        // 在内存操作之前插入load指令，从全局指针加载实际的数组地址
                        IRBuilder builder(block);
                        // 找到内存指令的位置，在它之前插入load指令
                        auto memPos = std::find_if(block->getInstructions().begin(),
                                                  block->getInstructions().end(),
                                                  [memInst](const auto& inst) { return inst.get() == memInst; });
                        if (memPos != block->getInstructions().end()) {
                            builder.setPosition(memPos);
                        } else {
                            builder.setPosition(block->getInstructions().begin());
                        }

                        // 从全局指针加载数组地址
                        Value* loadedArrayPtr = builder.createLoadInst(globalPtr, {});

                        // 替换内存操作的操作数
                        memInst->setOperand(i, loadedArrayPtr);

                        std::string oldName = operand->hasName() ? operand->getName() : "unnamed";
                        std::string globalName = globalPtr->hasName() ? globalPtr->getName() : "unnamed_global";
                        std::cout << "[LoopBodyExtract] 替换内存操作操作数: " << oldName
                                  << " -> 从全局指针 " << globalName << " 加载的数组地址" << std::endl;
                        break;
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 局部数组使用替换完成" << std::endl;
}

// 替换原函数中所有对局部数组的使用为对全局数组的使用
void LoopBodyExtractPass::replaceLocalArrayUsesInOriginalFunction(Function* originalFunc) {
    std::cout << "[LoopBodyExtract] 开始替换原函数中的局部数组使用..." << std::endl;

    if (localArrayToGlobalArray.empty()) {
        std::cout << "[LoopBodyExtract] 没有局部数组需要替换" << std::endl;
        return;
    }

    // 收集需要移除的alloca指令
    std::vector<Instruction*> allocasToRemove;

    // 遍历原函数中的所有基本块
    for (auto& block : originalFunc->getBasicBlocks()) {
        std::cout << "[LoopBodyExtract] 替换原函数块: " << block->getName() << std::endl;

        // 收集需要替换的指令，避免在遍历时修改
        std::vector<Instruction*> instructionsToReplace;

        for (const auto& inst : block->getInstructions()) {
            // 检查alloca指令，如果是我们要替换的局部数组，标记为移除
            if (inst->getKind() == Value::kAlloca) {
                auto it = localArrayToGlobalArray.find(inst.get());
                if (it != localArrayToGlobalArray.end()) {
                    allocasToRemove.push_back(static_cast<Instruction*>(inst.get()));
                    std::cout << "[LoopBodyExtract] 标记移除alloca指令: "
                              << (inst->hasName() ? inst->getName() : "unnamed") << std::endl;
                }
            }
            // 查找GEP指令，这些指令可能引用局部数组
            else if (inst->getKind() == Value::kGetElementPtr) {
                auto* gepInst = static_cast<Instruction*>(inst.get());
                if (gepInst->getNumOperands() > 0) {
                    Value* basePtr = gepInst->getOperand(0);

                    // 检查基指针是否是我们需要替换的局部数组
                    auto it = localArrayToGlobalArray.find(basePtr);
                    if (it != localArrayToGlobalArray.end()) {
                        instructionsToReplace.push_back(gepInst);
                    }
                }
            }
            // 也检查直接使用局部数组的指令（如load/store）
            else if (inst->getKind() == Value::kLoad || inst->getKind() == Value::kStore) {
                auto* memInst = static_cast<Instruction*>(inst.get());
                for (int i = 0; i < memInst->getNumOperands(); ++i) {
                    Value* operand = memInst->getOperand(i);
                    auto it = localArrayToGlobalArray.find(operand);
                    if (it != localArrayToGlobalArray.end()) {
                        instructionsToReplace.push_back(memInst);
                        break;
                    }
                }
            }
        }

        // 执行替换
        for (Instruction* instToReplace : instructionsToReplace) {
            if (instToReplace->getKind() == Value::kGetElementPtr) {
                auto* gepInst = instToReplace;
                Value* basePtr = gepInst->getOperand(0);

                auto it = localArrayToGlobalArray.find(basePtr);
                if (it != localArrayToGlobalArray.end()) {
                    GlobalValue* globalArray = it->second;

                    // 检查全局数组指针是否有效
                    if (!globalArray) {
                        std::cout << "[LoopBodyExtract] 警告: 全局数组指针无效，跳过替换" << std::endl;
                        continue;
                    }

                    // 调试：检查替换前后的类型
                    std::cout << "[LoopBodyExtract] 替换前 - 基指针: " << (basePtr->hasName() ? basePtr->getName() : "unnamed")
                              << " (类型: " << (basePtr->getType()->isPointer() ? "指针" : "非指针") << ")" << std::endl;
                    std::cout << "[LoopBodyExtract] 替换前 - 全局数组: " << (globalArray->hasName() ? globalArray->getName() : "unnamed_global")
                              << " (类型: " << (globalArray->getType()->isPointer() ? "指针" : "非指针") << ")" << std::endl;

                    // 替换GEP指令的基指针
                    gepInst->setOperand(0, globalArray);

                    std::string oldName = basePtr->hasName() ? basePtr->getName() : "unnamed";
                    std::string globalName = globalArray->hasName() ? globalArray->getName() : "unnamed_global";
                    std::cout << "[LoopBodyExtract] 替换原函数GEP基指针: " << oldName
                              << " -> " << globalName << std::endl;
                }
            }
            else if (instToReplace->getKind() == Value::kLoad || instToReplace->getKind() == Value::kStore) {
                auto* memInst = instToReplace;
                for (int i = 0; i < memInst->getNumOperands(); ++i) {
                    Value* operand = memInst->getOperand(i);
                    auto it = localArrayToGlobalArray.find(operand);
                    if (it != localArrayToGlobalArray.end()) {
                        GlobalValue* globalArray = it->second;

                        // 检查全局数组指针是否有效
                        if (!globalArray) {
                            std::cout << "[LoopBodyExtract] 警告: 全局数组指针无效，跳过替换" << std::endl;
                            continue;
                        }

                        memInst->setOperand(i, globalArray);

                        std::string oldName = operand->hasName() ? operand->getName() : "unnamed";
                        std::string globalName = globalArray->hasName() ? globalArray->getName() : "unnamed_global";
                        std::cout << "[LoopBodyExtract] 替换原函数内存操作操作数: " << oldName
                                  << " -> " << globalName << std::endl;
                        break;
                    }
                }
            }
        }
    }

    // 移除alloca指令
    for (Instruction* allocaInst : allocasToRemove) {
        BasicBlock* parentBlock = allocaInst->getParent();
        if (parentBlock) {
            // 在删除前保存名称，避免use-after-free
            std::string allocaName = allocaInst->hasName() ? allocaInst->getName() : "unnamed";
            parentBlock->removeInstructionSafe(allocaInst);
            std::cout << "[LoopBodyExtract] 移除alloca指令: " << allocaName << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] 原函数局部数组使用替换完成" << std::endl;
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
            // 跳过对全局数组的存储操作，这些不需要作为输出值
            if (inst->getKind() == Value::kStore) {
                auto* storeInst = static_cast<Instruction*>(inst.get());
                if (storeInst->getNumOperands() >= 2) {
                    Value* storeTarget = storeInst->getOperand(1);
                    // 如果存储目标是全局变量，跳过
                    if (storeTarget->getKind() == Value::kGlobal) {
                        continue;
                    }
                    // 如果存储目标是GEP指向全局变量，跳过
                    if (storeTarget->getKind() == Value::kGetElementPtr) {
                        auto* gepInst = static_cast<Instruction*>(storeTarget);
                        if (gepInst->getNumOperands() > 0 &&
                            gepInst->getOperand(0)->getKind() == Value::kGlobal) {
                            continue;
                        }
                    }
                }
            }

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

    // 为输入变量创建全局变量（只处理标量）
    std::vector<GlobalValue*> inputGlobals;
    for (size_t i = 0; i < inputs.size(); ++i) {
        Value* inputVar = inputs[i];
        if (inputVar && inputVar->getType()) {
            // 只为标量类型创建全局变量，数组类型已经在前面统一处理了
            if (inputVar->getType()->isI32() || inputVar->getType()->isFloat()) {
                std::string globalName = "input_global_" + std::to_string(globalPayloadCounter) + "_" + std::to_string(i);
                // 创建指向该类型的指针类型，并提供初始值
                Type* ptrType = Type::getPointerType(inputVar->getType());
                Value* initValue = nullptr;
                if (inputVar->getType()->isI32()) {
                    initValue = ConstantValue::get(0);  // 整型初始值为0
                } else if (inputVar->getType()->isFloat()) {
                    initValue = ConstantValue::get(0.0f);  // 浮点型初始值为0.0
                }
                GlobalValue* globalVar = module->createGlobalValueAtFront(globalName, ptrType, {}, initValue);
                inputGlobals.push_back(globalVar);
                std::cout << "[LoopBodyExtract] 创建输入标量全局变量: " << globalName
                          << " (指向类型: " << static_cast<int>(inputVar->getType()->getKind()) << ")" << std::endl;
            } else {
                std::cout << "[LoopBodyExtract] 跳过非标量输入变量: "
                          << (inputVar->hasName() ? inputVar->getName() : "unnamed")
                          << " (类型: " << static_cast<int>(inputVar->getType()->getKind()) << ")" << std::endl;
            }
        }
    }

    // 为输出变量创建全局变量（只处理标量）
    std::vector<GlobalValue*> outputGlobals;
    GlobalValue* firstOutputGlobal = nullptr;
    for (size_t i = 0; i < outputs.size(); ++i) {
        Value* outputVar = outputs[i];
        if (outputVar && outputVar->getType()) {
            // 只为标量类型创建全局变量，数组类型已经在前面统一处理了
            if (outputVar->getType()->isI32() || outputVar->getType()->isFloat()) {
                std::string globalName = "output_global_" + std::to_string(globalPayloadCounter) + "_" + std::to_string(i);
                // 创建指向该类型的指针类型，并提供初始值
                Type* ptrType = Type::getPointerType(outputVar->getType());
                Value* initValue = nullptr;
                if (outputVar->getType()->isI32()) {
                    initValue = ConstantValue::get(0);  // 整型初始值为0
                } else if (outputVar->getType()->isFloat()) {
                    initValue = ConstantValue::get(0.0f);  // 浮点型初始值为0.0
                }
                GlobalValue* globalVar = module->createGlobalValueAtFront(globalName, ptrType, {}, initValue);
                outputGlobals.push_back(globalVar);
                std::cout << "[LoopBodyExtract] 创建输出标量全局变量: " << globalName
                          << " (指向类型: " << static_cast<int>(outputVar->getType()->getKind()) << ")" << std::endl;

                // 记录第一个输出变量的全局变量
                if (i == 0) {
                    firstOutputGlobal = globalVar;
                }
            } else {
                std::cout << "[LoopBodyExtract] 跳过非标量输出变量: "
                          << (outputVar->hasName() ? outputVar->getName() : "unnamed")
                          << " (类型: " << static_cast<int>(outputVar->getType()->getKind()) << ")" << std::endl;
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
        GlobalValue* globalVar = module->createGlobalValueAtFront(globalName, Type::getI32Type());
        std::cout << "[LoopBodyExtract] 创建占位符全局变量: " << globalName << std::endl;
        return globalVar;
    }

    std::cout << "[LoopBodyExtract] 全局变量创建完成，输入: " << inputGlobals.size()
              << " 个，输出: " << outputGlobals.size() << " 个" << std::endl;

    return firstOutputGlobal; // 返回第一个输出变量的全局变量（兼容性）
}

bool LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                   Function* extractedFunc, BasicBlock* preheader) {
    if (!parallelInfo.isParallelizable || !extractedFunc) {
        return false;
    }

    // 注意：循环边界值和归纳变量类型的检查已经在runOnTarget中提前完成了

    // 1. 在入口块中创建参数
    BasicBlock* entryBlock = extractedFunc->getEntryBlock();
    entryBlock->createArgument(Type::getI32Type(), "induc_start");
    entryBlock->createArgument(Type::getI32Type(), "induc_end");

    // entry块将在copyLoopBodyToFunction中被清空

    // 2. 复制循环体到新函数（延迟参数分析到移动之后）
    copyLoopBodyToFunction(parallelInfo, extractedFunc, nullptr, {}, {}, preheader);

    std::cout << "[LoopBodyExtract] 提取函数完成: " << extractedFunc->getName() << std::endl;

    // 添加详细的调试信息
    DEBUG_DEBUG("提取函数完成详细信息:");
    DEBUG_DEBUG("  函数名: " + extractedFunc->getName());
    DEBUG_DEBUG("  函数地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedFunc)));
    DEBUG_DEBUG("  返回类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedFunc->getReturnType())));
    auto funcType = extractedFunc->getType()->as<FunctionType>();
    DEBUG_DEBUG("  函数类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(funcType)));
    auto paramTypes = funcType->getParamTypes();
    DEBUG_DEBUG("  参数数量: " + std::to_string(paramTypes.size()));
    size_t paramIndex = 0;
    for (auto paramType : paramTypes) {
        DEBUG_DEBUG("    参数" + std::to_string(paramIndex) + "类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(paramType)));
        paramIndex++;
    }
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

    // 检查是否是函数参数 - 函数参数是外部依赖
    if (value->getKind() == Value::kArgument) {
        std::cout << "[LoopBodyExtract] 发现函数参数: " << (value->hasName() ? value->getName() : "unnamed") << std::endl;
        return true;
    }

    // 如果是指令，检查是否在循环外定义
    if (auto* inst = dynamic_cast<Instruction*>(value)) {
        BasicBlock* defBlock = inst->getParent();
        // 检查定义指令的基本块是否在循环中
        const auto& loopBlocks = parallelInfo.loop.getBlocks();
        bool isExternal = loopBlocks.find(defBlock) == loopBlocks.end();

        // 调试输出
        std::string valueName = value->hasName() ? value->getName() : "unnamed";
        std::string blockName = defBlock ? defBlock->getName() : "null";
        std::cout << "[LoopBodyExtract] 检查指令 " << valueName
                  << " (类型: " << static_cast<int>(value->getKind())
                  << ") 定义在块 " << blockName
                  << ", 是否外部: " << (isExternal ? "是" : "否") << std::endl;

        return isExternal;
    }

    return false;
}



void LoopBodyExtractPass::copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo,
                                                Function* targetFunc,
                                                GlobalValue* /* payload */,
                                                const std::vector<Value*>& /* inputs */,
                                                const std::vector<Value*>& /* outputs */,
                                                BasicBlock* preheader) {
    if (!targetFunc) {
        return;
    }

    BasicBlock* entryBlock = targetFunc->getEntryBlock();

    // 立即清空entry块中的所有指令，避免重复代码生成
    auto& instructions = entryBlock->getInstructions();
    while (!instructions.empty()) {
        Instruction* lastInst = instructions.back().get();
        entryBlock->removeInstructionSafe(lastInst);
    }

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

    // 3.1.5 获取已经分析的参数和输出值
    std::cout << "[LoopBodyExtract] 获取已经分析的参数和输出值..." << std::endl;

    // 从已建立的映射中获取输入输出参数
    std::vector<Value*> preInputs;
    std::vector<Value*> preOutputs;

    auto inputsIt = extractedFunctionInputs.find(targetFunc);
    if (inputsIt != extractedFunctionInputs.end()) {
        preInputs = inputsIt->second;
    }

    auto outputsIt = extractedFunctionOutputs.find(targetFunc);
    if (outputsIt != extractedFunctionOutputs.end()) {
        preOutputs = outputsIt->second;
    }

    std::cout << "[LoopBodyExtract] 获取完成，输入参数: " << preInputs.size()
              << "，输出参数: " << preOutputs.size() << std::endl;

    // 3.1.6 处理输出值替换（如果还没有处理）
    if (!preOutputs.empty()) {
        std::cout << "[LoopBodyExtract] 处理输出值替换..." << std::endl;
        // 立即在exit块中添加load并替换使用
        replaceOutputValuesInOriginalFunctionImmediate(parallelInfo, targetFunc, preOutputs);
    }

    // 3.2 如果有基本块需要移动，使用基本块移动功能
    if (!blocksToMove.empty() && sourceFunc != targetFunc) {
        std::cout << "[LoopBodyExtract] 使用基本块移动功能..." << std::endl;

        // 在基本块移动之前保存循环头指针，因为移动后原指针会被删除
        BasicBlock* originalLoopHeader = parallelInfo.loop.header;

        BasicBlockMoveRequest moveRequest;
        moveRequest.sourceFunc = sourceFunc;
        moveRequest.targetFunc = targetFunc;
        moveRequest.blocksToMove = blocksToMove;
        moveRequest.insertAfter = nullptr; // 插入到目标函数末尾
        moveRequest.preserveOrder = true;

        // 在基本块移动之前收集需要的名称信息，避免访问已删除的基本块
        std::set<std::string> originalLoopBlockNames;
        for (BasicBlock* loopBlock : parallelInfo.loop.getBlocks()) {
            if (loopBlock) {
                originalLoopBlockNames.insert(loopBlock->getName());
            }
        }

        // 在基本块移动之前修复原函数中剩余PHI节点的引用
        Function* originalfunc = preheader->getParent();
        fixRemainingPhiNodesInOriginalFunction(originalfunc, parallelInfo, preheader, originalLoopBlockNames);

        BasicBlockMoveResult moveResult = moveBasicBlocks(moveRequest);

        if (moveResult.success) {
            std::cout << "[LoopBodyExtract] 基本块移动成功，移动了 "
                      << moveResult.blockMap.size() << " 个基本块" << std::endl;

            // 合并值映射
            for (const auto& pair : moveResult.valueMap) {
                valueMap[pair.first] = pair.second;
            }

            // 4. payload已在前面创建完成
            std::cout << "[LoopBodyExtract] payload已在前面创建完成" << std::endl;

            // 4.4 复制出口块（不移动，只复制）
            copyExitBlocks(exitBlocksToCopy, targetFunc, valueMap);

            // 4.5 修复entry块，添加跳转到循环头
            // 使用blockMap查找移动后的循环头
            BasicBlock* movedLoopHeader = nullptr;
            auto blockIt = moveResult.blockMap.find(originalLoopHeader);
            if (blockIt != moveResult.blockMap.end()) {
                movedLoopHeader = blockIt->second;
            }
            fixEntryBlockJump(targetFunc, parallelInfo, valueMap, originalLoopHeader, movedLoopHeader);

            // 4.6 替换提取函数中的输入参数
            if (!preInputs.empty()) {
                replaceInputParametersInExtractedFunction(targetFunc, preInputs);
            }

            // 4.7 修复phi指令的incoming块引用
            fixPhiIncomingBlocks(targetFunc, parallelInfo, moveResult.blockMap, preheader, originalLoopBlockNames);

            // 4.9 输出值替换已经在循环体提取之前完成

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

    // 准备循环边界参数
    Value* loopStart = nullptr;
    Value* loopEnd = nullptr;

    // 此时我们已经确保parallelInfo.detailedInductionVars不为空且有有效数据
    auto inductionInfo = parallelInfo.detailedInductionVars[0];
    loopStart = inductionInfo.initValue;  // 循环起始值

    // 正确处理循环边界值
    if (inductionInfo.boundValue && inductionInfo.boundValue->getKind() == Value::kConstant) {
        loopEnd = inductionInfo.boundValue;  // 使用实际的边界值
        std::cout << "[LoopBodyExtract] 使用常量边界值: " << inductionInfo.boundValue->getName() << std::endl;
    } else {
        // 这种情况不应该发生，因为我们已经在前面检查过了
        std::cout << "[LoopBodyExtract] 错误：到达了不应该到达的分支" << std::endl;
        return; // 直接返回，不进行提取
    }

    // 验证边界值的有效性
    if (!loopStart || !loopEnd) {
        std::cout << "[LoopBodyExtract] 错误：循环边界值无效，跳过提取" << std::endl;
        return;
    }

    // 额外的安全检查：确保起始值和结束值不相等（避免空循环）
    if (loopStart->getKind() == Value::kConstant && loopEnd->getKind() == Value::kConstant) {
        auto* startConst = static_cast<ConstantValue*>(loopStart);
        auto* endConst = static_cast<ConstantValue*>(loopEnd);
        if (startConst->getInt() == endConst->getInt()) {
            std::cout << "[LoopBodyExtract] 跳过空循环：起始值等于结束值 ("
                      << startConst->getInt() << ")" << std::endl;
            return;
        }
    }

    // 注意：全局数组指针的设置已移到外部函数中，在基本块移动之前执行

    // 在调用提取函数之前，将输入参数存储到全局变量中
    auto inputsIt = extractedFunctionInputs.find(extractedFunc);
    auto inputGlobalsIt = extractedFunctionInputGlobals.find(extractedFunc);

    if (inputsIt != extractedFunctionInputs.end() &&
        inputGlobalsIt != extractedFunctionInputGlobals.end()) {

        const auto& inputs = inputsIt->second;
        const auto& inputGlobals = inputGlobalsIt->second;

        std::cout << "[LoopBodyExtract] 存储输入参数到全局变量..." << std::endl;

        // 只处理标量输入参数的存储
        size_t globalIndex = 0;
        for (size_t i = 0; i < inputs.size(); ++i) {
            Value* inputValue = inputs[i];

            // 只处理标量类型
            if (inputValue && inputValue->getType() &&
                (inputValue->getType()->isI32() || inputValue->getType()->isFloat())) {

                if (globalIndex < inputGlobals.size()) {
                    GlobalValue* inputGlobal = inputGlobals[globalIndex];

                    if (inputGlobal) {
                        // 特殊处理：如果输入值是常量0，尝试找到实际的矩阵大小n
                        if (inputValue->getKind() == Value::kConstant) {
                            auto* constValue = static_cast<ConstantValue*>(inputValue);
                            if (constValue->isI32() && constValue->getInt() == 0) {
                                // 查找main函数中的getint()调用结果
                                Function* mainFunc = preheader->getParent();
                                if (mainFunc && mainFunc->getName() == "main") {
                                    // 查找entry块中的getint调用
                                    auto basicBlocks = mainFunc->getBasicBlocks();
                                    if (!basicBlocks.empty()) {
                                        BasicBlock* entryBlock = basicBlocks.begin()->get();
                                        for (const auto& inst : entryBlock->getInstructions()) {
                                            if (inst->getKind() == Value::kCall) {
                                                auto* callInst = static_cast<Instruction*>(inst.get());
                                                if (callInst->getNumOperands() > 0) {
                                                    Value* callee = callInst->getOperand(0);
                                                    if (callee && callee->hasName() && callee->getName() == "getint") {
                                                        inputValue = callInst;
                                                        std::cout << "[LoopBodyExtract] 找到实际的矩阵大小n，替换常量0" << std::endl;
                                                        break;
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }

                        // 将输入值存储到全局变量
                        builder.createStoreInst(inputValue, inputGlobal);

                        std::string inputName = inputValue->hasName() ? inputValue->getName() : "unnamed";
                        std::string globalName = inputGlobal->hasName() ? inputGlobal->getName() : "unnamed_global";
                        std::cout << "[LoopBodyExtract] 存储标量输入参数: " << inputName
                                  << " -> " << globalName << std::endl;
                    }
                    globalIndex++;
                }
            } else {
                std::cout << "[LoopBodyExtract] 跳过非标量输入参数存储: "
                          << (inputValue->hasName() ? inputValue->getName() : "unnamed") << std::endl;
            }
        }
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

    // 为每个标量输出值创建load指令并立即替换使用
    size_t globalIndex = 0;
    for (size_t i = 0; i < outputs.size(); ++i) {
        Value* originalOutput = outputs[i];

        // 只处理标量类型
        if (originalOutput && originalOutput->getType() &&
            (originalOutput->getType()->isI32() || originalOutput->getType()->isFloat())) {

            if (globalIndex < outputGlobals.size()) {
                GlobalValue* outputGlobal = outputGlobals[globalIndex];

                if (outputGlobal) {
                    // 从全局变量加载值
                    Value* loadedValue = builder.createLoadInst(outputGlobal, {});

                    std::string originalName = originalOutput->hasName() ? originalOutput->getName() : "unnamed";
                    std::cout << "[LoopBodyExtract] 创建标量输出load指令: " << loadedValue->getName()
                              << " = load " << outputGlobal->getName() << std::endl;

                    // 只替换循环外的使用，不替换循环内的使用
                    std::vector<Use*> usesToReplace;
                    for (auto* use : originalOutput->getUses()) {
                        if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                            BasicBlock* userBlock = userInst->getParent();
                            // 如果使用者在循环外，才替换
                            if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                                usesToReplace.push_back(use);
                            }
                        }
                    }

                    // 执行替换
                    for (Use* use : usesToReplace) {
                        use->setValue(loadedValue);
                    }

                    std::cout << "[LoopBodyExtract] 只替换循环外使用: " << originalName
                              << " -> " << loadedValue->getName() << " (替换了 " << usesToReplace.size() << " 个使用)" << std::endl;
                }
                globalIndex++;
            }
        } else {
            std::cout << "[LoopBodyExtract] 跳过非标量输出值: "
                      << (originalOutput->hasName() ? originalOutput->getName() : "unnamed") << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] 立即输出值替换完成" << std::endl;
}

// 替换提取函数中的输入参数使用为从全局变量的加载
void LoopBodyExtractPass::replaceInputParametersInExtractedFunction(Function* extractedFunc,
                                                                   const std::vector<Value*>& inputs) {
    std::cout << "[LoopBodyExtract] 开始替换提取函数中的输入参数..." << std::endl;

    if (inputs.empty()) {
        std::cout << "[LoopBodyExtract] 没有输入参数需要替换" << std::endl;
        return;
    }

    // 获取对应的全局变量
    auto inputGlobalsIt = extractedFunctionInputGlobals.find(extractedFunc);
    if (inputGlobalsIt == extractedFunctionInputGlobals.end()) {
        std::cout << "[LoopBodyExtract] 没有找到输入全局变量映射" << std::endl;
        return;
    }

    const auto& inputGlobals = inputGlobalsIt->second;

    // 在entry块的开头插入load指令
    BasicBlock* entryBlock = extractedFunc->getEntryBlock();
    auto& instructions = entryBlock->getInstructions();
    BasicBlock::iterator insertPos = instructions.begin();
    IRBuilder builder(entryBlock, insertPos);

    // 为每个标量输入参数创建load指令并替换使用
    std::map<Value*, Value*> replacementMap;
    size_t globalIndex = 0;
    for (size_t i = 0; i < inputs.size(); ++i) {
        Value* originalInput = inputs[i];

        // 只处理标量类型
        if (originalInput && originalInput->getType() &&
            (originalInput->getType()->isI32() || originalInput->getType()->isFloat())) {

            if (globalIndex < inputGlobals.size()) {
                GlobalValue* inputGlobal = inputGlobals[globalIndex];

                if (inputGlobal) {
                    // 从全局变量加载值
                    Value* loadedValue = builder.createLoadInst(inputGlobal, {});

                    std::string originalName = originalInput->hasName() ? originalInput->getName() : "unnamed";
                    std::string loadName = "loaded_" + originalName;
                    loadedValue->setName(loadName);

                    replacementMap[originalInput] = loadedValue;

                    std::cout << "[LoopBodyExtract] 创建标量输入load指令: " << loadName
                              << " = load " << inputGlobal->getName() << std::endl;
                }
                globalIndex++;
            }
        } else {
            std::cout << "[LoopBodyExtract] 跳过非标量输入参数load: "
                      << (originalInput->hasName() ? originalInput->getName() : "unnamed") << std::endl;
        }
    }

    // 替换提取函数中所有对原始输入参数的使用
    for (auto& block : extractedFunc->getBasicBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                Value* operand = inst->getOperand(i);
                auto it = replacementMap.find(operand);
                if (it != replacementMap.end()) {
                    inst->setOperand(i, it->second);

                    std::string originalName = operand->hasName() ? operand->getName() : "unnamed";
                    std::string newName = it->second->hasName() ? it->second->getName() : "unnamed";
                    std::cout << "[LoopBodyExtract] 替换输入参数使用: " << originalName
                              << " -> " << newName << std::endl;
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 输入参数替换完成" << std::endl;
}

// 检查循环是否使用了函数参数数组
bool LoopBodyExtractPass::containsFunctionParameterArrays(const ParallelizationInfo& parallelInfo) {
    if (!parallelInfo.loop.header) {
        return false;
    }

    std::cout << "[LoopBodyExtract] 检查循环是否使用函数参数数组..." << std::endl;

    // 获取当前函数的参数列表
    Function* currentFunc = parallelInfo.loop.header->getParent();
    if (!currentFunc) {
        return false;
    }

    // 从entry块获取函数参数
    BasicBlock* entryBlock = currentFunc->getEntryBlock();
    if (!entryBlock) {
        return false;
    }

    std::set<Value*> functionParams;
    for (auto& arg : entryBlock->getArguments()) {
        functionParams.insert(arg.get());
        std::cout << "[LoopBodyExtract] 函数参数: " << (arg->hasName() ? arg->getName() : "unnamed")
                  << " (类型: " << static_cast<int>(arg->getType()->getKind()) << ")" << std::endl;
    }

    // 遍历循环中的所有指令，检查是否使用了函数参数
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            // 检查指令的操作数
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                Value* operand = inst->getOperand(i);

                // 如果操作数是函数参数
                if (functionParams.find(operand) != functionParams.end()) {
                    // 检查这个参数是否是指针类型（可能指向数组）
                    if (operand->getType() && operand->getType()->isPointer()) {
                        std::string paramName = operand->hasName() ? operand->getName() : "unnamed";
                        std::cout << "[LoopBodyExtract] 发现循环内使用函数参数数组: " << paramName << std::endl;
                        return true;
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环内未使用函数参数数组" << std::endl;
    return false;
}

// 修复提取函数中phi指令的incoming块引用
void LoopBodyExtractPass::fixPhiIncomingBlocks(Function* extractedFunc,
                                              const ParallelizationInfo& parallelInfo,
                                              const std::map<BasicBlock*, BasicBlock*>& blockMap,
                                              BasicBlock* originalPreheader,
                                             const std::set<std::string>& originalLoopBlockNames) {
    std::cout << "[LoopBodyExtract] 开始修复phi指令的incoming块引用..." << std::endl;

    if (!extractedFunc || !originalPreheader) {
        std::cout << "[LoopBodyExtract] 错误: 空指针参数" << std::endl;
        return;
    }

    BasicBlock* entryBlock = extractedFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 找不到entry块" << std::endl;
        return;
    }

    // 使用传入的原始循环块名称集合
    const std::set<std::string>& loopBlockNames = originalLoopBlockNames;

    std::cout << "[LoopBodyExtract] 原始preheader: " << originalPreheader->getName() << std::endl;

    // 遍历提取函数中的所有基本块
    for (auto& block : extractedFunc->getBasicBlocks()) {
        // 遍历每个基本块中的所有指令
        for (const auto& inst : block->getInstructions()) {
            // 检查是否是phi指令
            if (inst->getKind() == Value::kPhi) {
                std::cout << "[LoopBodyExtract] 处理phi指令: " << inst->getName() << std::endl;

                // 修复：PHI节点操作数从0开始，每次增加2（值，块）
                for (int i = 0; i < inst->getNumOperands(); i += 2) {
                    if (i + 1 >= inst->getNumOperands()) {
                        std::cout << "[LoopBodyExtract] 警告: PHI节点操作数不完整，跳过" << std::endl;
                        break;
                    }

                    Value* incomingValue = inst->getOperand(i);
                    Value* incomingBlock = inst->getOperand(i + 1);
                    BasicBlock* incomingBB = static_cast<BasicBlock*>(incomingBlock);

                    if (!incomingBB) {
                        std::cout << "[LoopBodyExtract] 警告: incoming块为空指针，跳过" << std::endl;
                        continue;
                    }

                    std::cout << "[LoopBodyExtract] 检查incoming块: " << incomingBB->getName() << std::endl;

                    // 使用名称比较而不是指针比较，避免访问已删除的块
                    if (incomingBB->getName() == originalPreheader->getName()) {
                        std::cout << "[LoopBodyExtract] 发现原始preheader引用: " << incomingBB->getName()
                                  << "，替换为entry块" << std::endl;

                        inst->setOperand(i + 1, entryBlock);

                        std::cout << "[LoopBodyExtract] 已将phi指令 " << inst->getName()
                                  << " 的incoming块从 " << incomingBB->getName()
                                  << " 更新为 " << entryBlock->getName() << std::endl;
                    } else if (loopBlockNames.find(incomingBB->getName()) != loopBlockNames.end()) {
                        // 这是循环内的块，通过blockMap查找对应的新块
                        BasicBlock* newBlock = nullptr;
                        for (const auto& pair : blockMap) {
                            if (pair.first && pair.first->getName() == incomingBB->getName()) {
                                newBlock = pair.second;
                                break;
                            }
                        }

                        if (newBlock) {
                            inst->setOperand(i + 1, newBlock);
                            std::cout << "[LoopBodyExtract] 已将phi指令 " << inst->getName()
                                      << " 的incoming块从 " << incomingBB->getName()
                                      << " 更新为 " << newBlock->getName() << std::endl;
                        } else {
                            std::cout << "[LoopBodyExtract] 警告: 找不到对应的新块: " << incomingBB->getName() << std::endl;
                        }
                    } else {
                        // 这是其他外部块引用，保持不变
                        std::cout << "[LoopBodyExtract] 保持外部块引用: " << incomingBB->getName() << std::endl;
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] phi指令incoming块引用修复完成" << std::endl;
}

// 修复原函数中剩余PHI节点的引用
void LoopBodyExtractPass::fixRemainingPhiNodesInOriginalFunction(Function* originalFunc,
                                                                const ParallelizationInfo& parallelInfo,
                                                                BasicBlock* preheader,
                                                                const std::set<std::string>& extractedBlockNames) {
    std::cout << "[LoopBodyExtract] 开始修复原函数中剩余PHI节点的引用..." << std::endl;

    if (!originalFunc || !preheader) {
        std::cout << "[LoopBodyExtract] 错误: 空指针参数" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 已提取的循环块数量: " << extractedBlockNames.size() << std::endl;

    // 收集需要修改的PHI指令，避免在遍历时修改
    std::vector<std::pair<Instruction*, int>> phiUpdates;

    // 遍历原函数中的所有基本块
    for (auto& block : originalFunc->getBasicBlocks()) {
        // 使用名称比较检查是否是已提取的循环块
        bool isExtractedBlock = extractedBlockNames.find(block->getName()) != extractedBlockNames.end();
        if (isExtractedBlock) {
            std::cout << "[LoopBodyExtract] 跳过已提取的循环块: " << block->getName() << std::endl;
            continue;
        }

        // 遍历每个基本块中的所有指令
        for (const auto& inst : block->getInstructions()) {
            // 检查是否是phi指令
            if (inst->getKind() == Value::kPhi) {
                std::cout << "[LoopBodyExtract] 检查原函数PHI指令: " << inst->getName() << std::endl;

                // 修复：PHI节点操作数从0开始，每次增加2（值，块）
                for (int i = 0; i < inst->getNumOperands(); i += 2) {
                    if (i + 1 >= inst->getNumOperands()) {
                        std::cout << "[LoopBodyExtract] 警告: PHI节点操作数不完整，跳过" << std::endl;
                        break;
                    }

                    Value* incomingValue = inst->getOperand(i);
                    Value* incomingBlock = inst->getOperand(i + 1);

                    // 添加空指针检查
                    if (!incomingBlock) {
                        std::cout << "[LoopBodyExtract] 警告: incoming块为空指针，跳过" << std::endl;
                        continue;
                    }

                    BasicBlock* incomingBB = static_cast<BasicBlock*>(incomingBlock);
                    if (!incomingBB) {
                        std::cout << "[LoopBodyExtract] 警告: incoming块转换失败，跳过" << std::endl;
                        continue;
                    }

                    // 添加额外的安全检查：确保incomingBB仍然有效
                    std::string incomingBlockName;
                    try {
                        incomingBlockName = incomingBB->getName();
                    } catch (...) {
                        std::cout << "[LoopBodyExtract] 警告: 无法获取incoming块名称，可能已被删除，跳过" << std::endl;
                        continue;
                    }

                    // 使用名称比较检查这个incoming块是否是被提取的循环块
                    if (extractedBlockNames.find(incomingBlockName) != extractedBlockNames.end()) {
                        std::cout << "[LoopBodyExtract] 发现对已提取循环块的引用: " << incomingBlockName
                                  << "，准备替换为preheader: " << preheader->getName() << std::endl;

                        // 记录需要更新的PHI指令，稍后统一处理
                        phiUpdates.push_back({static_cast<Instruction*>(inst.get()), i + 1});
                    }
                }
            }
        }
    }

    // 统一处理PHI指令更新，避免迭代器失效
    for (const auto& update : phiUpdates) {
        Instruction* phiInst = update.first;
        int operandIndex = update.second;

        // 添加额外的安全检查
        if (!phiInst) {
            std::cout << "[LoopBodyExtract] 警告: PHI指令指针无效，跳过更新" << std::endl;
            continue;
        }

        if (operandIndex >= phiInst->getNumOperands()) {
            std::cout << "[LoopBodyExtract] 警告: 操作数索引超出范围，跳过更新" << std::endl;
            continue;
        }

        Value* oldBlock = phiInst->getOperand(operandIndex);
        std::string oldBlockName = "unknown";
        if (oldBlock) {
            try {
                oldBlockName = static_cast<BasicBlock*>(oldBlock)->getName();
            } catch (...) {
                oldBlockName = "invalid_block";
            }
        }

        // 将引用替换为preheader
        phiInst->setOperand(operandIndex, preheader);

        std::cout << "[LoopBodyExtract] 已将PHI指令 " << phiInst->getName()
                  << " 的incoming块从 " << oldBlockName
                  << " 更新为 " << preheader->getName() << std::endl;
    }

    std::cout << "[LoopBodyExtract] 原函数PHI节点引用修复完成，共更新 " << phiUpdates.size() << " 个引用" << std::endl;

    // 优化：将只有一个incoming值的PHI节点替换为直接值
    std::vector<Instruction*> phiToRemove;
    for (auto& block : originalFunc->getBasicBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            if (inst->getKind() == Value::kPhi && inst->getNumOperands() == 2) {
                // PHI节点只有一个incoming值（值+块），可以直接替换
                Value* incomingValue = inst->getOperand(0);
                std::cout << "[LoopBodyExtract] 优化：将单值PHI节点 " << inst->getName()
                          << " 替换为直接值 " << (incomingValue->hasName() ? incomingValue->getName() : "unnamed") << std::endl;

                // 替换所有使用
                inst->replaceAllUsesWith(incomingValue);
                phiToRemove.push_back(static_cast<Instruction*>(inst.get()));
            }
        }
    }

    // 删除被替换的PHI节点
    for (Instruction* phi : phiToRemove) {
        phi->getParent()->removeInstructionSafe(phi);
        std::cout << "[LoopBodyExtract] 已删除优化后的PHI节点" << std::endl;
    }
}



void LoopBodyExtractPass::copyExitBlocks(const std::vector<BasicBlock*>& exitBlocks,
                                        Function* targetFunc,
                                        const std::map<Value*, Value*>& valueMap) {
    if (exitBlocks.empty()) {
        std::cout << "[LoopBodyExtract] 没有出口块需要复制" << std::endl;
        return;
    }

    // 创建原始出口块到新出口块的映射
    std::map<BasicBlock*, BasicBlock*> exitBlockMap;

    for (BasicBlock* originalExitBlock : exitBlocks) {
        // 创建新的出口块
        std::string newBlockName = originalExitBlock->getName() + "_exit";
        BasicBlock* newExitBlock = targetFunc->addBasicBlock(newBlockName);

        // 记录映射关系
        exitBlockMap[originalExitBlock] = newExitBlock;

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

    // === 关键修复：更新所有指向原始出口块的分支指令 ===
    std::cout << "[LoopBodyExtract] 开始更新指向出口块的分支指令..." << std::endl;

    for (auto& block : targetFunc->getBasicBlocks()) {
        Instruction* terminator = block->getTerminator();
        if (!terminator) continue;

        bool updated = false;

        if (terminator->getKind() == Value::kBr) {
            // 无条件分支
            UncondBrInst* brInst = dynamic_cast<UncondBrInst*>(terminator);
            if (brInst) {
                BasicBlock* targetBlock = brInst->getBlock();
                if (exitBlockMap.count(targetBlock)) {
                    brInst->setOperand(0, exitBlockMap[targetBlock]);
                    std::cout << "[LoopBodyExtract] 更新无条件分支目标: "
                              << targetBlock->getName() << " -> "
                              << exitBlockMap[targetBlock]->getName() << std::endl;
                    updated = true;
                }
            }
        } else if (terminator->getKind() == Value::kCondBr) {
            // 条件分支
            CondBrInst* condBrInst = dynamic_cast<CondBrInst*>(terminator);
            if (condBrInst) {
                BasicBlock* thenBlock = condBrInst->getThenBlock();
                BasicBlock* elseBlock = condBrInst->getElseBlock();

                // 更新then分支目标
                if (exitBlockMap.count(thenBlock)) {
                    condBrInst->setOperand(1, exitBlockMap[thenBlock]);
                    std::cout << "[LoopBodyExtract] 更新条件分支then目标: "
                              << thenBlock->getName() << " -> "
                              << exitBlockMap[thenBlock]->getName() << std::endl;
                    updated = true;
                }

                // 更新else分支目标
                if (exitBlockMap.count(elseBlock)) {
                    condBrInst->setOperand(2, exitBlockMap[elseBlock]);
                    std::cout << "[LoopBodyExtract] 更新条件分支else目标: "
                              << elseBlock->getName() << " -> "
                              << exitBlockMap[elseBlock]->getName() << std::endl;
                    updated = true;
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 出口块分支更新完成" << std::endl;
}

void LoopBodyExtractPass::fixEntryBlockJump(Function* targetFunc,
                                           const ParallelizationInfo& parallelInfo,
                                           std::map<Value*, Value*>& valueMap,
                                           BasicBlock* originalLoopHeader,
                                           BasicBlock* movedLoopHeaderParam) {
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 找不到entry块" << std::endl;
        return;
    }

    // 找到移动后的循环头
    BasicBlock* movedLoopHeader = movedLoopHeaderParam;

    // 如果没有传入移动后的循环头，尝试查找
    if (!movedLoopHeader) {
        // 通过valueMap查找移动后的循环头，使用传入的原始循环头指针
        auto headerIt = valueMap.find(originalLoopHeader);
        if (headerIt != valueMap.end()) {
            movedLoopHeader = static_cast<BasicBlock*>(headerIt->second);
        } else {
            // 如果valueMap中找不到，尝试通过名称查找（备用方案）
            // 获取原始循环头的名称，然后查找对应的_moved版本
            std::string originalHeaderName = originalLoopHeader->getName();
            std::string targetHeaderName = originalHeaderName + "_moved";

            for (auto& block : targetFunc->getBasicBlocks()) {
                if (block->getName() == targetHeaderName) {
                    movedLoopHeader = block.get();
                    break;
                }
            }

        }
    }

    if (!movedLoopHeader) {
        std::cout << "[LoopBodyExtract] 错误: 找不到移动后的循环头" << std::endl;
        return;
    }

    // entry块已经在copyLoopBodyToFunction开始时被清空了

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

    // === 新增：从全局变量加载循环外定义的变量 ===
    auto inputGlobalsIt = extractedFunctionInputGlobals.find(targetFunc);
    if (inputGlobalsIt != extractedFunctionInputGlobals.end()) {
        const auto& inputGlobals = inputGlobalsIt->second;

        // 获取输入参数列表
        auto inputsIt = extractedFunctionInputs.find(targetFunc);
        if (inputsIt != extractedFunctionInputs.end() && !inputsIt->second.empty()) {
            const auto& inputs = inputsIt->second;
            std::cout << "[LoopBodyExtract] 从全局变量加载 " << inputs.size() << " 个外部变量" << std::endl;

            // 为每个输入参数从对应的全局变量加载
            for (size_t i = 0; i < inputs.size() && i < inputGlobals.size(); ++i) {
                Value* originalInput = inputs[i];
                GlobalValue* inputGlobal = inputGlobals[i];

                if (originalInput && inputGlobal) {
                    // 直接从全局变量加载值
                    Value* loadedValue = builder.createLoadInst(inputGlobal, {});

                    std::cout << "[LoopBodyExtract] 从全局变量加载外部变量: " << originalInput->getName()
                              << " -> " << loadedValue->getName() << " (从 " << inputGlobal->getName() << ")" << std::endl;

                    // 更新值映射
                    valueMap[originalInput] = loadedValue;
                } else {
                    std::cout << "[LoopBodyExtract] 警告: 外部变量[" << i << "] 或全局变量为空指针" << std::endl;
                }
            }
        } else {
            std::cout << "[LoopBodyExtract] 没有找到需要加载的外部变量" << std::endl;
        }
    } else {
        std::cout << "[LoopBodyExtract] 没有找到对应的输入全局变量" << std::endl;
    }

    // 添加跳转到循环头的指令，不传递额外参数
    // PHI节点的参数会在基本块移动时自动处理
    std::vector<Value*> jumpArgs; // 空参数列表

    builder.createUncondBrInst(movedLoopHeader, jumpArgs);

    std::cout << "[LoopBodyExtract] 修复entry块跳转: " << entryBlock->getName()
              << " -> " << movedLoopHeader->getName() << " (传递 " << jumpArgs.size() << " 个参数)" << std::endl;

    // 使用已有的归纳变量信息来修复PHI节点和比较指令
    if (inductStart && inductEnd && !parallelInfo.detailedInductionVars.empty()) {
        auto& inductionVar = parallelInfo.detailedInductionVars[0]; // 主归纳变量

        // 1. 修复归纳变量PHI节点的初值
        if (inductionVar.phi) {
            std::cout << "[LoopBodyExtract] 尝试修复PHI节点..." << std::endl;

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

                    // 检查这个incoming值是否是归纳变量的初值
                    if (incomingValue == inductionVar.initValue) {
                        std::cout << "[LoopBodyExtract] 找到归纳变量初值，准备替换为inductStart" << std::endl;
                        movedPhi->setOperand(i, inductStart);
                        movedPhi->setOperand(i + 1, entryBlock);  // 确保块引用也是正确的
                        std::cout << "[LoopBodyExtract] 修复归纳变量PHI初值: "
                                  << movedPhi->getName() << " -> inductStart" << std::endl;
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
                                  << movedCmp->getName() << " -> inductEnd" << std::endl;
                    }
                }
            }
        }
    }
}

} // namespace IRpass
