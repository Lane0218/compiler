#include "passes/FunctionInlining.h"
#include "Debug.h"
#include "passes/IRUtils.h"
#include "IRBuilder.h"
#include <algorithm>
#include <queue>
#include <iostream>

namespace IRpass {

FunctionInliningPass::FunctionInliningPass()
    : ModulePass("FunctionInlining"),
      functionsInlined(0),
      callSitesInlined(0),
      instructionsAdded(0) {
}

bool FunctionInliningPass::runOnTarget(sysy::Module* module) {
    if (!module) return false;

    std::cout << "[FunctionInlining] Starting function inlining optimization" << std::endl;
    std::cerr << "[FunctionInlining] DEBUG: Starting function inlining optimization" << std::endl;

    bool changed = false;
    bool madeProgress = true;

    // 迭代内联，直到没有更多可内联的函数
    while (madeProgress) {
        madeProgress = false;

        // 收集所有可内联的函数
        std::vector<sysy::Function*> candidateFunctions;
        auto* functions = module->getFunctions();

        for (auto& pair : *functions) {
            sysy::Function* func = pair.second;

            // 跳过外部函数和空函数
            if (!func || func->isExternal()) {
                continue;
            }

            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Checking function: " + func->getName());
            if (shouldInlineFunction(func, module)) {
                candidateFunctions.push_back(func);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function " + func->getName() + " is candidate for inlining");
            } else {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function " + func->getName() + " is NOT candidate for inlining");
            }
        }

        // 按函数大小排序，优先内联小函数
        std::sort(candidateFunctions.begin(), candidateFunctions.end(),
                 [this](sysy::Function* a, sysy::Function* b) {
                     return getFunctionSize(a) < getFunctionSize(b);
                 });

        // 尝试内联每个候选函数
        for (sysy::Function* func : candidateFunctions) {
            if (inlineFunction(func, module)) {
                changed = true;
                madeProgress = true;
                functionsInlined++;


                // 删除已内联的函数（如果没有其他引用）
                auto callSites = getCallSites(func, module);
                if (callSites.empty()) {
                    // 从模块中移除函数
                    functions->erase(func->getName());
                }
            }
        }
    }

    if (changed) {
    }

    return changed;
}

bool FunctionInliningPass::shouldInlineFunction(sysy::Function* function, sysy::Module* module) {
    if (!function || function->isExternal()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function is null or external");
        return false;
    }

    // 不内联main函数
    if (function->getName() == "main") {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Skipping main function");
        return false;
    }

    // 检查是否为递归函数
    if (isRecursiveFunction(function)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function is recursive");
        return false;
    }

    // 主要条件：检查是否所有调用点的参数都是常量
    if (hasAllConstantArgumentCallSites(function, module)) {
        // 通过函数的入口基本块获取参数个数
        auto entryBlock = function->getEntryBlock();
        int paramCount = 0;
        if (entryBlock) {
            auto args = entryBlock->getArguments();
            paramCount = std::distance(args.begin(), args.end());
        }

        std::cout << "[FunctionInlining] Function " << function->getName() << " has call sites with all constant arguments, eligible for inlining" << std::endl;
        return true;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function " + function->getName() + " does not have call sites with all constant arguments");
    return false;
}

int FunctionInliningPass::getFunctionSize(sysy::Function* function) {
    int size = 0;
    for (auto& bb : function->getBasicBlocks()) {
        size += bb->getInstructions().size();
    }
    return size;
}

int FunctionInliningPass::getCallFrequency(sysy::Function* function, sysy::Module* module) {
    int frequency = 0;
    auto* functions = module->getFunctions();

    for (auto& pair : *functions) {
        sysy::Function* caller = pair.second;
        if (caller == function) continue;

        for (auto& bb : caller->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                if (auto* callInst = dynamic_cast<sysy::CallInst*>(inst.get())) {
                    if (callInst->getCallee() == function) {
                        frequency++;
                    }
                }
            }
        }
    }

    return frequency;
}

bool FunctionInliningPass::isRecursiveFunction(sysy::Function* function) {
    for (auto& bb : function->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto* callInst = dynamic_cast<sysy::CallInst*>(inst.get())) {
                if (callInst->getCallee() == function) {
                    return true;
                }
            }
        }
    }
    return false;
}

bool FunctionInliningPass::hasAllConstantArgumentCallSites(sysy::Function* function, sysy::Module* module) {
    auto callSites = getCallSites(function, module);
    if (callSites.empty()) {
        return false; // 没有调用点，不内联
    }

    // 检查每个调用点
    for (sysy::CallInst* callSite : callSites) {
        auto args = callSite->getArguments();

        // 检查这个调用点的所有参数是否都是常量
        bool allConstant = true;
        for (auto arg : args) {
            if (!dynamic_cast<sysy::ConstantValue*>(arg)) {
                allConstant = false;
                break;
            }
        }

        if (allConstant) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Found call site with all constant arguments for function " + function->getName());
            return true; // 只要有一个调用点的参数都是常量，就可以内联
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] No call sites with all constant arguments found for function " + function->getName());
    return false;
}

std::vector<sysy::CallInst*> FunctionInliningPass::getCallSites(sysy::Function* function, sysy::Module* module) {
    std::vector<sysy::CallInst*> callSites;
    auto* functions = module->getFunctions();

    for (auto& pair : *functions) {
        sysy::Function* caller = pair.second;
        if (caller == function) continue;

        for (auto& bb : caller->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                if (auto* callInst = dynamic_cast<sysy::CallInst*>(inst.get())) {
                    if (callInst->getCallee() == function) {
                        callSites.push_back(callInst);
                    }
                }
            }
        }
    }

    return callSites;
}

bool FunctionInliningPass::inlineFunction(sysy::Function* function, sysy::Module* module) {
    auto callSites = getCallSites(function, module);
    if (callSites.empty()) {
        return false;
    }
    
    bool changed = false;
    std::vector<sysy::CallInst*> successfulInlines;
    
    // 内联所有调用点
    for (sysy::CallInst* callSite : callSites) {
        // 检查调用点是否仍然有效（没有被之前的操作删除）
        if (callSite && callSite->getParent() && callSite->getParent()->getParent()) {
            if (inlineCallSite(callSite)) {
                changed = true;
                callSitesInlined++;
                successfulInlines.push_back(callSite);
            }
        }
    }

    return changed;
}

bool FunctionInliningPass::inlineCallSite(sysy::CallInst* callInst) {
    if (!callInst) return false;

    // 安全检查：确保调用指令仍然有效
    if (!callInst->getParent() || !callInst->getParent()->getParent()) {
        std::cout << "[FunctionInlining] Call instruction is no longer valid, skipping" << std::endl;
        return false;
    }

    sysy::Function* callee = callInst->getCallee();
    sysy::BasicBlock* callBlock = callInst->getParent();
    sysy::Function* caller = callBlock->getParent();

    if (!callee || !callBlock || !caller) {
        return false;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Attempting to inline " + callee->getName() + " into " + caller->getName());

    // 使用你的真正函数体内联逻辑
    return inlineWithYourLogic(callInst);
}

void FunctionInliningPass::cloneFunctionBody(sysy::Function* callee, sysy::CallInst* callSite,
                                           std::unordered_map<sysy::Value*, sysy::Value*>& valueMap) {
    sysy::Function* caller = callSite->getParent()->getParent();
    sysy::IRBuilder builder;

    // 首先克隆所有基本块
    for (auto& bb : callee->getBasicBlocks()) {
        auto* newBB = caller->addBasicBlock(bb->getName() + "_inlined");
        valueMap[bb.get()] = newBB;
    }

    // 然后克隆所有指令
    for (auto& bb : callee->getBasicBlocks()) {
        auto* newBB = dynamic_cast<sysy::BasicBlock*>(valueMap[bb.get()]);
        if (!newBB) continue;

        builder.setInsertPoint(newBB);

        for (auto& inst : bb->getInstructions()) {
            // 跳过返回指令，稍后特殊处理
            if (dynamic_cast<sysy::ReturnInst*>(inst.get())) {
                continue;
            }

            // 使用IRUtils中的cloneInstruction函数
            auto clonedInstPtr = IRpass::cloneInstruction(inst.get());
            if (clonedInstPtr) {
                sysy::Instruction* clonedInst = clonedInstPtr.release();
                clonedInst->setParent(newBB);
                newBB->getInstructions().push_back(std::unique_ptr<sysy::Instruction>(clonedInst));

                // 更新操作数映射
                updateOperandReferences(clonedInst, valueMap);
                valueMap[inst.get()] = clonedInst;
            }
        }
    }

    // 第二遍：更新所有分支指令的目标块
    for (auto& bb : callee->getBasicBlocks()) {
        auto* newBB = dynamic_cast<sysy::BasicBlock*>(valueMap[bb.get()]);
        if (!newBB) continue;

        builder.setInsertPoint(newBB);

        for (auto& inst : bb->getInstructions()) {
            if (auto* brInst = dynamic_cast<sysy::UncondBrInst*>(inst.get())) {
                // 克隆无条件分支
                auto* targetBB = brInst->getBlock();
                if (valueMap.find(targetBB) != valueMap.end()) {
                    auto* newTargetBB = dynamic_cast<sysy::BasicBlock*>(valueMap[targetBB]);
                    std::vector<sysy::Value*> args;
                    for (auto arg : brInst->getArguments()) {
                        args.push_back(valueMap.count(arg) ? valueMap[arg] : arg);
                    }
                    builder.createUncondBrInst(newTargetBB, args);
                }
            } else if (auto* condBrInst = dynamic_cast<sysy::CondBrInst*>(inst.get())) {
                // 克隆条件分支
                auto* condition = condBrInst->getCondition();
                auto* thenBB = condBrInst->getThenBlock();
                auto* elseBB = condBrInst->getElseBlock();

                if (valueMap.find(thenBB) != valueMap.end() && valueMap.find(elseBB) != valueMap.end()) {
                    auto* newCondition = valueMap.count(condition) ? valueMap[condition] : condition;
                    auto* newThenBB = dynamic_cast<sysy::BasicBlock*>(valueMap[thenBB]);
                    auto* newElseBB = dynamic_cast<sysy::BasicBlock*>(valueMap[elseBB]);

                    std::vector<sysy::Value*> thenArgs, elseArgs;
                    for (auto arg : condBrInst->getThenArguments()) {
                        thenArgs.push_back(valueMap.count(arg) ? valueMap[arg] : arg);
                    }
                    for (auto arg : condBrInst->getElseArguments()) {
                        elseArgs.push_back(valueMap.count(arg) ? valueMap[arg] : arg);
                    }

                    builder.createCondBrInst(newCondition, newThenBB, newElseBB, thenArgs, elseArgs);
                }
            }
        }
    }
}

void FunctionInliningPass::handleReturnValues(sysy::Function* callee, sysy::CallInst* callSite,
                                            const std::unordered_map<sysy::Value*, sysy::Value*>& valueMap) {
    // 收集所有返回指令及其对应的新基本块
    std::vector<std::pair<sysy::ReturnInst*, sysy::BasicBlock*>> returnInfo;

    for (auto& bb : callee->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto* retInst = dynamic_cast<sysy::ReturnInst*>(inst.get())) {
                auto* newBB = dynamic_cast<sysy::BasicBlock*>(valueMap.at(bb.get()));
                if (newBB) {
                    returnInfo.push_back({retInst, newBB});
                }
            }
        }
    }

    if (returnInfo.empty()) {
        return;
    }

    // 获取调用点后的基本块
    sysy::BasicBlock* afterCallBlock = nullptr;
    sysy::Function* caller = callSite->getParent()->getParent();

    // 查找名为 "after_inline" 的基本块
    for (auto& bb : caller->getBasicBlocks()) {
        if (bb->getName().find("after_inline") != std::string::npos) {
            afterCallBlock = bb.get();
            break;
        }
    }

    if (!afterCallBlock) {
        return;
    }

    // 如果函数有返回值
    if (callee->getReturnType() && !callee->getReturnType()->isVoid()) {
        sysy::IRBuilder builder(afterCallBlock);
        builder.setPosition(afterCallBlock->begin());

        if (returnInfo.size() == 1) {
            // 单个返回值，直接替换
            sysy::Value* returnValue = returnInfo[0].first->getReturnValue();
            if (returnValue && valueMap.find(returnValue) != valueMap.end()) {
                callSite->replaceAllUsesWith(valueMap.at(returnValue));
            }
        } else {
            // 多个返回值，创建PHI节点
            auto* phiInst = builder.createPhiInst(callee->getReturnType(), "inlined_ret");

            for (auto& [retInst, retBB] : returnInfo) {
                sysy::Value* returnValue = retInst->getReturnValue();
                if (returnValue) {
                    sysy::Value* mappedValue = valueMap.count(returnValue) ? valueMap.at(returnValue) : returnValue;
                    phiInst->addIncoming(mappedValue, retBB);
                }
            }

            callSite->replaceAllUsesWith(phiInst);
        }
    }

    // 为每个返回点创建跳转到after_inline块的指令
    sysy::IRBuilder builder;
    for (auto& [retInst, retBB] : returnInfo) {
        builder.setInsertPoint(retBB);
        builder.createUncondBrInst(afterCallBlock, {});
    }
}



void FunctionInliningPass::printStatistics() const {
    std::cout << "=== Function Inlining Statistics ===" << std::endl;
    std::cout << "Functions inlined: " << functionsInlined << std::endl;
    std::cout << "Call sites inlined: " << callSitesInlined << std::endl;
    std::cout << "Instructions added: " << instructionsAdded << std::endl;
}

void FunctionInliningPass::resetStatistics() {
    functionsInlined = 0;
    callSitesInlined = 0;
    instructionsAdded = 0;
}

// 辅助函数：更新指令的操作数引用
void FunctionInliningPass::updateOperandReferences(sysy::Instruction* inst,
                                                   std::unordered_map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!inst) return;

    // 更新所有操作数的引用，避免自引用
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: updateOperandReferences - instruction has " + std::to_string(inst->getNumOperands()) + " operands");

    for (int i = 0; i < inst->getNumOperands(); ++i) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Processing operand " + std::to_string(i));

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: About to call getOperand(" + std::to_string(i) + ")");
        sysy::Value* operand = nullptr;
        try {
            operand = inst->getOperand(i);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Successfully got operand " + std::to_string(i));
        } catch (...) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Exception when getting operand " + std::to_string(i));
            continue;
        }

        if (!operand) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Operand " + std::to_string(i) + " is null, skipping");
            continue;
        }

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Operand " + std::to_string(i) + " is not null, checking mapping");

        if (valueMap.find(operand) != valueMap.end()) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Found mapping for operand " + std::to_string(i));

            sysy::Value* newValue = valueMap[operand];
            if (!newValue) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: WARNING - New value for operand " + std::to_string(i) + " is null!");
                continue;
            }

            // 避免自引用：不允许指令将自己设置为自己的操作数
            if (newValue != inst) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: About to set operand " + std::to_string(i) + " to new value");
                inst->setOperand(i, newValue);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: Successfully set operand " + std::to_string(i));
            } else {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] WARNING: Avoided self-reference in instruction for operand " + std::to_string(i));
            }
        } else {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: No mapping found for operand " + std::to_string(i));
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] DEBUG: updateOperandReferences completed");
}

// 严格按照你的逻辑实现函数内联 - 暂时简化版本，只验证条件
bool FunctionInliningPass::inlineWithYourLogic(sysy::CallInst* call) {
    if (!call) return false;

    auto callee = call->getCallee();         // 被调用的需要被展开的函数
    auto nowBB = call->getParent();          // call->block()
    auto caller = nowBB->getParent();        // nowBB->function()

    if (!callee || !nowBB || !caller) return false;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Checking inline conditions for " + callee->getName());

    // 检查是否只有一个基本块且只有一个返回语句
    size_t blockCount = 0;
    for (auto& bb : callee->getBasicBlocks()) {
        blockCount++;
    }
    if (blockCount != 1) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function has multiple basic blocks (" + std::to_string(blockCount) + "), not supported yet");
        return false;
    }

    auto* entryBB = callee->getEntryBlock();
    auto& instructions = entryBB->getInstructions();

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function has " + std::to_string(instructions.size()) + " instructions");

    // 找到返回指令
    sysy::ReturnInst* retInst = nullptr;
    for (auto& inst : instructions) {
        if (auto* ret = dynamic_cast<sysy::ReturnInst*>(inst.get())) {
            retInst = ret;
            break;
        }
    }

    if (!retInst) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] No return instruction found");
        return false;
    }

    if (!retInst->getReturnValue()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Void return found");
        return false;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] All conditions met for inlining " + callee->getName());
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function has " + std::to_string(std::distance(call->getArguments().begin(), call->getArguments().end())) + " arguments");

    // 执行实际的内联
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Performing actual function inlining using IRUtils");

    // 创建参数映射：函数参数 -> 调用参数
    std::unordered_map<sysy::Value*, sysy::Value*> valueMap;
    auto calleeArgs = entryBB->getArguments();
    auto callArgs = call->getArguments();

    size_t argIndex = 0;
    for (auto& arg : calleeArgs) {
        if (argIndex < static_cast<size_t>(std::distance(callArgs.begin(), callArgs.end()))) {
            auto argIter = callArgs.begin();
            std::advance(argIter, argIndex);
            valueMap[arg.get()] = *argIter;
            argIndex++;
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Created parameter mapping for " + std::to_string(valueMap.size()) + " parameters");

    // 获取返回值
    sysy::Value* returnValue = retInst->getReturnValue();
    if (!returnValue) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] No return value found");
        return false;
    }

    // 检查返回值是否是直接参数
    if (valueMap.find(returnValue) != valueMap.end()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Return value is a direct parameter, performing direct replacement");

        // 直接替换调用的所有使用
        sysy::Value* replacementValue = valueMap[returnValue];
        call->replaceAllUsesWith(replacementValue);

        // 从基本块中删除调用指令
        auto& instructions = nowBB->getInstructions();
        for (auto it = instructions.begin(); it != instructions.end(); ++it) {
            if (it->get() == call) {
                // 在删除指令之前，清理其所有操作数的使用关系
                call->clearAllOperands();
                instructions.erase(it);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Successfully removed call instruction");
                break;
            }
        }

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Successfully inlined function " + callee->getName() + " (direct parameter return)");
        return true;
    } else {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Return value requires function body cloning");

        // 克隆函数体来处理复杂的返回值
        return inlineWithBodyCloning(call, callee, entryBB, retInst, valueMap);
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Successfully inlined function " + callee->getName());
    return true; // 返回true表示成功内联
}

// 参考现有实现的正确函数体克隆
bool FunctionInliningPass::inlineWithBodyCloning(sysy::CallInst* call, sysy::Function* callee,
                                                  sysy::BasicBlock* entryBB, sysy::ReturnInst* retInst,
                                                  std::unordered_map<sysy::Value*, sysy::Value*>& valueMap) {
    auto nowBB = call->getParent();
    auto& instructions = entryBB->getInstructions();

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Starting body cloning using correct method for " + callee->getName());
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Function has " + std::to_string(instructions.size()) + " instructions to clone");

    // 找到调用指令的位置
    auto& nowInstructions = nowBB->getInstructions();
    auto callIter = std::find_if(nowInstructions.begin(), nowInstructions.end(),
                                [call](const std::unique_ptr<sysy::Instruction>& inst) {
                                    return inst.get() == call;
                                });

    if (callIter == nowInstructions.end()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Could not find call instruction");
        return false;
    }

    // 使用新的IRUtils方法直接克隆到指定位置
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Using IRUtils cloneInstructionsAt method");

    // 将valueMap转换为std::map类型（IRUtils需要）
    std::map<sysy::Value*, sysy::Value*> stdValueMap(valueMap.begin(), valueMap.end());

    // 使用新的IRUtils方法直接克隆到调用指令之前
    // 注意：这里应该克隆到调用指令之前，而不是之后
    IRpass::cloneInstructionsAt(entryBB, nowBB, callIter, stdValueMap);

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Cloned instructions directly to target position using IRUtils");

    // 将std::map的结果转换回std::unordered_map
    for (const auto& pair : stdValueMap) {
        valueMap[pair.first] = pair.second;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Successfully moved all cloned instructions to target block");

    // 获取返回值并替换调用指令
    sysy::Value* returnValue = retInst->getReturnValue();
    std::cout << "[FunctionInlining] DEBUG: Looking for return value in mapping, valueMap size: " << valueMap.size() << std::endl;
    std::cout << "[FunctionInlining] DEBUG: Return value pointer: " << returnValue << std::endl;

    // 调试：打印映射中的所有键
    for (const auto& pair : valueMap) {
        std::cout << "[FunctionInlining] DEBUG: Mapping key: " << pair.first << " -> " << pair.second << std::endl;
    }

    if (valueMap.find(returnValue) != valueMap.end()) {
        call->replaceAllUsesWith(valueMap[returnValue]);
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] Replaced call with return value");
    } else {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[FunctionInlining] ERROR: Return value not found in mapping after cloning!");
        return false;
    }

    // 删除调用指令 - 使用更安全的方法
    bool callRemoved = false;
    for (auto it = nowInstructions.begin(); it != nowInstructions.end(); ++it) {
        if (it->get() == call) {
            // 在删除指令之前，清理其所有操作数的使用关系
            call->clearAllOperands();
            nowInstructions.erase(it);
            callRemoved = true;
            std::cout << "[FunctionInlining] Successfully removed call instruction" << std::endl;
            break;
        }
    }
    
    if (!callRemoved) {
        std::cout << "[FunctionInlining] WARNING: Failed to remove call instruction!" << std::endl;
        return false;
    }

    std::cout << "[FunctionInlining] Successfully completed function body cloning!" << std::endl;
    return true;
}



} // namespace IRpass
