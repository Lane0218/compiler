#include "passes/TailRecursionElimination.h"
#include "IRBuilder.h"
#include "passes/IRUtils.h"
#include "utils/Debug.h"
#include <algorithm>

namespace IRpass {

TailRecursionEliminationPass::TailRecursionEliminationPass()
    : FunctionPass("TailRecursionElimination") {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
        "[TailRecElim] TailRecursionEliminationPass 构造函数被调用");
}

bool TailRecursionEliminationPass::runOnTarget(sysy::Function* function) {
    std::cerr << "[TailRecElim] 开始处理函数: " << (function ? function->getName() : "NULL") << std::endl;

    if (!function || function->isExternal()) {
        std::cerr << "[TailRecElim] 函数为空或外部函数，跳过" << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 函数有效，开始分析: " << function->getName() << std::endl;
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
        "[TailRecElim] 分析函数: " + function->getName());

    bool isChange = false;
    std::vector<sysy::CallInst*> tail_call_vec;

    std::cerr << "[TailRecElim] 开始收集尾递归调用" << std::endl;

    // 收集所有尾递归调用
    try {
        for (auto& bb : function->getBasicBlocks()) {
            std::cerr << "[TailRecElim] 检查基本块: " << bb->getName() << std::endl;

            for (auto& inst : bb->getInstructions()) {
                if (auto callInstPtr = dynamic_cast<sysy::CallInst*>(inst.get())) {
                    std::cerr << "[TailRecElim] 发现调用指令，检查是否为尾递归" << std::endl;

                    if (callInstPtr->getCallee() == function && isTailRecursiveCall(callInstPtr, function)) {
                        tail_call_vec.push_back(callInstPtr);
                        std::cerr << "[TailRecElim] 发现尾递归调用！" << std::endl;
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                            "[TailRecElim] 发现尾递归调用");
                    }
                }
            }
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 收集尾递归调用时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 收集完成，找到 " << tail_call_vec.size() << " 个尾递归调用" << std::endl;

    if (tail_call_vec.empty()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
            "[TailRecElim] 函数 " + function->getName() + " 中没有尾递归调用");
        return false;
    }

    // 保存原始参数信息
    std::cerr << "[TailRecElim] 获取函数entry块" << std::endl;
    auto oldEntry = function->getEntryBlock();
    if (!oldEntry) {
        std::cerr << "[TailRecElim] 错误：无法获取entry块" << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 获取函数参数" << std::endl;
    std::vector<sysy::Argument*> originalArgs;
    try {
        for (const auto& arg : oldEntry->getArguments()) {
            if (arg) {
                originalArgs.push_back(arg.get());
                std::cerr << "[TailRecElim] 参数: " << arg->getName() << std::endl;
            }
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 获取参数时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 函数有 " << originalArgs.size() << " 个参数" << std::endl;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
        "[TailRecElim] 函数 " + function->getName() + " 中发现 " +
        std::to_string(tail_call_vec.size()) + " 个尾递归调用");

    // 检查参数是否被直接使用，还是通过alloca间接使用
    std::cerr << "[TailRecElim] 开始检查参数使用方式" << std::endl;
    bool hasIndirectParamUsage = false;
    try {
        for (size_t i = 0; i < originalArgs.size(); ++i) {
            auto* arg = originalArgs[i];
            if (!arg) {
                std::cerr << "[TailRecElim] 警告：参数 " << i << " 为空" << std::endl;
                continue;
            }

            std::cerr << "[TailRecElim] 检查参数 " << i << ": " << arg->getName() << std::endl;

            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                "[TailRecElim] 检查参数 " + arg->getName() + " 的使用");

            std::cerr << "[TailRecElim] 获取参数 " << arg->getName() << " 的使用列表" << std::endl;
            auto uses = arg->getUses();
            std::cerr << "[TailRecElim] 参数 " << arg->getName() << " 有 " << uses.size() << " 个使用" << std::endl;

            size_t j = 0;
            for (auto* use : uses) {
                std::cerr << "[TailRecElim] 检查使用 " << j << std::endl;
                if (!use) {
                    std::cerr << "[TailRecElim] 警告：使用 " << j << " 为空" << std::endl;
                    ++j;
                    continue;
                }

                std::cerr << "[TailRecElim] 获取使用者" << std::endl;
                auto* user = use->getUser();
                if (!user) {
                    std::cerr << "[TailRecElim] 警告：使用者为空" << std::endl;
                    continue;
                }

                std::cerr << "[TailRecElim] 检查使用者类型" << std::endl;
                // 如果参数被store指令使用，说明是间接使用
                if (user->getKind() == sysy::Value::kStore) {
                    hasIndirectParamUsage = true;
                    std::cerr << "[TailRecElim] 参数 " << arg->getName() << " 被store指令使用" << std::endl;
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                        "[TailRecElim] 参数 " + arg->getName() + " 被store指令使用");
                    break;
                }
                ++j;
            }
            if (hasIndirectParamUsage) break;
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 检查参数使用时发生异常: " << e.what() << std::endl;
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
            "[TailRecElim] 检查参数使用时发生异常: " + std::string(e.what()));
        return false;
    }

    std::cerr << "[TailRecElim] 参数使用检查完成" << std::endl;

    if (hasIndirectParamUsage) {
        std::cerr << "[TailRecElim] 函数使用间接参数访问，跳过优化" << std::endl;
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
            "[TailRecElim] 函数 " + function->getName() + " 使用间接参数访问，暂时跳过优化");
        return false;
    }

    // 移除复杂度限制，继续调试
    std::cerr << "[TailRecElim] 函数有 " << function->getBasicBlocks().size() << " 个基本块，继续优化" << std::endl;

    std::cerr << "[TailRecElim] 开始执行尾递归优化" << std::endl;
    isChange = true;

    // 首先要在func的entry前再添加一个entry,以及对应的无条件跳转指令
    // oldEntry和originalArgs已经在前面获取了

    std::cerr << "[TailRecElim] 创建新entry基本块" << std::endl;
    auto newEntry = new sysy::BasicBlock("newEntry");

    std::cerr << "[TailRecElim] 为新entry基本块创建参数" << std::endl;
    // 为新entry基本块创建与原来entry基本块相同的参数
    std::vector<sysy::Argument*> newArgs;
    try {
        for (const auto& arg : originalArgs) {
            std::cerr << "[TailRecElim] 创建参数: " << arg->getName() << std::endl;
            auto* newArg = newEntry->createArgument(arg->getType(), arg->getName());
            newArgs.push_back(newArg);
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 创建参数时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 将新entry基本块添加到函数" << std::endl;
    try {
        function->addBasicBlock(newEntry);
        std::cerr << "[TailRecElim] 新entry基本块添加成功" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 添加新entry基本块时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 开始重排序基本块" << std::endl;
    // 将新entry块移动到函数开头
    std::vector<sysy::BasicBlock*> newOrder;
    newOrder.push_back(newEntry);  // 新entry块在最前面

    std::cerr << "[TailRecElim] 收集其他基本块" << std::endl;
    // 添加其他所有基本块
    try {
        for (auto& bb : function->getBasicBlocks()) {
            if (bb.get() != newEntry) {
                std::cerr << "[TailRecElim] 添加基本块: " << bb->getName() << std::endl;
                newOrder.push_back(bb.get());
            }
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 收集基本块时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 执行基本块重排序" << std::endl;
    // 重新排列基本块
    try {
        function->reorderBasicBlocks(newOrder);
        std::cerr << "[TailRecElim] 基本块重排序成功" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 基本块重排序时发生异常: " << e.what() << std::endl;
        return false;
    }

    // 现在newEntry是新的入口，oldEntry是第二个块
    std::cerr << "[TailRecElim] 建立CFG连接" << std::endl;
    // 建立newEntry到oldEntry的连接
    try {
        newEntry->addSuccessor(oldEntry);
        oldEntry->addPredecessor(newEntry);
        std::cerr << "[TailRecElim] CFG连接建立成功" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 建立CFG连接时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 创建IRBuilder" << std::endl;
    // 创建从newEntry到oldEntry的跳转指令
    sysy::IRBuilder newEntryBuilder(newEntry);

    std::cerr << "[TailRecElim] 准备跳转参数" << std::endl;
    // 获取新entry基本块的参数作为跳转参数
    std::vector<sysy::Value*> jumpArgs;
    try {
        for (auto* arg : newArgs) {
            jumpArgs.push_back(arg);
        }
        std::cerr << "[TailRecElim] 准备了 " << jumpArgs.size() << " 个跳转参数" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 准备跳转参数时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 创建跳转指令" << std::endl;
    try {
        // 在LLVM IR中，无条件跳转不能带参数，参数通过PHI节点传递
        newEntryBuilder.createUncondBrInst(oldEntry, {});
        std::cerr << "[TailRecElim] 跳转指令创建成功" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 创建跳转指令时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 开始移动alloca指令" << std::endl;
    // 移动alloca指令从oldEntry到newEntry
    try {
        auto& oldInsts = oldEntry->getInstructions();
        auto& newInsts = newEntry->getInstructions();

        std::cerr << "[TailRecElim] 收集alloca指令" << std::endl;
        // 收集所有alloca指令
        std::vector<std::unique_ptr<sysy::Instruction>> allocaInsts;

        for (auto it = oldInsts.begin(); it != oldInsts.end();) {
            if ((*it)->getKind() == sysy::Value::kAlloca) {
                std::cerr << "[TailRecElim] 找到alloca指令" << std::endl;
                auto inst = std::move(*it);
                inst->setParent(newEntry);
                allocaInsts.push_back(std::move(inst));
                it = oldInsts.erase(it);
            } else {
                ++it;
            }
        }

        std::cerr << "[TailRecElim] 移动 " << allocaInsts.size() << " 个alloca指令" << std::endl;
        // 将alloca指令添加到新entry块的开头（在跳转指令之前）
        auto insertPos = newInsts.begin();
        for (auto& inst : allocaInsts) {
            newInsts.insert(insertPos, std::move(inst));
        }
        std::cerr << "[TailRecElim] alloca指令移动完成" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 移动alloca指令时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 开始分析参数变化模式" << std::endl;

    // 分析哪些参数在递归调用中发生了变化
    std::vector<bool> parameterChanges(originalArgs.size(), false);
    std::vector<std::vector<sysy::Value*>> recursiveCallArgs(tail_call_vec.size());

    try {
        for (size_t callIdx = 0; callIdx < tail_call_vec.size(); ++callIdx) {
            auto* tailCall = tail_call_vec[callIdx];
            auto callArgs = tailCall->getArguments();

            std::cerr << "[TailRecElim] 分析尾调用 " << callIdx << " 的参数" << std::endl;

            // 将range转换为vector以便索引访问
            std::vector<sysy::Value*> callArgVec;
            for (auto* arg : callArgs) {
                callArgVec.push_back(arg);
            }
            recursiveCallArgs[callIdx] = callArgVec;

            for (size_t i = 0; i < callArgVec.size() && i < originalArgs.size(); ++i) {
                // 对比函数定义参数和尾递归调用参数
                std::cerr << "[TailRecElim] 对比参数 " << i << ": 函数定义参数=" << originalArgs[i]->getName()
                         << " vs 尾调用参数值=" << callArgVec[i] << std::endl;
                if (callArgVec[i] != originalArgs[i]) {
                    parameterChanges[i] = true;
                    std::cerr << "[TailRecElim] 参数 " << i << " (" << originalArgs[i]->getName()
                             << ") 需要PHI节点: 函数参数=" << originalArgs[i]
                             << " vs 尾调用参数=" << callArgVec[i] << std::endl;
                } else {
                    std::cerr << "[TailRecElim] 参数 " << i << " (" << originalArgs[i]->getName()
                             << ") 相同，不需要PHI节点" << std::endl;
                }
            }
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 分析参数变化时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 开始创建PHI节点" << std::endl;

    // 重要：在清除指令之前，先收集所有需要替换的参数使用
    // 因为清除指令会使使用列表中的指针变成无效
    std::cerr << "[TailRecElim] 在清除指令前收集参数使用信息" << std::endl;
    std::vector<std::vector<std::pair<sysy::User*, int>>> allUsesToReplace(originalArgs.size());

    try {
        for (size_t i = 0; i < originalArgs.size(); ++i) {
            auto* originalArg = originalArgs[i];
            std::cerr << "[TailRecElim] 收集参数 " << i << " (" << originalArg->getName() << ") 的使用" << std::endl;

            for (auto* use : originalArg->getUses()) {
                auto* user = use->getUser();
                if (!user) continue;

                int index = use->getIndex();
                allUsesToReplace[i].push_back({user, index});
            }
            std::cerr << "[TailRecElim] 参数 " << originalArg->getName() << " 有 " << allUsesToReplace[i].size() << " 个使用" << std::endl;
        }
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 收集参数使用时发生异常: " << e.what() << std::endl;
        return false;
    }

    std::cerr << "[TailRecElim] 在oldEntry开头插入PHI节点" << std::endl;
    // 在oldEntry的开头插入PHI节点，不清除原有指令
    sysy::IRBuilder headerBuilder(oldEntry, oldEntry->getInstructions().begin());

    std::cerr << "[TailRecElim] 开始创建PHI节点，参数数量: " << newArgs.size() << std::endl;
    // 只为发生变化的参数创建PHI节点，保持参数对应关系
    std::vector<sysy::PhiInst*> phiInsts(newArgs.size(), nullptr);  // 使用nullptr占位
    std::vector<sysy::Value*> parameterValues(newArgs.size());      // 存储每个参数对应的值

    try {
        for (size_t i = 0; i < newArgs.size(); ++i) {
            auto* arg = newArgs[i];

            if (parameterChanges[i]) {
                // 只为不同的参数创建PHI节点
                std::cerr << "[TailRecElim] 创建PHI节点 " << i << " for 变化参数: " << arg->getName() << std::endl;

                auto* newPhi = headerBuilder.createPhiInst(arg->getType(), arg->getName() + "_phi");
                std::cerr << "[TailRecElim] PHI节点创建成功，添加incoming值" << std::endl;

                // 添加来自newEntry的函数参数作为第一个incoming值
                newPhi->addIncoming(arg, newEntry);
                phiInsts[i] = newPhi;
                parameterValues[i] = newPhi;

                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[TailRecElim] 为变化参数 " + arg->getName() + " 创建PHI节点");
            } else {
                // 相同的参数直接使用原始参数，不创建PHI节点
                std::cerr << "[TailRecElim] 参数 " << i << " (" << arg->getName() << ") 相同，直接使用原始参数" << std::endl;
                phiInsts[i] = nullptr;
                parameterValues[i] = arg;

                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[TailRecElim] 参数 " + arg->getName() + " 相同，直接使用");
            }
        }
        std::cerr << "[TailRecElim] PHI节点创建完成" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 创建PHI节点时发生异常: " << e.what() << std::endl;
        return false;
    }

    // 不需要创建额外的跳转，保持原有的指令流

    std::cerr << "[TailRecElim] 开始替换参数使用" << std::endl;
    // 使用预先收集的使用信息替换参数使用为对应的值（PHI节点或原始参数）
    try {
        for (size_t i = 0; i < originalArgs.size() && i < parameterValues.size() && i < allUsesToReplace.size(); ++i) {
            auto* originalArg = originalArgs[i];
            auto* replacementValue = parameterValues[i];
            auto& usesToReplace = allUsesToReplace[i];

            std::cerr << "[TailRecElim] 替换参数 " << i << ": " << originalArg->getName() << std::endl;
            std::cerr << "[TailRecElim] 准备替换 " << usesToReplace.size() << " 个使用" << std::endl;

            // 执行替换，跳过PHI节点本身
            size_t replacedCount = 0;
            for (auto& [user, index] : usesToReplace) {
                // 跳过我们刚创建的PHI节点
                bool skipThisUse = false;
                for (size_t j = 0; j < phiInsts.size(); ++j) {
                    if (phiInsts[j] && user == phiInsts[j]) {
                        skipThisUse = true;
                        break;
                    }
                }

                if (!skipThisUse) {
                    std::cerr << "[TailRecElim] 执行替换 " << replacedCount << std::endl;
                    user->setOperand(index, replacementValue);
                    ++replacedCount;
                    std::cerr << "[TailRecElim] 替换 " << replacedCount-1 << " 完成" << std::endl;
                }
            }

            std::cerr << "[TailRecElim] 参数 " << originalArg->getName() << " 替换了 " << replacedCount << " 个使用" << std::endl;
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                "[TailRecElim] 替换了参数 " + originalArg->getName() + " 的 " +
                std::to_string(replacedCount) + " 个使用");
        }
        std::cerr << "[TailRecElim] 参数使用替换完成" << std::endl;
    } catch (const std::exception& e) {
        std::cerr << "[TailRecElim] 替换参数使用时发生异常: " << e.what() << std::endl;
        return false;
    }

    // 对于每一个尾调用call指令生成相应的无条件跳转指令
    for (auto tail_callInst : tail_call_vec) {
        // 保存基本块指针，避免删除指令后指针失效
        auto* tailCallBB = tail_callInst->getParent();

        // 删除所有后继连接
        auto& successors = tailCallBB->getSuccessors();
        for (auto bbnextIter = successors.begin(); bbnextIter != successors.end();) {
            auto bbnext = *bbnextIter;
            bbnextIter++;
            tailCallBB->removeSuccessor(bbnext);
            bbnext->removePredecessor(tailCallBB);
        }

        auto& curBBInsts = tailCallBB->getInstructions();
        auto callInstPos = std::find_if(curBBInsts.begin(), curBBInsts.end(),
            [tail_callInst](const std::unique_ptr<sysy::Instruction>& inst) {
                return inst.get() == tail_callInst;
            });

        // 为PHI节点添加来自尾调用的incoming值
        auto callArgs = tail_callInst->getArguments();
        std::vector<sysy::Value*> callArgVec;
        for (auto* arg : callArgs) {
            callArgVec.push_back(arg);
        }

        for (size_t i = 0; i < phiInsts.size() && i < callArgVec.size(); ++i) {
            if (phiInsts[i] != nullptr) {  // 只为有PHI节点的参数添加incoming值
                // 添加来自尾调用的参数值作为第二个incoming值
                phiInsts[i]->addIncoming(callArgVec[i], tailCallBB);
                std::cerr << "[TailRecElim] 为PHI节点 " << i << " 添加尾调用incoming值: " << callArgVec[i] << std::endl;
            }
        }

        // 创建跳转指令，在LLVM IR中无条件跳转不能带参数
        sysy::IRBuilder callBuilder(tailCallBB, callInstPos);
        // 参数通过PHI节点传递，跳转指令不带参数
        callBuilder.createUncondBrInst(oldEntry, {});

        // 建立CFG连接
        tailCallBB->addSuccessor(oldEntry);
        oldEntry->addPredecessor(tailCallBB);

        // 安全删除尾调用指令和后续的返回指令
        auto nextIt = std::next(callInstPos);
        sysy::ReturnInst* returnInst = nullptr;
        if (nextIt != curBBInsts.end()) {
            returnInst = dynamic_cast<sysy::ReturnInst*>(nextIt->get());
        }

        // 使用安全删除方法
        tailCallBB->removeInstructionSafe(tail_callInst);
        if (returnInst) {
            tailCallBB->removeInstructionSafe(returnInst);
        }
    }

    if (isChange) {
        functionsOptimized++;
        tailCallsEliminated += tail_call_vec.size();
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
            "[TailRecElim] 成功优化函数: " + function->getName());

        // 标记分析信息为过期
        if (passInfo) {
            passInfo->markStale(function);
        }
    }

    return isChange;
}

bool TailRecursionEliminationPass::isTailRecursiveCall(sysy::CallInst* callInst,
                                                      sysy::Function* function) {
    // 检查是否调用自身
    if (callInst->getCallee() != function) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
            "[TailRecElim] 调用的不是自身函数");
        return false;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
        "[TailRecElim] 发现自递归调用，检查是否为尾递归");

    // 检查是否是最后一个指令（在返回指令之前）
    bool isTail = isLastInstructionBeforeReturn(callInst);

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
        "[TailRecElim] 尾递归检查结果: " + std::string(isTail ? "是" : "否"));

    return isTail;
}

bool TailRecursionEliminationPass::isLastInstructionBeforeReturn(sysy::CallInst* callInst) {
    sysy::BasicBlock* bb = callInst->getParent();
    auto& instructions = bb->getInstructions();

    // 找到调用指令的位置
    auto callIt = std::find_if(instructions.begin(), instructions.end(),
        [callInst](const std::unique_ptr<sysy::Instruction>& inst) {
            return inst.get() == callInst;
        });

    if (callIt == instructions.end()) {
        return false;
    }

    // 检查调用指令后的指令
    auto nextIt = std::next(callIt);

    // 简化检查：只要下一个指令是返回指令且返回调用结果，就认为是尾递归
    if (nextIt != instructions.end()) {
        auto* inst = nextIt->get();
        if (auto retInst = dynamic_cast<sysy::ReturnInst*>(inst)) {
            // 如果返回值是调用指令的结果，或者都是void，则是尾递归
            if (!retInst->hasReturnValue() && callInst->getType()->isVoid()) {
                return true;
            }
            if (retInst->hasReturnValue() && retInst->getReturnValue() == callInst) {
                return true;
            }
        }
    }

    return false;
}

} // namespace IRpass