#include "passes/SimplifyCFG.h"
#include "utils/Debug.h"
#include "IR.h"
#include "IRBuilder.h"
#include "passes/IRUtils.h"
#include "IRPassInfo.h"
#include <set>
#include <unordered_set>
#include <queue>
#include <iostream>

using namespace sysy;

namespace IRpass {



// 合并空块：删除只有无条件跳转的空块
static bool mergeEmptyBlocks(Function* func, IRPassInfoManager* passInfo = nullptr) {
    bool changed = false;
    std::vector<BasicBlock*> toDelete;

    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;
        if (block == func->getEntryBlock()) continue;

        // 检查是否是只有一个无条件跳转的空块
        // 注意：包含phi节点的块不应该被认为是空块
        auto& instructions = block->getInstructions();
        if (instructions.empty()) continue;

        // 检查是否包含phi节点
        bool hasPhiNodes = false;
        for (auto& instPtr : instructions) {
            if (dynamic_cast<PhiInst*>(instPtr.get())) {
                hasPhiNodes = true;
                break;
            } else {
                // phi节点总是在基本块开头，遇到非phi就停止
                break;
            }
        }

        // 如果包含phi节点，不能作为空块合并
        if (hasPhiNodes) continue;

        // 检查是否只有一个无条件跳转指令
        if (instructions.size() != 1) continue;
        Instruction* term = block->getTerminator();
        if (!term || !term->isUnconditional()) continue;

        // 必须有后继块
        if (block->getSuccessors().size() != 1) continue;

        BasicBlock* succ = block->getSuccessors()[0];

        // 确保跳转目标正确
        if (static_cast<UncondBrInst*>(term)->getBlock() != succ) continue;

        // 避免自循环（block跳转到自己）
        if (succ == block) continue;

        // 获取前驱列表
        std::vector<BasicBlock*> preds = block->getPredecessors();

        // 只处理单前驱的空块，避免复杂的phi节点处理
        if (preds.size() != 1) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 跳过多前驱空块: " + block->getName() + " (前驱数: " + std::to_string(preds.size()) + ")");
            continue;
        }

        BasicBlock* pred = preds[0];
        if (!pred) continue;

        // 关键检查：确保合并不会破坏phi节点的语义
        // 检查后继块中的phi节点是否会产生冲突
        bool canSafelyMerge = true;
        for (auto& instPtr : succ->getInstructions()) {
            auto* phi = dynamic_cast<PhiInst*>(instPtr.get());
            if (!phi) break; // phi节点总是在基本块开头

            // 检查phi节点是否同时引用了空块和其前驱块
            bool hasIncomingFromBlock = false;
            bool hasIncomingFromPred = false;

            for (int i = 0; i < phi->getNumIncomings(); i++) {
                if (phi->getIncomingBlock(i) == block) {
                    hasIncomingFromBlock = true;
                }
                if (phi->getIncomingBlock(i) == pred) {
                    hasIncomingFromPred = true;
                }
            }

            // 如果phi节点同时引用空块和其前驱，则不能安全合并
            if (hasIncomingFromBlock && hasIncomingFromPred) {
                canSafelyMerge = false;
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 跳过空块合并: " + block->getName() + " -> " + succ->getName() + " (会导致phi节点冲突)");
                break;
            }
        }

        if (!canSafelyMerge) continue;

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 发现可合并的单前驱空块: " + block->getName() + " -> " + succ->getName() + " (前驱: " + pred->getName() + ")");

        bool allPredsUpdated = true;

        // 更新唯一前驱的跳转目标
        Instruction* predTerm = pred->getTerminator();
        if (!predTerm) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 警告: 前驱块 " + pred->getName() + " 没有终结指令");
            allPredsUpdated = false;
        } else {
            bool termUpdated = false;
            if (auto* br = dynamic_cast<UncondBrInst*>(predTerm)) {
                if (br->getBlock() == block) {
                    br->setOperand(0, succ);
                    termUpdated = true;
                }
            } else if (auto* condbr = dynamic_cast<CondBrInst*>(predTerm)) {
                if (condbr->getThenBlock() == block) {
                    condbr->setOperand(1, succ);
                    termUpdated = true;
                }
                if (condbr->getElseBlock() == block) {
                    condbr->setOperand(2, succ);
                    termUpdated = true;
                }
            }

            if (!termUpdated) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 警告: 无法更新前驱块 " + pred->getName() + " 的终结指令，跳过合并");
                allPredsUpdated = false;
            }
        }

        // 只有在所有前驱都成功更新后才继续
        if (!allPredsUpdated) continue;

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 合并空块: " + block->getName() + " -> " + succ->getName());

        // 更新CFG连接：将所有前驱重新连接到后继
        for (auto* pred : preds) {
            if (!pred) continue;

            // 移除pred -> block的连接
            pred->removeSuccessor(block);

            // 添加pred -> succ的连接（如果还没有的话）
            bool alreadyConnected = false;
            for (auto* predSucc : pred->getSuccessors()) {
                if (predSucc == succ) {
                    alreadyConnected = true;
                    break;
                }
            }
            if (!alreadyConnected) {
                pred->addSuccessor(succ);
            }
        }

        // 更新后继块中的phi节点
        for (auto& instPtr : succ->getInstructions()) {
            auto* phi = dynamic_cast<PhiInst*>(instPtr.get());
            if (!phi) break; // phi节点总是在基本块开头

            // 查找对空块的引用，将其替换为前驱块
            for (int i = 0; i < phi->getNumIncomings(); i++) {
                if (phi->getIncomingBlock(i) == block) {
                    Value* value = phi->getIncomingValue(i);

                    // 删除对空块的引用，添加对前驱块的引用
                    phi->removeIncoming(i);
                    phi->addIncoming(value, pred);

                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 更新phi节点incoming: " + block->getName() + " -> " + pred->getName());
                    break;
                }
            }
        }

        // 更新后继块的前驱列表
        succ->removePredecessor(block);
        for (auto* pred : preds) {
            if (!pred) continue;

            // 添加pred作为succ的前驱（如果还没有的话）
            bool alreadyPred = false;
            for (auto* succPred : succ->getPredecessors()) {
                if (succPred == pred) {
                    alreadyPred = true;
                    break;
                }
            }
            if (!alreadyPred) {
                succ->addPredecessor(pred);
            }
        }

        // 收集待删除块
        toDelete.push_back(block);
        changed = true;
    }

    // 安全删除基本块
    for (auto* block : toDelete) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 删除已合并的空基本块: " + block->getName());

        // 在这个阶段，所有的CFG连接和phi节点都应该已经更新完毕
        // 直接删除基本块即可
        removeBasicBlockSafe(block);
    }

    // 如果删除了基本块，标记分析结果需要刷新
    if (changed && passInfo) {
        passInfo->markStale(func);
    }

    return changed;
}

// 简化无条件跳转链：A -> B -> C，其中B只有无条件跳转，简化为A -> C
static bool simplifyUnconditionalJumpChains(Function* func) {
    bool changed = false;

    // 预先收集所有被phi节点引用的基本块，避免重复扫描
    std::unordered_set<BasicBlock*> phiReferencedBlocks;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& instPtr : bb->getInstructions()) {
            if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                for (int i = 0; i < phi->getNumIncomings(); ++i) {
                    BasicBlock* incomingBlock = phi->getIncomingBlock(i);
                    if (incomingBlock) {
                        phiReferencedBlocks.insert(incomingBlock);
                    }
                }
            }
        }
    }

    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;

        Instruction* term = block->getTerminator();
        if (!term) continue;

        // 处理无条件跳转
        if (term->getKind() == Value::kBr) {
            auto* br = static_cast<UncondBrInst*>(term);
            BasicBlock* target = br->getBlock();
            BasicBlock* finalTarget = target;

            // 跟踪跳转链，找到最终目标
            std::set<BasicBlock*> visited;
            while (finalTarget && finalTarget != block && visited.find(finalTarget) == visited.end()) {
                visited.insert(finalTarget);

                // 检查目标块是否只有一个无条件跳转，且没有其他有用指令
                auto& targetInsts = finalTarget->getInstructions();
                if (targetInsts.size() != 1) break;

                // 确保唯一的指令是无条件跳转
                Instruction* onlyInst = targetInsts.front().get();
                if (!onlyInst || onlyInst->getKind() != Value::kBr) break;

                // 检查这个跳转指令是否被其他地方引用（不应该被引用）
                if (!onlyInst->getUses().empty()) {
                    break;
                }

                // 使用预先收集的phi引用信息，避免重复扫描
                if (phiReferencedBlocks.find(finalTarget) != phiReferencedBlocks.end()) {
                    break;
                }

                auto* targetBr = static_cast<UncondBrInst*>(onlyInst);
                BasicBlock* nextTarget = targetBr->getBlock();

                // 避免无限循环
                if (nextTarget == finalTarget) break;

                finalTarget = nextTarget;
            }

            // 如果找到了不同的最终目标，更新跳转
            if (finalTarget && finalTarget != target && finalTarget != block) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 简化跳转链: " + block->getName() + " -> " + target->getName() + " -> ... -> " + finalTarget->getName());

                // 收集跳转链中的中间块（用于后续清理）
                std::vector<BasicBlock*> intermediateBlocks;
                BasicBlock* current = target;
                while (current && current != finalTarget && visited.find(current) != visited.end()) {
                    if (current->getInstructions().size() == 1 &&
                        current->getTerminator() &&
                        current->getTerminator()->getKind() == Value::kBr) {
                        intermediateBlocks.push_back(current);
                        auto* currentBr = static_cast<UncondBrInst*>(current->getTerminator());
                        current = currentBr->getBlock();
                    } else {
                        break;
                    }
                }

                br->setOperand(0, finalTarget);

                // 正确更新CFG连接：处理跳转链中的所有中间块
                block->removeSuccessor(target);
                block->addSuccessor(finalTarget);

                // 断开跳转链中所有中间块的连接
                BasicBlock* chainCurrent = target;
                while (chainCurrent && chainCurrent != finalTarget && visited.find(chainCurrent) != visited.end()) {
                    chainCurrent->removePredecessor(block);

                    if (chainCurrent->getInstructions().size() == 1 &&
                        chainCurrent->getTerminator() &&
                        chainCurrent->getTerminator()->getKind() == Value::kBr) {
                        auto* currentBr = static_cast<UncondBrInst*>(chainCurrent->getTerminator());
                        BasicBlock* next = currentBr->getBlock();

                        // 断开chainCurrent -> next的连接
                        chainCurrent->removeSuccessor(next);
                        if (next && next != finalTarget) {
                            next->removePredecessor(chainCurrent);
                        }

                        chainCurrent = next;
                    } else {
                        break;
                    }
                }

                // 检查是否已经是前驱，避免重复添加
                bool alreadyPred = false;
                for (auto* pred : finalTarget->getPredecessors()) {
                    if (pred == block) {
                        alreadyPred = true;
                        break;
                    }
                }
                if (!alreadyPred) {
                    finalTarget->addPredecessor(block);
                }

                changed = true;
            }
        }
        // 处理条件跳转
        else if (term->getKind() == Value::kCondBr) {
            auto* condbr = static_cast<CondBrInst*>(term);
            bool branchChanged = false;

            // 处理then分支
            BasicBlock* thenTarget = condbr->getThenBlock();
            BasicBlock* finalThenTarget = thenTarget;
            std::set<BasicBlock*> visitedThen;

            while (finalThenTarget && finalThenTarget != block && visitedThen.find(finalThenTarget) == visitedThen.end()) {
                visitedThen.insert(finalThenTarget);

                auto& targetInsts = finalThenTarget->getInstructions();
                if (targetInsts.size() != 1) break;

                Instruction* onlyInst = targetInsts.front().get();
                if (!onlyInst || onlyInst->getKind() != Value::kBr) break;

                // 检查跳转指令是否被引用
                if (!onlyInst->getUses().empty()) break;

                // 检查这个基本块是否被任何phi节点引用
                bool isReferencedByPhi = false;
                for (auto& bb : func->getBasicBlocks()) {
                    for (auto& instPtr : bb->getInstructions()) {
                        if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                                if (phi->getIncomingBlock(i) == finalThenTarget) {
                                    isReferencedByPhi = true;
                                    break;
                                }
                            }
                            if (isReferencedByPhi) break;
                        }
                    }
                    if (isReferencedByPhi) break;
                }
                if (isReferencedByPhi) break;

                auto* targetBr = static_cast<UncondBrInst*>(onlyInst);
                BasicBlock* nextTarget = targetBr->getBlock();

                if (nextTarget == finalThenTarget) break;
                finalThenTarget = nextTarget;
            }

            if (finalThenTarget && finalThenTarget != thenTarget && finalThenTarget != block) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 简化then分支跳转链: " + block->getName() + " -> " + thenTarget->getName() + " -> ... -> " + finalThenTarget->getName());

                condbr->setOperand(1, finalThenTarget);
                block->removeSuccessor(thenTarget);
                block->addSuccessor(finalThenTarget);

                // 断开then分支跳转链中所有中间块的连接
                BasicBlock* thenCurrent = thenTarget;
                while (thenCurrent && thenCurrent != finalThenTarget && visitedThen.find(thenCurrent) != visitedThen.end()) {
                    thenCurrent->removePredecessor(block);

                    if (thenCurrent->getInstructions().size() == 1 &&
                        thenCurrent->getTerminator() &&
                        thenCurrent->getTerminator()->getKind() == Value::kBr) {
                        auto* currentBr = static_cast<UncondBrInst*>(thenCurrent->getTerminator());
                        BasicBlock* next = currentBr->getBlock();

                        // 断开thenCurrent -> next的连接
                        thenCurrent->removeSuccessor(next);
                        if (next && next != finalThenTarget) {
                            next->removePredecessor(thenCurrent);
                        }

                        thenCurrent = next;
                    } else {
                        break;
                    }
                }

                bool alreadyPred = false;
                for (auto* pred : finalThenTarget->getPredecessors()) {
                    if (pred == block) {
                        alreadyPred = true;
                        break;
                    }
                }
                if (!alreadyPred) {
                    finalThenTarget->addPredecessor(block);
                }

                branchChanged = true;
            }

            // 处理else分支
            BasicBlock* elseTarget = condbr->getElseBlock();
            BasicBlock* finalElseTarget = elseTarget;
            std::set<BasicBlock*> visitedElse;

            while (finalElseTarget && finalElseTarget != block && visitedElse.find(finalElseTarget) == visitedElse.end()) {
                visitedElse.insert(finalElseTarget);

                auto& targetInsts = finalElseTarget->getInstructions();
                if (targetInsts.size() != 1) break;

                Instruction* onlyInst = targetInsts.front().get();
                if (!onlyInst || onlyInst->getKind() != Value::kBr) break;

                // 检查跳转指令是否被引用
                if (!onlyInst->getUses().empty()) break;

                // 检查这个基本块是否被任何phi节点引用
                bool isReferencedByPhi = false;
                for (auto& bb : func->getBasicBlocks()) {
                    for (auto& instPtr : bb->getInstructions()) {
                        if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                                if (phi->getIncomingBlock(i) == finalElseTarget) {
                                    isReferencedByPhi = true;
                                    break;
                                }
                            }
                            if (isReferencedByPhi) break;
                        }
                    }
                    if (isReferencedByPhi) break;
                }
                if (isReferencedByPhi) break;

                auto* targetBr = static_cast<UncondBrInst*>(onlyInst);
                BasicBlock* nextTarget = targetBr->getBlock();

                if (nextTarget == finalElseTarget) break;
                finalElseTarget = nextTarget;
            }

            if (finalElseTarget && finalElseTarget != elseTarget && finalElseTarget != block) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 简化else分支跳转链: " + block->getName() + " -> " + elseTarget->getName() + " -> ... -> " + finalElseTarget->getName());

                condbr->setOperand(2, finalElseTarget);
                block->removeSuccessor(elseTarget);
                block->addSuccessor(finalElseTarget);

                // 断开else分支跳转链中所有中间块的连接
                BasicBlock* elseCurrent = elseTarget;
                while (elseCurrent && elseCurrent != finalElseTarget && visitedElse.find(elseCurrent) != visitedElse.end()) {
                    elseCurrent->removePredecessor(block);

                    if (elseCurrent->getInstructions().size() == 1 &&
                        elseCurrent->getTerminator() &&
                        elseCurrent->getTerminator()->getKind() == Value::kBr) {
                        auto* currentBr = static_cast<UncondBrInst*>(elseCurrent->getTerminator());
                        BasicBlock* next = currentBr->getBlock();

                        // 断开elseCurrent -> next的连接
                        elseCurrent->removeSuccessor(next);
                        if (next && next != finalElseTarget) {
                            next->removePredecessor(elseCurrent);
                        }

                        elseCurrent = next;
                    } else {
                        break;
                    }
                }

                bool alreadyPred = false;
                for (auto* pred : finalElseTarget->getPredecessors()) {
                    if (pred == block) {
                        alreadyPred = true;
                        break;
                    }
                }
                if (!alreadyPred) {
                    finalElseTarget->addPredecessor(block);
                }

                branchChanged = true;
            }

            changed |= branchChanged;
        }
    }

    return changed;
}

// 移除不可达块
static bool removeUnreachableBlocks(Function* func, IRPassInfoManager* passInfo = nullptr) {
    bool changed = false;
    std::vector<BasicBlock*> reachable;
    std::vector<BasicBlock*> stack;
    if (func->getEntryBlock()) stack.push_back(func->getEntryBlock());
    for (size_t i = 0; i < stack.size(); ++i) {
        BasicBlock* cur = stack[i];
        bool already = false;
        for (auto* bb : reachable) if (bb == cur) { already = true; break; }
        if (already) continue;
        reachable.push_back(cur);
        for (auto* succ : cur->getSuccessors()) stack.push_back(succ);
    }
    std::vector<BasicBlock*> toDelete;
    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        bool found = false;
        for (auto* bb : reachable) if (bb == block) { found = true; break; }
        if (!found) toDelete.push_back(block);
    }
    for (auto* block : toDelete) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 移除不可达块: " + block->getName());

        // 1. 清理后继块中的phi引用
        for (auto* succ : block->getSuccessors()) {
            if (!succ) continue;
            for (auto& instPtr : succ->getInstructions()) {
                if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                    phi->removeIncomingValue(block);
                }
            }
            // 从后继块的前驱列表中移除当前块
            succ->removePredecessor(block);
        }

        // 2. 清理前驱块中对当前块的引用
        for (auto* pred : block->getPredecessors()) {
            if (!pred) continue;
            // 从前驱块的后继列表中移除当前块
            pred->removeSuccessor(block);
        }

        // 3. 全局清理对当前块中指令的所有引用
        std::unordered_set<sysy::Instruction*> toDeleteInsts;
        for (auto& instPtr : block->getInstructions()) {
            if (instPtr) {
                toDeleteInsts.insert(instPtr.get());
            }
        }

        // 遍历函数中的所有指令，清理对被删除指令的引用
        for (auto& bb : func->getBasicBlocks()) {
            if (bb.get() == block) continue; // 跳过当前要删除的块
            for (auto& instPtr : bb->getInstructions()) {
                if (instPtr) {
                    for (int i = 0; i < instPtr->getNumOperands(); ++i) {
                        auto* operand = instPtr->getOperand(i);
                        if (operand) {
                            // 直接检查指针是否在待删除集合中，避免dynamic_cast悬空指针
                            if (toDeleteInsts.count(static_cast<sysy::Instruction*>(operand))) {
                                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 清理对已删除指令的引用");
                                instPtr->setOperand(i, nullptr);
                            }
                        }
                    }
                }
            }
        }

        // 4. 清理当前块中所有指令的use-def关系
        for (auto& instPtr : block->getInstructions()) {
            if (instPtr) {
                instPtr->dropAllUses();
                for (int i = instPtr->getNumOperands() - 1; i >= 0; --i) {
                    instPtr->setOperand(i, nullptr);
                }
            }
        }

        // 5. 清空当前块的连接
        block->getPredecessors().clear();
        block->getSuccessors().clear();
        block->getInstructions().clear();

        // 6. 从函数中移除基本块
        func->removeBasicBlock(block);
        changed = true;
    }

    // 如果删除了不可达块，标记分析结果需要刷新
    if (changed && passInfo) {
        passInfo->markStale(func);
    }

    return changed;
}

// 检查是否存在循环引用（更安全的检测）
static bool hasCircularReference(PhiInst* phi, Value* replacement) {
    if (!phi || !replacement) return false;
    if (phi == replacement) return true;

    // 检查replacement是否直接或间接依赖于phi
    std::set<Value*> visited;
    std::queue<Value*> toCheck;
    toCheck.push(replacement);

    while (!toCheck.empty()) {
        Value* current = toCheck.front();
        toCheck.pop();

        if (current == phi) return true;
        if (visited.find(current) != visited.end()) continue;
        visited.insert(current);

        // 如果current是指令，检查其操作数
        if (auto* inst = dynamic_cast<Instruction*>(current)) {
            for (int i = 0; i < inst->getNumOperands(); i++) {
                Value* operand = inst->getOperand(i);
                if (operand && visited.find(operand) == visited.end()) {
                    toCheck.push(operand);
                }
            }
        }
    }

    return false;
}

// 安全地移除只有一个incoming的phi节点
static bool removeSingleIncomingPhi(Function* func) {
    bool changed = false;

    // 收集所有需要处理的phi节点
    std::vector<std::pair<BasicBlock*, PhiInst*>> phisToProcess;

    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;

        for (auto& instPtr : block->getInstructions()) {
            auto* phi = dynamic_cast<PhiInst*>(instPtr.get());
            if (!phi) break; // phi节点总是在基本块的开头

            if (phi->getNumIncomings() == 1) {
                Value* incomingValue = phi->getIncomingValue(0);
                // 只处理简单情况：incoming值不是phi本身，且不为空
                if (incomingValue && incomingValue != phi) {
                    phisToProcess.push_back({block, phi});
                }
            }
        }
    }

    // 安全地处理每个phi节点
    for (auto& pair : phisToProcess) {
        BasicBlock* block = pair.first;
        PhiInst* phi = pair.second;

        // 再次检查phi是否仍然有效且只有一个incoming
        if (phi->getNumIncomings() != 1) continue;

        Value* replacement = phi->getIncomingValue(0);
        if (!replacement || replacement == phi) continue;

        // 检查是否有使用者
        if (phi->getUses().empty()) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 删除无使用者的phi节点: " + phi->getName());
            block->removeInstructionSafe(phi);
            changed = true;
            continue;
        }

        // 安全地替换使用者
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 替换单incoming phi节点: " + phi->getName() + " -> " + replacement->getName());

        try {
            // 创建使用者列表的副本
            std::vector<Use*> usesCopy;
            for (auto* use : phi->getUses()) {
                usesCopy.push_back(use);
            }

            // 逐个替换使用者
            bool allSuccess = true;
            for (auto* use : usesCopy) {
                if (!use || !use->getUser()) {
                    allSuccess = false;
                    break;
                }
                use->setValue(replacement);
            }

            if (allSuccess) {
                block->removeInstructionSafe(phi);
                changed = true;
            } else {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 替换失败，保留phi节点");
            }
        } catch (...) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 替换phi节点时发生异常，跳过");
        }
    }

    return changed;
}

// 恒定条件分支折叠
static bool foldConstantBranches(Function* func) {
    bool changed = false;
    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        Instruction* term = block->getTerminator();
        auto* condbr = dynamic_cast<CondBrInst*>(term);
        if (!condbr) continue;
        Value* cond = condbr->getCondition();
        auto* cval = dynamic_cast<ConstantValue*>(cond);
        if (!cval) continue;
        bool condTrue = cval->getBool();
        BasicBlock* target = condTrue ? condbr->getThenBlock() : condbr->getElseBlock();
        BasicBlock* removed = condTrue ? condbr->getElseBlock() : condbr->getThenBlock();
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 恒定条件分支折叠: " + block->getName() + " 到 " + target->getName());
        // 替换为无条件跳转
        auto& insts = block->getInstructions();
        insts.pop_back();
        IRBuilder builder(block);
        builder.createUncondBrInst(target, {});
        // 更新CFG
        block->removeSuccessor(removed);
        // 清理removed中的phi
        for (auto& instPtr : removed->getInstructions()) {
            if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                phi->removeIncomingValue(block);
            }
        }
        block->getSuccessors().clear();
        block->addSuccessor(target);
        removed->removePredecessor(block);

        if (std::find(target->getPredecessors().begin(), target->getPredecessors().end(), block) == target->getPredecessors().end()) {
            target->addPredecessor(block);
        }
        changed = true;
    }
    return changed;
}

// 简化条件分支：如果then和else分支都跳转到同一个目标，转换为无条件跳转
static bool simplifyRedundantConditionalBranches(Function* func) {
    bool changed = false;

    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;

        Instruction* term = block->getTerminator();
        auto* condbr = dynamic_cast<CondBrInst*>(term);
        if (!condbr) continue;

        BasicBlock* thenBlock = condbr->getThenBlock();
        BasicBlock* elseBlock = condbr->getElseBlock();

        // 如果then和else分支都跳转到同一个目标
        if (thenBlock == elseBlock) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 发现冗余条件分支: " + block->getName() + " (then和else都跳转到 " + thenBlock->getName() + ")");

            // 替换为无条件跳转
            auto& insts = block->getInstructions();
            insts.pop_back(); // 移除条件分支指令

            IRBuilder builder(block);
            builder.createUncondBrInst(thenBlock, {});

            // 更新CFG：移除重复的后继连接
            // 注意：可能thenBlock == elseBlock，所以要小心处理
            block->getSuccessors().clear();
            block->addSuccessor(thenBlock);

            // 更新目标块的前驱：移除重复的前驱
            thenBlock->removePredecessor(block);
            thenBlock->addPredecessor(block);

            changed = true;
        }
    }

    return changed;
}

bool SimplifyCFG::runOnTarget(Function* func) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 运行简化控制流图: " + func->getName());
    bool changed = false;
    bool localChanged;

    // 限制迭代次数，避免在复杂CFG上无限循环
    int maxIterations = 10;
    int iteration = 0;

    do {
        localChanged = false;
        iteration++;

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 迭代 " + std::to_string(iteration) + "/" + std::to_string(maxIterations));

        // 执行所有CFG优化，不分层
        localChanged |= foldConstantBranches(func);
        localChanged |= simplifyRedundantConditionalBranches(func);
        localChanged |= simplifyUnconditionalJumpChains(func);
        localChanged |= mergeEmptyBlocks(func, passInfo);
        localChanged |= removeUnreachableBlocks(func, passInfo);

        changed |= localChanged;

        if (iteration >= maxIterations) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 达到最大迭代次数，停止优化");
            break;
        }
    } while (localChanged);

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SimplifyCFG] 完成简化控制流图: " + func->getName());
    return changed;
}

} // namespace IRpass
