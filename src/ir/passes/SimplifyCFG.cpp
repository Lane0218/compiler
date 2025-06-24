#include "ir/passes/SimplifyCFG.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/passes/IRUtils.h"
#include <set>
#include <iostream>

using namespace sysy;

namespace IRpass {

// 合并空块：只有一条无条件跳转且前驱/后继唯一
static bool mergeEmptyBlocks(Function* func) {
    bool changed = false;
    std::vector<BasicBlock*> toDelete;
    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;
        if (block == func->getEntryBlock()) continue;
        if (block->getPredecessors().size() == 1 && block->getSuccessors().size() == 1) {
            BasicBlock* pred = block->getPredecessors()[0];
            BasicBlock* succ = block->getSuccessors()[0];
            if (pred->getSuccessors().size() == 1 && succ->getPredecessors().size() == 1) {
                Instruction* term = block->getTerminator();
                if (!term || !term->isUnconditional()) continue;
                if (static_cast<UncondBrInst*>(term)->getBlock() != succ) continue;
                // 修改pred的终结指令
                Instruction* predTerm = pred->getTerminator();
                if (auto* br = dynamic_cast<UncondBrInst*>(predTerm)) {
                    if (br->getBlock() == block) {
                        br->setOperand(0, succ);
                    }
                } else if (auto* condbr = dynamic_cast<CondBrInst*>(predTerm)) {
                    if (condbr->getThenBlock() == block) {
                        condbr->setOperand(1, succ);
                    }
                    if (condbr->getElseBlock() == block) {
                        condbr->setOperand(2, succ);
                    }
                }
                // 更新CFG
                pred->removeSuccessor(block);
                pred->addSuccessor(succ);
                succ->removePredecessor(block);
                succ->addPredecessor(pred);
                // 收集待删除块
                toDelete.push_back(block);
                changed = true;
            }
        }
    }
    for (auto* block : toDelete) {
        block->getPredecessors().clear();
        block->getSuccessors().clear();
        block->getInstructions().clear();
        func->removeBasicBlock(block);
    }
    return changed;
}

// 移除不可达块
static bool removeUnreachableBlocks(Function* func) {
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
        // 清理phi引用
        for (auto* succ : block->getSuccessors()) {
            for (auto& instPtr : succ->getInstructions()) {
                if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                    phi->removeIncomingValue(block);
                }
            }
        }
        block->getPredecessors().clear();
        block->getSuccessors().clear();
        block->getInstructions().clear();
        func->removeBasicBlock(block);
        changed = true;
    }
    return changed;
}

// 移除只有一个incoming的phi节点
static bool removeSingleIncomingPhi(Function* func) {
    bool changed = false;
    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        auto& insts = block->getInstructions();
        for (auto it = insts.begin(); it != insts.end(); ) {
            auto* phi = dynamic_cast<PhiInst*>(it->get());
            if (!phi) break;
            if (phi->getNumIncomings() == 1) {
                Value* v = phi->getIncomingValue(0);
                phi->replaceAllUsesWith(v);
                it = insts.erase(it);
                changed = true;
            } else {
                ++it;
            }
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
        changed = true;
    }
    return changed;
}

bool SimplifyCFG::runOnTarget(Function* func) {
    bool changed = false;
    bool localChanged;
    do {
        localChanged = false;
        localChanged |= mergeEmptyBlocks(func);
        localChanged |= removeUnreachableBlocks(func);
        localChanged |= removeSingleIncomingPhi(func);
        localChanged |= foldConstantBranches(func);
        changed |= localChanged;
    } while (localChanged);
    return changed;
}

} // namespace IRpass
