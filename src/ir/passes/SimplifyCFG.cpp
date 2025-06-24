#include "ir/passes/SimplifyCFG.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/passes/IRUtils.h"
#include <set>
#include <iostream>

using namespace sysy;

namespace IRpass {

bool SimplifyCFG::runOnTarget(Function* func) {
    bool changed = false;
    bool localChanged;
    do {
        localChanged = runonfunction(func);
        changed = changed || localChanged;
    } while (localChanged);
    return changed;
}

bool SimplifyCFG::runonfunction(Function* func) {
    if (!func) return false;
    bool changed = false;
    std::vector<BasicBlock*> blocksToDelete;

    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        if (!block) continue;
        if (block->getPredecessors().size() == 1 && block->getSuccessors().size() == 1) {
            BasicBlock* pred = block->getPredecessors()[0];
            BasicBlock* succ = block->getSuccessors()[0];
            Instruction* term = block->getTerminator();
            // 检查 block 的最后一条指令是无条件跳转到 succ
            if (!term || !term->isUnconditional()) continue;
            if (static_cast<UncondBrInst*>(term)->getBlock() != succ) continue;

            // 修改 pred 的终结指令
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
            blocksToDelete.push_back(block);
            changed = true;
            std::cout << "[SimplifyCFG] 合并块: " << block->getName() << " 到 " << pred->getName() << std::endl;
        }
    
    
    }
    // 统一删除
    for (auto* block : blocksToDelete) {
        block->getPredecessors().clear();
        block->getSuccessors().clear();
        block->getInstructions().clear();
        func->removeBasicBlock(block);
    }
    return changed;
}

} // namespace IRpass
