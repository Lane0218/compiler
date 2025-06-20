#include "ir/passes/LoopOptimization.h"
#include "ir/IR.h"
#include <set>
#include <vector>

namespace IRpass {

// 判断inst是否为循环不变量
static bool isLoopInvariant(sysy::Instruction* inst, const std::set<sysy::BasicBlock*>& loopBlocks) {
    // 1. 只处理无副作用的普通指令（不处理store/call/branch等）
    if (inst->getKind() == sysy::Value::kStore ||
        inst->getKind() == sysy::Value::kCall ||
        inst->isTerminator()) return false;
    // 2. 所有操作数都在循环外定义
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (auto* def = dynamic_cast<sysy::Instruction*>(op)) {
            if (loopBlocks.count(def->getParent())) return false;
        }
    }
    return true;
}

// 外提循环不变量
void LICM(sysy::Function* function, const std::vector<IRpass::LoopInfo::Loop>& loops) {
    for (const auto& loop : loops) {
        // 找到循环前驱块（preheader）
        sysy::BasicBlock* preheader = nullptr;
        for (auto* pred : loop.header->getPredecessors()) {
            if (!loop.blocks.count(pred)) {
                preheader = pred;
                break;
            }
        }
        if (!preheader) continue;
        // 收集可外提指令
        std::vector<std::pair<sysy::BasicBlock*, sysy::Instruction*>> toMove;
        for (auto* block : loop.blocks) {
            for (auto it = block->begin(); it != block->end(); ) {
                auto* inst = it->get();
                if (isLoopInvariant(inst, loop.blocks)) {
                    toMove.emplace_back(block, inst);
                    ++it;
                } else {
                    ++it;
                }
            }
        }
        // 外提到preheader末尾（终结符前）
        for (auto& [fromBlock, inst] : toMove) {
            // 从原block移除
            auto& instList = fromBlock->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == inst) {
                    instList.erase(it);
                    break;
                }
            }
            // 插入preheader终结符前
            auto& preList = preheader->getInstructions();
            auto termIt = preList.end();
            for (auto it = preList.begin(); it != preList.end(); ++it) {
                if ((*it)->isTerminator()) {
                    termIt = it;
                    break;
                }
            }
            preList.insert(termIt, std::unique_ptr<sysy::Instruction>(inst));
            inst->setParent(preheader);
        }
    }
}

} // namespace IRpass
