#include "ir/passes/LoopOptimization.h"
#include "ir/analysis/DominatorTree.h"
#include <queue>
#include <set>

namespace IRpass {

LoopInfo::LoopInfo(sysy::Function* func) : function(func) {}

void LoopInfo::analyze() {
    loops.clear();
    if (!function) return;
    IRpass::DominatorTree domTree(function);
    domTree.build();
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        for (auto* succ : bb->getSuccessors()) {
            if (domTree.dominates(succ, bb)) { // 反向边，succ为循环头
                // 收集循环体
                std::set<sysy::BasicBlock*> loopBlocks;
                std::queue<sysy::BasicBlock*> q;
                loopBlocks.insert(succ);
                if (bb != succ) q.push(bb);
                while (!q.empty()) {
                    auto* cur = q.front(); q.pop();
                    if (loopBlocks.insert(cur).second) {
                        for (auto* pred : cur->getPredecessors()) {
                            q.push(pred);
                        }
                    }
                }
                // 检查是否已记录该循环
                bool exists = false;
                for (const auto& l : loops) {
                    if (l.header == succ && l.blocks == loopBlocks) {
                        exists = true; break;
                    }
                }
                if (!exists) {
                    loops.push_back({succ, loopBlocks});
                }
            }
        }
    }
}

} // namespace IRpass
