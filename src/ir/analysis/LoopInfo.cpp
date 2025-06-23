#include "ir/analysis/LoopInfo.h"
#include "ir/analysis/DominatorTree.h"
#include <queue>
#include <set>

namespace IRpass {

LoopInfo::LoopInfo(DominatorTree* domTree) 
    : mDomTree(domTree), mFunc(domTree->getFunction()) {
    run();
}

LoopInfo::~LoopInfo() {
    for (auto* loop : mTopLevelLoops) {
        delete loop;
    }
}

void LoopInfo::run() {
    mTopLevelLoops.clear();
    mLoopMap.clear();

    if (!mFunc) return;

    for (auto& bb_ptr : mFunc->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        for (auto* succ : bb->getSuccessors()) {
            if (mDomTree->dominates(succ, bb)) { // Back edge found, `succ` is the header.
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
                for (const auto& l : mTopLevelLoops) {
                    if (l->header == succ && l->blocks == loopBlocks) {
                        exists = true; break;
                    }
                }
                if (!exists) {
                    mTopLevelLoops.push_back(new Loop{succ, loopBlocks});
                }
            }
        }
    }
}

} // namespace IRpass
