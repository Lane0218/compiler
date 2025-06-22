// 循环优化
#pragma once
#include "ir/IR.h"
#include <set>
#include <vector>
#include <map>

namespace IRpass {

class DominatorTree;

class LoopInfo {
public:
    struct Loop {
        sysy::BasicBlock* header;
        std::set<sysy::BasicBlock*> blocks;
    };
    explicit LoopInfo(DominatorTree* domTree);
    ~LoopInfo();

    void run();

    const std::vector<Loop>& getLoops() const { return loops; }
    sysy::Function* getFunction() const { return mFunc; }
    DominatorTree* getDomTree() const { return mDomTree; }
    
private:
    void findLoops(sysy::BasicBlock* bb, std::set<sysy::BasicBlock*>& visited);
    
    DominatorTree* mDomTree;
    sysy::Function* mFunc;
    std::vector<Loop> loops;
    std::vector<Loop*> mTopLevelLoops;
    std::map<sysy::BasicBlock*, Loop*> mLoopMap;
};

} // namespace IRpass
