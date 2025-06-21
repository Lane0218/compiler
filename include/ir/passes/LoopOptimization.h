// 循环优化
#pragma once
#include "ir/IR.h"
#include <set>
#include <vector>


namespace IRpass {

class LoopInfo {
public:
    struct Loop {
        sysy::BasicBlock* header;
        std::set<sysy::BasicBlock*> blocks;
    };
    explicit LoopInfo(sysy::Function* func);
    void analyze();
    const std::vector<Loop>& getLoops() const { return loops; }
private:
    sysy::Function* function;
    std::vector<Loop> loops;
};

} // namespace IRpass
