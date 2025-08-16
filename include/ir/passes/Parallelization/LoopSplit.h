
#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/passes/LoopUnrolling.h"
#include <vector>
#include <map>
#include <unordered_set>

namespace IRpass {

// 循环分割Pass
class LoopSplit : public GenericPass<sysy::Function> {
public:
    LoopSplit() : GenericPass<sysy::Function>("LoopSplit") {}

    bool runOnTarget(sysy::Function* function) override;

private:
    // 循环分裂分析函数
    bool canSplitLoop(const Loop* loop);
    bool performLoopSplit(Loop* loop);

    // 辅助函数
    bool hasConditionalBranch(const Loop* loop);
    bool isSimpleLoop(const Loop* loop);
    sysy::BasicBlock* findConditionalBlock(const Loop* loop);

    // 循环分裂核心函数
    bool isLoopSplittable(const Loop* loop, sysy::BasicBlock* condBlock);
    bool splitLoopAtCondition(Loop* loop, sysy::BasicBlock* condBlock);

    // 循环分裂辅助函数
    bool isInvariantCondition(sysy::Value* condition, const Loop* loop);
    sysy::BasicBlock* createNewLoop(Loop* originalLoop, sysy::BasicBlock* condBlock, bool trueBranch);
    sysy::BasicBlock* findInnerConditionalBlock(const Loop* loop);
    bool performActualLoopSplit(Loop* loop, sysy::BasicBlock* innerCondBlock);
};

} // namespace IRpass
