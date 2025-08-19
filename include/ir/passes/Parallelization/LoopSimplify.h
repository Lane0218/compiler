#pragma once

#include "IRPassManager.h"
#include "analysis/LoopAnalysis.h"
#include "IR.h"

namespace IRpass {

// 循环简化Pass - 纯结构变换，为后续优化准备标准化的循环形式
class LoopSimplifyPass : public GenericPass<sysy::Function> {
public:
    LoopSimplifyPass() : GenericPass<sysy::Function>("LoopSimplify") {}
    ~LoopSimplifyPass() = default;

    bool runOnTarget(sysy::Function* function) override;

private:
    LoopInfo* loopInfo_ = nullptr;
    
    // 主处理流程
    bool initializeAnalysis(sysy::Function* function);
    bool simplifyAllLoops(sysy::Function* function);
    
    // 核心简化操作
    bool ensurePreheader(Loop* loop, sysy::Function* function);
    bool ensureSingleLatch(Loop* loop, sysy::Function* function);
    bool ensureDedicatedExits(Loop* loop, sysy::Function* function);
    
    // 基础工具方法
    sysy::BasicBlock* createNewBasicBlock(const std::string& name, sysy::Function* function);
    sysy::BasicBlock* createNewBasicBlockBefore(const std::string& name, sysy::Function* function, sysy::BasicBlock* beforeBlock);
    void redirectBranches(sysy::BasicBlock* from, sysy::BasicBlock* oldTarget,
                         sysy::BasicBlock* newTarget);
    void updatePhiNodes(sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred,
                       sysy::BasicBlock* target);
    void updatePhiNodesForPreheader(const std::vector<sysy::BasicBlock*>& externalPreds,
                                   sysy::BasicBlock* preheader, sysy::BasicBlock* header);
    void updatePhiNodesForDedicatedExit(const std::vector<sysy::BasicBlock*>& exitingBlocks,
                                       sysy::BasicBlock* dedicatedExit, sysy::BasicBlock* exitBlock);

    // 辅助方法
    int getLoopDepth(Loop* loop);
    bool containsBlock(Loop* loop, sysy::BasicBlock* block);
    void cleanupInvalidPointers(sysy::Function* function);

    // 调试打印方法
    void printFunctionInfo(sysy::Function* function);
    void printLoopInfo(Loop* loop, int depth = 0);
    void printBasicBlockInfo(sysy::BasicBlock* bb);
};

} // namespace IRpass