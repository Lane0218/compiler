#pragma once

#include "ir/IR.h"
#include "ir/IRPassInfo.h"
#include <set>
#include <vector>
#include <queue>
#include <unordered_map>

namespace IRpass {

class Loop;
class LoopInfo; // 前置声明
class DomTreeInfo; // 前置声明

// 循环分析器（只做分析，不持有数据）
class LoopAnalysis {
public:
    LoopAnalysis() = default;
    ~LoopAnalysis() = default;

    // 分析接口：分析结果写入 LoopInfo
    void analyze(sysy::Function* func, DomTreeInfo* domTreeInfo, LoopInfo* loopInfo);
    
    // 兼容性接口：构建并返回 LoopInfo
    LoopInfo* build(sysy::Function* func);

    // 循环检测方法
    bool isLoopHeader(sysy::BasicBlock* block, DomTreeInfo* domInfo);
    bool isLoopLatch(sysy::BasicBlock* block, LoopInfo* loopInfo);
    bool isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header, DomTreeInfo* domInfo);
    bool isLoopExitBlock(sysy::BasicBlock* exitBlock, LoopInfo* loopInfo);

    // 查找循环头中变量的当前值
    sysy::Value* findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca);

private:
    // 核心分析算法
    void collectLoops(sysy::Function* func, LoopInfo* loopInfo, DomTreeInfo* domInfo);
    void analyzeLoopStructure(IRpass::Loop* loop, sysy::Function* func);
    void addLoopBlocks(sysy::Function* func, sysy::BasicBlock* header, sysy::BasicBlock* tail, LoopInfo* loopInfo);
    void loopGetExits(IRpass::Loop* loop, sysy::Function* func);
};

// 循环信息检查类
class LoopInfoCheck {
public:
    static void run(sysy::Function* func, LoopInfo* loopInfo);
};

} // namespace IRpass 