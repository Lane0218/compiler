#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include <vector>
#include <set>
#include <map>

namespace IRpass {

// 循环信息结构（重命名避免冲突）
struct ParallelParallelLoopInfo {
    sysy::BasicBlock* header;           // 循环头
    sysy::BasicBlock* preheader;       // 前置块
    sysy::BasicBlock* latch;           // 回边块
    std::vector<sysy::BasicBlock*> exits; // 出口块
    std::set<sysy::BasicBlock*> blocks;   // 循环内的所有块
    sysy::Value* inductionVar;         // 归纳变量
    sysy::Value* startValue;           // 起始值
    sysy::Value* endValue;             // 结束值
    sysy::Value* stepValue;            // 步长
    int exitCondition; // 退出条件类型（简化为int）
    int nestingLevel;                  // 嵌套层次
    
    ParallelLoopInfo() : header(nullptr), preheader(nullptr), latch(nullptr),
             inductionVar(nullptr), startValue(nullptr),
             endValue(nullptr), stepValue(nullptr), nestingLevel(0) {}
};

// 循环简化Pass - 将循环转换为规范形式
class LoopSimplifyPass : public GenericPass<sysy::Function> {
public:
    LoopSimplifyPass() : GenericPass<sysy::Function>("LoopSimplify") {}

    bool runOnTarget(sysy::Function* function) override;
    
private:
    // 检测函数中的所有循环
    std::vector<ParallelLoopInfo> detectLoops(sysy::Function* function);

    // 确保循环有唯一的preheader
    bool ensurePreheader(ParallelLoopInfo& loop, sysy::Function* function);

    // 确保循环有唯一的backedge
    bool ensureSingleBackedge(ParallelLoopInfo& loop, sysy::Function* function);

    // 确保循环有专用的出口块
    bool ensureDedicatedExits(ParallelLoopInfo& loop, sysy::Function* function);

    // 检测归纳变量
    bool detectInductionVariable(ParallelLoopInfo& loop);
    bool isInductionVariablePattern(sysy::PhiInst* phi, const ParallelLoopInfo& loop);
    void analyzeInductionVariableProperties(sysy::PhiInst* phi, ParallelLoopInfo& loop);

    // 分析循环边界
    bool analyzeLoopBounds(ParallelLoopInfo& loop);
    bool isLoopExitCondition(sysy::Value* condition, const ParallelLoopInfo& loop);
    void extractLoopBounds(sysy::Value* condition, ParallelLoopInfo& loop);
    
    // 辅助函数
    bool isBackEdge(sysy::BasicBlock* from, sysy::BasicBlock* to);
    sysy::BasicBlock* createNewBasicBlock(const std::string& name, sysy::Function* function);
    void redirectBranches(sysy::BasicBlock* from, sysy::BasicBlock* oldTarget, 
                         sysy::BasicBlock* newTarget);
    
    // 循环嵌套分析
    void analyzeLoopNesting(std::vector<ParallelLoopInfo>& loops);
    bool isNestedLoop(const ParallelLoopInfo& inner, const ParallelLoopInfo& outer);


};

} // namespace IRpass
