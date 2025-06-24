#pragma once

#include "ir/IR.h"
#include "ir/IRPassManager.h"
#include "ir/IRPassInfo.h"
#include <vector>
#include <memory>

namespace IRpass {

// 前向声明
class Loop;

// 循环优化Pass类
class LoopOptimizationPass : public FunctionPass {
private:
    sysy::Module* module_ = nullptr;
    // 循环分析器
    std::unique_ptr<LoopAnalysis> loopAnalysis;
    
    // 支配树
    std::unique_ptr<DominatorTree> domTree;

public:
    explicit LoopOptimizationPass(sysy::Module* module) : FunctionPass("LoopOptimization"), module_(module) {}
    
    // 在函数上运行循环优化
    bool runOnTarget(sysy::Function* function) override;
};

// 循环不变量外提 (LICM - Loop Invariant Code Motion)
void LICM(sysy::Function* function, const std::vector<Loop>& loops);

// 强度削弱 (Strength Reduction)
void StrengthReduction(sysy::Function* function, const std::vector<Loop>& loops);

// 循环优化主入口函数
void runLoopOptimizations(sysy::Function* function);

} // namespace IRpass
