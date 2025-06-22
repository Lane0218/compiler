#pragma once

#include "ir/IR.h"
#include "ir/IRPassManager.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/DominatorTree.h"
#include <vector>
#include <memory>

namespace IRpass {

// 前向声明
class Loop;

// 循环优化Pass类
class LoopOptimizationPass : public FunctionPass {
private:
    // 循环分析器
    std::unique_ptr<LoopAnalysis> loopAnalysis;
    
    // 支配树
    std::unique_ptr<DominatorTree> domTree;

public:
    LoopOptimizationPass() : FunctionPass("LoopOptimization") {}
    
    // 在函数上运行循环优化
    bool runOnFunction(sysy::Function* function) override;
};

// 循环不变量外提 (LICM - Loop Invariant Code Motion)
void LICM(sysy::Function* function, const std::vector<LoopAnalysis::Loop>& loops);

// 循环优化主入口函数
void runLoopOptimizations(sysy::Function* function);

} // namespace IRpass
