#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include <vector>
#include <memory>

namespace IRpass {

// 前向声明
class Loop;

// 循环优化Pass类
class LoopOptimizationPass : public FunctionPass {
public:
    explicit LoopOptimizationPass() : FunctionPass("LoopOptimization") {}
    
    // 在函数上运行循环优化
    bool runOnTarget(sysy::Function* function) override;
};

// 循环不变量外提 (LICM - Loop Invariant Code Motion)
void LICM(sysy::Function* function, const std::vector<IRpass::Loop>& loops);

// 强度削弱 (Strength Reduction)
void StrengthReduction(sysy::Function* function, const std::vector<IRpass::Loop>& loops);

// 循环剥除 (Loop Peeling)
void runLoopPeeling(sysy::Function* function);

// 循环优化主入口函数
void runLoopOptimizations(sysy::Function* function);

} // namespace IRpass
