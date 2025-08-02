#include "LoopOptimization.h"
#include "LoopLICM.h"
#include "LoopStrengthReduction.h"
#include "LoopPeeling.h"
#include "LoopUnrolling.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/DominatorTree.h"
#include "IRPassInfo.h"
#include "Debug.h"
#include <iostream>

namespace IRpass
{

// 构造函数实现
LoopOptimizationPass::LoopOptimizationPass() : FunctionPass("LoopOptimization") {
}

// 实现循环优化Pass
bool LoopOptimizationPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;
    DEBUG_INFO("Running loop optimization on function: " + function->getName());
    auto* domInfo = passInfo->getDomTreeInfo(function);
    auto* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        DEBUG_INFO("No loops found in function: " + function->getName());
        return false;
    }
    auto& loops = loopInfo->getLoops();
    if (loops.empty()) {
        DEBUG_INFO("No loops found in function: " + function->getName());
        return false;
    }
    DEBUG_INFO("Found " + std::to_string(loops.size()) + " loops in function: " + function->getName());
    bool changed = false;
    std::vector<IRpass::Loop> loopObjs;
    for (auto* ptr : loops) {
        if (ptr) loopObjs.push_back(*ptr);
    }
    
    // 运行LICM优化
    LICM(function, loopObjs);
    
    // 运行强度削弱优化
    StrengthReduction(function, loopObjs);

    
    // 运行循环展开Pass
    //runLoopUnroll(function, passInfo);
    //passInfo->refresh(function);
    
    changed = true; 
    DEBUG_INFO("Loop optimization completed for function: " + function->getName());
    return changed;
}

} // namespace IRpass
