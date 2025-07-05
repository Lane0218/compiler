#include "ir/passes/loop/LoopOptimization.h"
#include "ir/passes/loop/LICM.h"
#include "ir/passes/loop/StrengthReduction.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/DominatorTree.h"
#include "ir/IRPassInfo.h"
#include "utils/Debug.h"

namespace IRpass
{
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
    LICM(function, loopObjs);
    //StrengthReduction(function, loopObjs);
    changed = true; // 假设LICM总是有改进
    DEBUG_INFO("Loop optimization completed for function: " + function->getName());
    return changed;
}

} // namespace IRpass
