#include "ir/passes/LoopOptimization.h"
#include "ir/passes/StrengthReduction.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/DominatorTree.h"
#include "ir/IRPassInfo.h"
#include "utils/Debug.h"

namespace IRpass
{

// TODO: 实现循环优化Pass
// 暂时为空实现，避免链接错误

// 循环优化主入口
void runLoopOptimizations(sysy::Function* function, sysy::Module* module) {
    if (!function || !module) return;
    IRPassInfoManager passMgr(module);
    auto* domInfo = passMgr.getDomTreeInfo(function);
    auto* loopInfo = passMgr.getLoopInfo(function);
    if (!loopInfo) return;
    auto& loops = loopInfo->getLoops();
    std::vector<IRpass::Loop> loopObjs;
    for (auto* ptr : loops) {
        if (ptr) loopObjs.push_back(*ptr);
    }
    LICM(function, loopObjs);
    //StrengthReduction(function, loopObjs);
    DEBUG_INFO("Loop optimization completed for function: " + function->getName());
}

// LoopOptimizationPass实现
bool LoopOptimizationPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;
    sysy::Module* module = this->module_;
    if (!module) return false;
    DEBUG_INFO("Running loop optimization on function: " + function->getName());
    IRPassInfoManager passMgr(module);
    auto* domInfo = passMgr.getDomTreeInfo(function);
    auto* loopInfo = passMgr.getLoopInfo(function);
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
    StrengthReduction(function, loopObjs);
    changed = true; // 假设LICM总是有改进
    DEBUG_INFO("Loop optimization completed for function: " + function->getName());
    return changed;
}

} // namespace IRpass
