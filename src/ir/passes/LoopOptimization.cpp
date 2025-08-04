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

    // 重新计算分析信息（因为SimplifyCFG修改了CFG）
    try {
        // 确保分析结果是最新的
        passInfo->ensureFresh(function);

        auto* domInfo = passInfo->getDomTreeInfo(function);
        if (!domInfo) {
            DEBUG_INFO("Failed to compute dominance info for function: " + function->getName());
            return false;
        }

        // 重新分析循环信息，因为SCCP可能已经删除了一些基本块
        passInfo->markStale(function);
        passInfo->ensureFresh(function);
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

        std::vector<IRpass::Loop> loopObjs;
        for (auto* ptr : loops) {
            if (ptr) {
                loopObjs.push_back(*ptr);
            }
        }

        if (loopObjs.empty()) {
            DEBUG_INFO("No valid loops found");
            return false;
        }

        // 运行LICM优化
        LICM(function, loopObjs);

        // 运行强度削弱优化
        StrengthReduction(function, loopObjs);

        DEBUG_INFO("Loop optimization completed for function: " + function->getName());
        return true;

    } catch (const std::exception& e) {
        DEBUG_INFO("Exception in loop optimization: " + std::string(e.what()));
        return false;
    } catch (...) {
        DEBUG_INFO("Unknown exception in loop optimization");
        return false;
    }
}

} // namespace IRpass
