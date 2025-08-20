#include "passes/LoopOptimization.h"
#include "passes/LoopLICM.h"
#include "passes/LoopStrengthReduction.h"
#include "passes/LoopUnrolling.h"
#include "passes/LoopInterchange.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/DominatorTree.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "IRPassInfo.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>

namespace IRpass
{

// 构造函数实现
LoopOptimizationPass::LoopOptimizationPass() : FunctionPass("LoopOptimization") {
}

// 实现循环优化Pass
bool LoopOptimizationPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;

    // 重新计算分析信息（因为SimplifyCFG修改了CFG）
    try {
        // 确保分析结果是最新的
        passInfo->ensureFresh(function);

        auto* domInfo = passInfo->getDomTreeInfo(function);
        if (!domInfo) {
            return false;
        }

        // 重新分析循环信息，因为SCCP可能已经删除了一些基本块
        passInfo->markStale(function);
        passInfo->ensureFresh(function);
        auto* loopInfo = passInfo->getLoopInfo(function);
        if (!loopInfo) {
            return false;
        }

        auto& loops = loopInfo->getLoops();
        if (loops.empty()) {
            return false;
        }


        std::vector<IRpass::Loop> loopObjs;
        for (auto* ptr : loops) {
            if (ptr) {
                loopObjs.push_back(*ptr);
            }
        }

        if (loopObjs.empty()) {
            return false;
        }

       
        // 运行LICM优化
        LICM(function, loopObjs);

        // 运行强度削弱优化
       StrengthReduction(function, loopObjs);

       // runLoopUnroll(function, passInfo); // 循环展开 - 禁用：有bug，会改变循环语义
        passInfo->refresh(function);

        return true;

    } catch (const std::exception& e) {
        return false;
    } catch (...) {
        return false;
    }
}

} // namespace IRpass
