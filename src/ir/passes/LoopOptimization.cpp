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

        // 运行循环交换优化（在其他优化之前）- 临时启用以分析归纳变量初值问题
        /*bool interchangeChanged = runLoopInterchange(function, loops, passInfo);
        if (interchangeChanged) {
            // 如果进行了循环交换，重新获取循环信息
            passInfo->markStale(function);
            passInfo->ensureFresh(function);
            loopInfo = passInfo->getLoopInfo(function);
            if (loopInfo) {
                loops = loopInfo->getLoops();
                loopObjs.clear();
                for (auto* ptr : loops) {
                    if (ptr) {
                        loopObjs.push_back(*ptr);
                    }
                }
            }
        }
        */
        // 运行LICM优化
        LICM(function, loopObjs);

        // 运行强度削弱优化
        StrengthReduction(function, loopObjs);

        // runLoopUnroll(function, passInfo);
        passInfo->refresh(function);

        return true;

    } catch (const std::exception& e) {
        return false;
    } catch (...) {
        return false;
    }
}

} // namespace IRpass
