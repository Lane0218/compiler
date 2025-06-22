#include "ir/passes/LoopOptimization.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/passes/LICM.h"
#include "utils/Debug.h"
#include <iostream>

namespace IRpass
{

bool LoopOptimizationPass::runOnFunction(sysy::Function* function) {
    if (!function || function->isExternal()) {
        return false;
    }
    
    DEBUG_DEBUG("Starting loop optimization");
    
    bool changed = false;
    
    // 1. 构建支配树
    IRpass::DominatorTree domTree(function);
    domTree.build();
    
    // 2. 进行循环分析
    IRpass::LoopAnalysis loopAnalysis(function, &domTree);
    loopAnalysis.build();
    
    // 3. 获取循环信息
    const auto& loops = loopAnalysis.getLoops();
    
    if (loops.empty()) {
        DEBUG_DEBUG("No loops found");
        return false;
    }
    
    DEBUG_DEBUG("Found loops");
    
    // 4. 执行循环优化
    // 4.1 循环不变量外提 (LICM) - 暂时注释，等LICM实现完成
    IRpass::LICM(function, loops);
    changed = true;
    
    // 4.2 其他循环优化可以在这里添加
    // - 循环展开 (Loop Unrolling)
    // - 循环向量化 (Loop Vectorization)
    // - 循环融合 (Loop Fusion)
    // - 循环分布 (Loop Distribution)
    
    DEBUG_DEBUG("Loop optimization completed");
    
    return changed;
}

const char* LoopOptimizationPass::getPassName() const {
    return "LoopOptimization";
}

} // namespace IRpass
