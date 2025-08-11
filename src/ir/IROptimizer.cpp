#include "IROptimizer.h"
#include "passes/DeadCodeElimination.h"
#include "passes/CommonSubexpressionElimination.h"
#include "passes/Mem2Reg.h"
#include "passes/SCCP.h"
#include "passes/ConstantPropagation.h"
#include "passes/SimplifyCFG.h"
#include "passes/LoopOptimization.h"
#include "passes/ArrayStoreToLoad.h"
#include "passes/TailRecursionElimination.h"
#include "passes/FunctionInlining.h"
// #include "passes/AutoParallelization.h"  // 文件不存在，暂时注释
// 暂时禁用并行化Pass的头文件包含，等待修复编译错误
// #include "passes/Parallelization/LoopSimplify.h"
// #include "passes/Parallelization/ParallelizabilityAnalysis.h"
// #include "passes/Parallelization/LoopBodyExtract.h"
// #include "passes/Parallelization/LoopParallel.h"
#include "Debug.h"
#include <iostream>

namespace IRpass
{

IROptimizer::IROptimizer()
    : statisticsEnabled(false)
{
}

bool IROptimizer::optimize(sysy::Module *module) {
    
    // 1. 初始化Pass管理器
    if (!passManager) {
        passManager = std::make_unique<IRPassManager>(module);
    }
    // 注意：不需要单独创建infoManager，IRPassManager已经创建了
    // 2. 设置默认Pass
    setupDefaultPasses();

    // 3. 执行优化流程
    bool changed = passManager->runOnModule(module);

    printOptimizationSummary();

    return changed;
}

void IROptimizer::setupDefaultPasses() {
    passManager->addPass(std::make_unique<Mem2RegPass>()); // 先运行mem2reg
    passManager->addPass(std::make_unique<ArrayStoreToLoadPass>()); // 数组Store-to-Load传播
    passManager->addPass(std::make_unique<TailRecursionEliminationPass>()); // 尾递归优化 - 重新启用
    passManager->addPass(std::make_unique<FunctionInliningPass>()); // 函数内联优化 - 在常量传播之前运行
    passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图 - 必须在循环优化前运行以清理CFG
    passManager->addPass(std::make_unique<LoopOptimizationPass>());//循环优化

    // 添加完整的并行化Pass管线（暂时禁用，等待修复编译错误）
    std::cout << "[IROptimizer] Parallelization passes available but disabled for compilation" << std::endl;
    // passManager->addPass(std::make_unique<LoopSimplifyPass>());           // 循环规范化
    // passManager->addPass(std::make_unique<ParallelizabilityAnalysisPass>()); // 并行化分析
    // passManager->addPass(std::make_unique<LoopBodyExtractPass>());        // 循环体提取
    // passManager->addPass(std::make_unique<ParallelBodyExtractPass>());    // 并行体提取
    // passManager->addPass(std::make_unique<LoopParallelPass>());           // 并行调度生成

    // 保留原有的简单并行化作为备选
    //passManager->addPass(std::make_unique<SimpleAutoParallelizationPass>());

    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除



}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


