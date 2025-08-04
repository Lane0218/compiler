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
#include "Debug.h"


namespace IRpass
{

IROptimizer::IROptimizer()
    : statisticsEnabled(false)
{
    DEBUG_DEBUG("IROptimizer created");
}

bool IROptimizer::optimize(sysy::Module *module) {
    DEBUG_DEBUG("Starting IR optimization");
    
    // 1. 初始化Pass管理器
    if (!passManager) {
        passManager = std::make_unique<IRPassManager>(module);
    }
    if (!infoManager) {
        infoManager = std::make_unique<IRPassInfoManager>(module);
    }
    // 2. 设置默认Pass
    setupDefaultPasses();

    // 3. 执行优化流程
    bool changed = passManager->runOnModule(module);

    printOptimizationSummary();

    return changed;
}

void IROptimizer::setupDefaultPasses() {
    DEBUG_DEBUG("IROptimizer::setupDefaultPasses() 开始添加passes");
    passManager->addPass(std::make_unique<Mem2RegPass>()); // 先运行mem2reg
    passManager->addPass(std::make_unique<ArrayStoreToLoadPass>()); // 数组Store-to-Load传播
    //passManager->addPass(std::make_unique<FunctionInliningPass>()); // 函数内联优化 - 测试最简化版本

    DEBUG_DEBUG("IROptimizer::setupDefaultPasses() 重新启用TailRecursionEliminationPass");
    passManager->addPass(std::make_unique<TailRecursionEliminationPass>()); // 尾递归优化 - 重新启用

    // 临时注释掉后续优化，只测试尾递归优化效果
    // passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    // passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    // passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图
    // passManager->addPass(std::make_unique<LoopOptimizationPass>());//循环优化
    // passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除
    DEBUG_DEBUG("IROptimizer::setupDefaultPasses() 完成添加passes");


}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    DEBUG_DEBUG("Optimization Summary:");
    std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


