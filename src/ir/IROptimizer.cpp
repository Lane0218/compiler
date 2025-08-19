#include "IROptimizer.h"
#include "passes/DeadCodeElimination.h"
#include "passes/CommonSubexpressionElimination.h"
#include "passes/Mem2Reg.h"
#include "passes/SCCP.h"
#include "passes/ConstantPropagation.h"
#include "passes/SimplifyCFG.h"
#include "passes/LoopOptimization.h"
#include "passes/ArrayStoreToLoad.h"
#include "passes/GlobalLoadStoreOptimization.h"
#include "passes/TailRecursionElimination.h"
#include "passes/FunctionInlining.h"
#include "passes/SimplifyInstructions.h"
// #include "passes/AutoParallelization.h"  // 文件不存在，暂时注释
#include "passes/Parallelization/LoopParallel.h"
#include "passes/Parallelization/LoopBodyExtract.h"
#include "Debug.h"
#include <iostream>

namespace IRpass
{

IROptimizer::IROptimizer()
    : statisticsEnabled(false)
{
}

bool IROptimizer::optimize(sysy::Module *module) {
    std::cerr << "\n========== [IROptimizer] 开始IR优化 ==========\n";
    std::cerr << "[IROptimizer] 开始处理模块..." << std::endl;

    // 1. 初始化Pass管理器
    if (!passManager) {
        passManager = std::make_unique<IRPassManager>(module);
    }
    // 注意：不需要单独创建infoManager，IRPassManager已经创建了
    // 2. 设置默认Pass

    setupDefaultPasses();

    // 3. 执行优化流程
    std::cerr << "[IROptimizer] 开始执行优化流程..." << std::endl;
    bool changed = passManager->runOnModule(module);
    std::cerr << "[IROptimizer] 优化流程完成，是否有变化: " << (changed ? "是" : "否") << std::endl;

    

    return changed;
}

void IROptimizer::setupDefaultPasses() {
    setupDefaultPasses(true); // 默认启用所有优化
}

void IROptimizer::setupDefaultPasses(bool enableenableAllOpt) {
    enableenableAllOpt=true;
    if(enableenableAllOpt){
    /*passManager->addPass(std::make_unique<Mem2RegPass>()); // 先运行mem2reg
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除

    passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图 - 必须在循环优化前运行以清理CFG
    //passManager->addPass(std::make_unique<FunctionInliningPass>()); // 函数内联优化 - 在常量传播之前运行
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除

    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图 - 必须在循环优化前运行以清理CFG
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除

    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图 - 必须在循环优化前运行以清理CFG
    passManager->addPass(std::make_unique<LoopOptimizationPass>());//循环优化（包含循环交换）
    passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除
    
    passManager->addPass(std::make_unique<ChainedArithmeticOptimization>());
    passManager->addPass(std::make_unique<ArrayStoreToLoadPass>()); // 数组Store-to-Load传播
    passManager->addPass(std::make_unique<TailRecursionEliminationPass>()); // 尾递归优化 - 重新启用
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除*/
    passManager->addPass(std::make_unique<Mem2RegPass>()); // 先运行mem2reg
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除
    passManager->addPass(std::make_unique<ArrayStoreToLoadPass>()); // 数组Store-to-Load传播
    passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图 - 必须在循环优化前运行以清理CFG
    passManager->addPass(std::make_unique<FunctionInliningPass>()); // 函数内联优化 - 在常量传播之前运行
    passManager->addPass(std::make_unique<ChainedArithmeticOptimization>());
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播

    passManager->addPass(std::make_unique<LoopOptimizationPass>());//循环优化
    passManager->addPass(std::make_unique<ChainedArithmeticOptimization>()); // 重新启用，已修复浮点数问题
    passManager->addPass(std::make_unique<ArrayStoreToLoadPass>()); // 数组Store-to-Load传播
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除 
    
    passManager->addPass(std::make_unique<TailRecursionEliminationPass>()); // 尾递归优化 - 重新启用
    passManager->addPass(std::make_unique<ConstantPropagation>()); // 常量传播
    passManager->addPass(std::make_unique<DeadCodeElimination>()); // 死代码删除
    // passManager->addPass(std::make_unique<LoopParallelPass>()); // 禁用：LoopBodyExtract在处理循环边界变量时有bug
    }
    
    else{
        passManager->addPass(std::make_unique<Mem2RegPass>()); // 先运行mem2reg
        passManager->addPass(std::make_unique<FunctionInliningPass>()); // 函数内联优化 - 在常量传播之前运行
        

        // 暂时禁用循环并行化，修复基础循环展开问题
        // std::cerr << "[IROptimizer] 正在添加LoopParallelPass..." << std::endl;
        // passManager->addPass(std::make_unique<LoopParallelPass>());           // 集成式并行化Pass
        // std::cerr << "[IROptimizer] LoopParallelPass已添加" << std::endl;
    }


}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    //std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    //std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


