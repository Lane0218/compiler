#include "ir/IROptimizer.h"
#include "ir/passes/ConstantFolding.h"
#include "ir/passes/DeadCodeElimination.h"
#include "ir/passes/Mem2Reg.h"
#include "ir/passes/SCCP.h"
#include "ir/passes/LoopOptimization.h"
#include "utils/Debug.h"


namespace IRpass
{

IROptimizer::IROptimizer()
    : passManager(std::make_unique<IRPassManager>())
    , statisticsEnabled(false)
{
    DEBUG_DEBUG("IROptimizer created");
}

bool IROptimizer::optimize(sysy::Module *module) {
    DEBUG_DEBUG("Starting IR optimization");
    
    // 1. 初始化Pass管理器
    if (!passManager) {
        passManager = std::make_unique<IRPassManager>();
    }
    
    // 2. 设置默认Pass
    setupDefaultPasses();

    // 3. 执行优化流程
    bool changed = passManager->runOnModule(module);

    printOptimizationSummary();

    return changed;
}

void IROptimizer::setupDefaultPasses() {
    passManager->addPass(std::make_unique<IR::Mem2RegPass>()); // 先运行mem2reg
    passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    passManager->addPass(std::make_unique<IRpass::LoopOptimizationPass>()); // 循环优化
    //passManager->addPass(std::make_unique<ConstantFolding>()); // 常量折叠和代数优化
    //passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    //passManager->addPass(std::make_unique<DeadCodeElimination>()); // 再运行死代码删除
    
}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    DEBUG_DEBUG("Optimization Summary:");
    std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


