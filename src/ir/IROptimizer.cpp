#include "ir/IROptimizer.h"
#include "ir/passes/ConstantFolding.h"
#include "ir/passes/DeadCodeElimination.h"
#include "ir/passes/Mem2RegNew.h"
#include "utils/Debug.h"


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
        passManager = std::make_unique<IRPassManager>();
        setupDefaultPasses(); // 加载默认优化Pass
    }

    // 2. 执行优化流程
    bool changed = passManager->runOnModule(module);


    printOptimizationSummary();


    return changed;
    
}

void IROptimizer::setupDefaultPasses() {
    //passManager->addPass(std::make_unique<Mem2RegNewPass>()); // 先运行mem2reg
    //passManager->addPass(std::make_unique<DeadCodeElimination>()); // 再运行死代码删除
    // passManager->addPass(std::make_unique<ConstantPropagation>()); //常量传播和优化
}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    DEBUG_DEBUG("Optimization Summary:");
    std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


