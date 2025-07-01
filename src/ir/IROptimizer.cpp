#include "ir/IROptimizer.h"
#include "ir/passes/DeadCodeElimination.h"
#include "ir/passes/CommonSubexpressionElimination.h"
#include "ir/passes/Mem2Reg.h"
#include "ir/passes/SCCP.h"
#include "ir/passes/SimplifyCFG.h"
#include "ir/passes/LoopOptimization.h"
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
    passManager->addPass(std::make_unique<Mem2RegPass>(infoManager.get())); // 先运行mem2reg
    //passManager->addPass(std::make_unique<SCCP>()); // SCCP稀疏条件常量传播
    //passManager->addPass(std::make_unique<SimplifyCFG>()); // 简化控制流图
    //passManager->addPass(std::make_unique<CSE>()); // 公共子表达式消除
    //passManager->addPass(std::make_unique<DeadCodeElimination>()); // 再运行死代码删除
   //passManager->addPass(std::make_unique<LoopOptimizationPass>(infoManager->getModule()));//循环不变量外提
    
    //passManager->addPass(std::make_unique<LoopOptimizationPass>(module)); // 循环优化
    
}
void IROptimizer::printOptimizationSummary() const {
    // 示例：打印优化统计信息
    DEBUG_DEBUG("Optimization Summary:");
    std::cout << "Total passes run: " << passManager->getPassesRun() << "\n";
    std::cout << "Transformations applied: " << passManager->getTransformations() << "\n";
}
} // namespace IR


