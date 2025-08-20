// MIR层优化器
#include "MIROptimizer.h"
#include "Debug.h"
#include "passes/MachinePeephole.h"
#include "passes/ExpressionDecomposition.h"
#include "passes/GlobalArrayAccessOptimization.h"
#include "passes/DeadMachineInstructionElimination.h"
#include "passes/MachineBlockMerging.h"
#include "passes/MachineConstantFolding.h"
#include "passes/RegisterCoalescing.h"
#include <iostream>
#include <algorithm>

namespace MIR {

// MachineFunctionPass实现
bool MachineFunctionPass::run(MachineModule* module) {
    if (!module) return false;
    
    bool changed = false;
    
    // 对模块中的每个函数运行优化
    for (size_t i = 0; i < module->getFunctionCount(); ++i) {
        auto* func = module->getFunctions()[i].get();
        
        // 跳过外部函数
        if (func->getExternal()) {
            continue;
        }
        
        
        if (runOnFunction(func)) {
            changed = true;
        }
    }
    
    return changed;
}

// MachineBlockPass实现
bool MachineBlockPass::run(MachineModule* module) {
    if (!module) return false;
    
    bool changed = false;
    
    // 对模块中的每个函数的每个基本块运行优化
    for (size_t i = 0; i < module->getFunctionCount(); ++i) {
        auto* func = module->getFunctions()[i].get();
        
        // 跳过外部函数
        if (func->getExternal()) continue;
        
        for (size_t j = 0; j < func->getBasicBlockCount(); ++j) {
            auto* bb = func->getBasicBlocks()[j].get();
            
            
            if (runOnBasicBlock(bb)) {
                changed = true;
            }
        }
    }
    
    return changed;
}

// MIROptimizer实现
MIROptimizer::MIROptimizer()
    : totalPasses(0),
      transformations(0),
      statisticsEnabled(false),
      optimizationLevel(0)
{
}

bool MIROptimizer::optimize(MachineModule* module) {
    if (!module) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_OPT, "Null module passed to MIROptimizer::optimize");
        return false;
    }
    
    
    // 设置Pass
    setupPasses();
    
    // 重置所有分析结果的缓存
    liveVars.clear();
    liveVarsValid.clear();
    
    // 重置统计数据
    resetStatistics();
    
    bool changed = false;
    
    // 运行所有启用的Pass
    for (auto& pass : passes) {
        if (!pass->isEnabled()) {
            continue;
        }
        
        
        pass->setOptimizer(this);
        if (pass->run(module)) {
            changed = true;
            transformations++;
        }
        totalPasses++;
    }
    
    // 打印统计信息
    if (statisticsEnabled) {
        printStatistics();
    }
    
    
    return changed;
}

void MIROptimizer::addPass(std::unique_ptr<MIRPass> pass) {
    if (!pass) return;
    
    pass->setOptimizer(this);
    passes.push_back(std::move(pass));
    
}

void MIROptimizer::enablePass(const std::string& passName) {
    passEnabled[passName] = true;
    
    for (auto& pass : passes) {
        if (pass->getName() == passName) {
            pass->setEnabled(true);
            break;
        }
    }
}

void MIROptimizer::disablePass(const std::string& passName) {
    passEnabled[passName] = false;
    
    for (auto& pass : passes) {
        if (pass->getName() == passName) {
            pass->setEnabled(false);
            break;
        }
    }
}

void MIROptimizer::clearPasses() {
    passes.clear();
    passEnabled.clear();
}

// 设置所有可用的Pass
void MIROptimizer::setupPasses() {
    // 清空现有的Pass
    clearPasses();


    // 添加调试信息，打印MIR指令类型
    //目前1+2+4+7得分最高。3和6实现有点问题。5是常量折叠，加上分数反而变低，暂时禁用。
    // 启用优化Pass

    // 1. 全局数组访存优化 - 消除冗余的全局数组地址计算
    addPass(std::make_unique<GlobalArrayAccessOptimizationPass>());

    // 2. 表达式分解优化 - 用于减少寄存器压力
    addPass(std::make_unique<ExpressionDecompositionPass>());

    // 3. 死代码消除 - 删除未使用的指令 (暂时禁用调试)
    //addPass(std::make_unique<DeadMachineInstructionElimination>());

    // 4. 基本块合并 - 减少跳转指令
    addPass(std::make_unique<MachineBlockMerging>());

    // 5. 机器级常量折叠 - 补充IR级别遗漏的常量计算
    //addPass(std::make_unique<MachineConstantFolding>());

    // 6. 寄存器合并 - 消除不必要的MOVE指令 (暂时禁用调试)
    // addPass(std::make_unique<RegisterCoalescing>());

    // 7. 窥孔优化 - 局部指令序列优化
    addPass(std::make_unique<MachinePeephole>());
}

// 活跃变量分析信息访问
const std::unordered_set<int>& MIROptimizer::getLiveVars(MachineFunction* func) {
    // 如果信息无效或不存在，重新计算
    if (liveVars.find(func) == liveVars.end() || !liveVarsValid[func]) {
        
        // 这里应该实现活跃变量分析算法
        // 简单示例实现，实际需要更复杂的分析
        std::unordered_set<int> result;
        
        // 简化的活跃变量分析，收集所有使用的虚拟寄存器
        for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
            auto* bb = func->getBasicBlocks()[i].get();
            
            for (size_t j = 0; j < bb->getInstructionCount(); ++j) {
                auto* instr = bb->getInstructions()[j].get();
                
                for (size_t k = 0; k < instr->getNumOperands(); ++k) {
                    auto& op = instr->getOperand(k);
                    if (op.isAllocatedRegister()) {
                        result.insert(op.getRegister());
                    }
                }
            }
        }
        
        liveVars[func] = std::move(result);
        liveVarsValid[func] = true;
    }
    
    return liveVars[func];
}

void MIROptimizer::invalidateLiveVars(MachineFunction* func) {
    if (liveVarsValid.find(func) != liveVarsValid.end()) {
        liveVarsValid[func] = false;
    }
}

void MIROptimizer::printStatistics() const {
    std::cout << "MIR Optimization Statistics:" << std::endl;
    std::cout << "  Total passes run: " << totalPasses << std::endl;
    std::cout << "  Total transformations: " << transformations << std::endl;
    
    // 打印各个Pass的统计信息
    for (const auto& pass : passes) {
        std::cout << "  Pass: " << pass->getName() << std::endl;
        pass->printStatistics();
    }
}

void MIROptimizer::resetStatistics() {
    totalPasses = 0;
    transformations = 0;
    
    // 重置各个Pass的统计信息
    for (auto& pass : passes) {
        pass->resetStatistics();
    }
    
}

} // namespace MIR