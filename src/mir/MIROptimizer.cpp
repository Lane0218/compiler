// MIR层优化器
#include "MIROptimizer.h"
#include "Debug.h"
#include "passes/MachinePeephole.h"
#include "passes/ExpressionDecomposition.h"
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
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                           "Skipping external function: " + func->getName());
            continue;
        }
        
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                       "Running pass " + getName() + " on function: " + func->getName());
        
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
            
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_OPT, 
                            "Running pass " + getName() + 
                            " on basic block in function: " + func->getName());
            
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
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, "MIROptimizer created");
}

bool MIROptimizer::optimize(MachineModule* module) {
    if (!module) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_OPT, "Null module passed to MIROptimizer::optimize");
        return false;
    }
    
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT, "Starting MIR optimization");
    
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
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                           "Skipping disabled pass: " + pass->getName());
            continue;
        }
        
        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT, 
                      "Running pass: " + pass->getName());
        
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
    
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT, 
                  "MIR optimization completed with " + 
                  std::to_string(transformations) + " transformations");
    
    return changed;
}

void MIROptimizer::addPass(std::unique_ptr<MIRPass> pass) {
    if (!pass) return;
    
    pass->setOptimizer(this);
    passes.push_back(std::move(pass));
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                   "Added pass: " + passes.back()->getName());
}

void MIROptimizer::enablePass(const std::string& passName) {
    passEnabled[passName] = true;
    
    for (auto& pass : passes) {
        if (pass->getName() == passName) {
            pass->setEnabled(true);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                           "Enabled pass: " + passName);
            break;
        }
    }
}

void MIROptimizer::disablePass(const std::string& passName) {
    passEnabled[passName] = false;
    
    for (auto& pass : passes) {
        if (pass->getName() == passName) {
            pass->setEnabled(false);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                           "Disabled pass: " + passName);
            break;
        }
    }
}

void MIROptimizer::clearPasses() {
    passes.clear();
    passEnabled.clear();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, "Cleared all passes");
}

// 设置所有可用的Pass
void MIROptimizer::setupPasses() {
    // 清空现有的Pass
    clearPasses();

    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT,
                  "Setting up optimization passes");

    // 添加调试信息，打印MIR指令类型
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT,
                  "MIR optimization will be applied on machine instructions");

    // 只启用表达式分解优化Pass，其他Pass禁用以避免段错误
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT, "只启用ExpressionDecomposition Pass");

    // 1. 表达式分解优化 - 重新启用，用于减少寄存器压力
    addPass(std::make_unique<ExpressionDecompositionPass>());

    // 暂时禁用所有其他Pass（MachinePeephole等会导致段错误）
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_OPT, "其他Pass已禁用以避免段错误");
}

// 活跃变量分析信息访问
const std::unordered_set<int>& MIROptimizer::getLiveVars(MachineFunction* func) {
    // 如果信息无效或不存在，重新计算
    if (liveVars.find(func) == liveVars.end() || !liveVarsValid[func]) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                       "Computing live variables for function: " + func->getName());
        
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
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, 
                       "Invalidated live variables for function: " + func->getName());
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
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT, "Statistics reset");
}

} // namespace MIR