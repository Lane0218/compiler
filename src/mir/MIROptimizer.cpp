// MIR层优化器
#include "mir/MIROptimizer.h"
#include "utils/Debug.h"
#include "mir/passes/MachinePeephole.h"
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
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
                           "Skipping external function: " + func->getName());
            continue;
        }
        
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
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
            
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_PASS, 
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
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, "MIROptimizer created");
}

bool MIROptimizer::optimize(MachineModule* module) {
    if (!module) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_PASS, "Null module passed to MIROptimizer::optimize");
        return false;
    }
    
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_PASS, "Starting MIR optimization");
    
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
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
                           "Skipping disabled pass: " + pass->getName());
            continue;
        }
        
        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_PASS, 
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
    
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_PASS, 
                  "MIR optimization completed with " + 
                  std::to_string(transformations) + " transformations");
    
    return changed;
}

void MIROptimizer::addPass(std::unique_ptr<MIRPass> pass) {
    if (!pass) return;
    
    pass->setOptimizer(this);
    passes.push_back(std::move(pass));
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
                   "Added pass: " + passes.back()->getName());
}

void MIROptimizer::enablePass(const std::string& passName) {
    passEnabled[passName] = true;
    
    for (auto& pass : passes) {
        if (pass->getName() == passName) {
            pass->setEnabled(true);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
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
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
                           "Disabled pass: " + passName);
            break;
        }
    }
}

void MIROptimizer::clearPasses() {
    passes.clear();
    passEnabled.clear();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, "Cleared all passes");
}

// 设置所有可用的Pass
void MIROptimizer::setupPasses() {
    // 清空现有的Pass
    clearPasses();
    
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_PASS, 
                  "Setting up optimization passes");
    
    // 添加调试信息，打印MIR指令类型
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_PASS,
                  "MIR optimization will be applied on machine instructions");
    
    // 添加所有可用的优化Pass
    // 用户可以通过注释下面的代码来控制需要的优化
    
    // 1. 基本块级优化
    // addPass(std::make_unique<DeadMachineInstructionElimination>()); // 死代码删除
    addPass(std::make_unique<MachinePeephole>()); // 窥孔优化
    
    // 2. 函数级优化
    // addPass(std::make_unique<MachineConstantFolding>()); // 常量折叠
    // addPass(std::make_unique<MachineBlockMerging>()); // 基本块合并
    
    // 3. 寄存器分配相关优化
    // addPass(std::make_unique<RegisterCoalescing>()); // 寄存器合并
    
    // 4. 控制流优化
    // addPass(std::make_unique<MachineLoopOptimization>()); // 循环优化
    
    // 5. 其他高级优化
    // addPass(std::make_unique<MachineInstructionCombine>()); // 指令合并
    
    // 注意：上面的Pass类需要实现后才能取消注释使用
}

// 活跃变量分析信息访问
const std::unordered_set<int>& MIROptimizer::getLiveVars(MachineFunction* func) {
    // 如果信息无效或不存在，重新计算
    if (liveVars.find(func) == liveVars.end() || !liveVarsValid[func]) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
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
                    if (op.isVirtualRegister()) {
                        result.insert(op.getVirtualReg());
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
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, 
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
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_PASS, "Statistics reset");
}

} // namespace MIR