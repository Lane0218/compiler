/**
 * @file ARMOptimizer.cpp
 * @brief ARM优化器实现
 * 
 * 本文件实现了ARM优化器框架，负责管理和运行各种ARM指令级优化Pass。
 * 优化器按照添加的顺序执行各个Pass，并跟踪每个Pass的执行结果。
 */

#include "ARMOptimizer.h"
#include "passes/ARMInstructionCombining.h"
#include "passes/ARMPeepholeOptimization.h"
#include "Debug.h"

namespace Target {
namespace ARM {

ARMOptimizer::ARMOptimizer() {
    // 默认构造函数
}

bool ARMOptimizer::optimize(ARMModule* module, int optLevel) {
    if (!module) {
        Utils::Debug::error("ARM优化器: 无效的模块");
        return false;
    }
    
    // 如果没有预先添加Pass，根据优化级别初始化
    if (passes.empty()) {
        initPasses(optLevel);
    }
    
    if (passes.empty()) {
        Utils::Debug::info("ARM优化器: 没有可用的优化Pass");
        return true; // 没有Pass也视为成功
    }
    
    Utils::Debug::info("ARM优化器: 开始执行" + std::to_string(passes.size()) + "个优化Pass");
    
    bool changed = false;
    
    // 对模块中的每个函数执行所有Pass
    for (auto& func : module->getFunctions()) {
        // 跳过外部函数
        if (func->getExternal()) {
            continue;
        }
        
        Utils::Debug::debug("ARM优化器: 优化函数 " + func->getName());
        
        // 执行每个Pass
        for (auto& pass : passes) {
            Utils::Debug::debug("ARM优化器: 运行Pass " + pass->getName());
            
            // 运行Pass并记录是否修改了函数
            bool passChanged = pass->runOnFunction(func.get());
            changed |= passChanged;
            
            if (passChanged) {
                Utils::Debug::debug("ARM优化器: Pass " + pass->getName() + " 修改了函数 " + func->getName());
            }
        }
    }
    
    if (changed) {
        Utils::Debug::info("ARM优化器: 优化完成，代码已修改");
    } else {
        Utils::Debug::info("ARM优化器: 优化完成，代码未修改");
    }
    
    return true;
}

void ARMOptimizer::addPass(std::unique_ptr<ARMPass> pass) {
    if (pass) {
        Utils::Debug::debug("ARM优化器: 添加Pass " + pass->getName());
        passes.push_back(std::move(pass));
    }
}

void ARMOptimizer::initPasses(int optLevel) {
    Utils::Debug::info("ARM优化器: 初始化优化Pass，优化级别 " + std::to_string(optLevel));
    
    // 清空现有Pass
    passes.clear();
    
    // 根据优化级别添加不同的Pass
    if (optLevel >= 1) {
        // 添加指令合并Pass
        addPass(std::make_unique<ARMInstructionCombining>());
        Utils::Debug::debug("ARM优化器: 添加指令合并Pass");

        // 添加窥孔优化Pass
        addPass(std::make_unique<ARMPeepholeOptimization>());
        Utils::Debug::debug("ARM优化器: 添加窥孔优化Pass");
    }
    
    // 可以根据需要在更高优化级别添加更多Pass
    if (optLevel >= 2) {
        // 更高级的优化
        // TODO: 添加更多优化Pass
    }
}

} // namespace ARM
} // namespace Target 