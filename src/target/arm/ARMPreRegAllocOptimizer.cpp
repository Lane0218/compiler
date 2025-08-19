/**
 * @file ARMPreRegAllocOptimizer.cpp
 * @brief ARM寄存器分配前优化器实现
 */

#include "ARMPreRegAllocOptimizer.h"
#include "passes/ARMPreRegAllocPasses.h"
#include "passes/preOpt/ARMPreRegAllocInstructionCombining.h"
#include "passes/preOpt/ARMInstructionScheduling.h"
#include "Debug.h"
#include <algorithm>

namespace Target {
namespace ARM {

ARMPreRegAllocOptimizer::ARMPreRegAllocOptimizer() 
    : dependencyCheckEnabled(true), verboseLogging(false), totalChanges(0) {
}

bool ARMPreRegAllocOptimizer::optimize(ARMModule* module, int optLevel) {
    if (!module) {
        Utils::Debug::error("ARMPreRegAllocOptimizer: 无效的模块");
        return false;
    }

    if (passes.empty()) {
        initDefaultPasses(optLevel);
    }

    if (dependencyCheckEnabled && !validateDependencies()) {
        Utils::Debug::error("ARMPreRegAllocOptimizer: Pass依赖验证失败");
        return false;
    }

    bool overallSuccess = true;
    totalChanges = 0;

    for (auto& func : module->getFunctions()) {
        if (func->getExternal()) {
            continue; // 跳过外部函数
        }

        for (auto& pass : passes) {
            Utils::Debug::debug("ARMPreRegAllocOptimizer: 检查Pass " + pass->getName() +
                               " (optLevel=" + std::to_string(optLevel) +
                               ", minOptLevel=" + std::to_string(pass->getMinOptLevel()) + ")");
            if (!shouldRunPass(pass.get(), optLevel)) {
                Utils::Debug::debug("ARMPreRegAllocOptimizer: 跳过Pass " + pass->getName());
                continue;
            }
            Utils::Debug::debug("ARMPreRegAllocOptimizer: 执行Pass " + pass->getName() +
                               " 在函数 " + func->getName());

            try {
                bool changed = pass->runOnFunction(func.get());
                if (changed) {
                    totalChanges++;
                }

                logPassExecution(pass->getName(), changed, func->getName());

                // 更新无效化的Pass列表
                updateInvalidatedPasses(pass->getInvalidatedPasses());

            } catch (const std::exception& e) {
                Utils::Debug::error("ARMPreRegAllocOptimizer: Pass " + pass->getName() + 
                                  " 在函数 " + func->getName() + " 中失败: " + e.what());
                overallSuccess = false;
            }
        }
    }

    return overallSuccess;
}

void ARMPreRegAllocOptimizer::addPass(std::unique_ptr<PreRegAllocPass> pass) {
    if (pass) {
        Utils::Debug::debug("ARMPreRegAllocOptimizer: 添加Pass - " + pass->getName());
        passes.push_back(std::move(pass));
    } else {
        Utils::Debug::debug("ARMPreRegAllocOptimizer: 尝试添加nullptr Pass，跳过");
    }
}

void ARMPreRegAllocOptimizer::initDefaultPasses(int optLevel) {
    clearPasses();

    if (optLevel >= 1) {
        // 基础优化Pass
        // addPass(PreRegAllocPassFactory::createInstructionScheduling());
        // addPass(PreRegAllocPassFactory::createInstructionCombining());
        // addPass(PreRegAllocPassFactory::createPeepholeOptimization());
    }

    if (optLevel >= 2) {
        // 高级优化Pass
        // addPass(PreRegAllocPassFactory::createPreRegAllocMachineCodePeephole());
        // addPass(PreRegAllocPassFactory::createConditionalExecutionOptimization());
        // addPass(PreRegAllocPassFactory::createVirtualRegisterCoalescing());
    }

    if (dependencyCheckEnabled) {
        sortPassesByDependency();
    }
}

void ARMPreRegAllocOptimizer::clearPasses() {
    passes.clear();
    executedPasses.clear();
    invalidatedPasses.clear();
    totalChanges = 0;
}

bool ARMPreRegAllocOptimizer::validateDependencies() {
    // 简单的依赖验证实现
    std::vector<std::string> availablePasses;
    for (const auto& pass : passes) {
        availablePasses.push_back(pass->getName());
    }

    for (const auto& pass : passes) {
        auto requiredPasses = pass->getRequiredPasses();
        for (const auto& required : requiredPasses) {
            bool found = false;
            for (const auto& available : availablePasses) {
                if (available == required) {
                    found = true;
                    break;
                }
            }
            if (!found) {
                Utils::Debug::error("ARMPreRegAllocOptimizer: Pass " + pass->getName() + 
                                  " 需要 " + required + " 但未找到");
                return false;
            }
        }
    }
    return true;
}

void ARMPreRegAllocOptimizer::sortPassesByDependency() {
    // 简单的按优先级排序
    std::sort(passes.begin(), passes.end(), 
              [](const std::unique_ptr<PreRegAllocPass>& a, 
                 const std::unique_ptr<PreRegAllocPass>& b) {
                  return a->getPriority() < b->getPriority();
              });
}

bool ARMPreRegAllocOptimizer::shouldRunPass(const PreRegAllocPass* pass, int optLevel) const {
    if (!pass) return false;
    
    // 检查优化级别
    if (!pass->shouldRun(optLevel)) {
        return false;
    }

    // 检查Pass是否被无效化
    if (invalidatedPasses.find(pass->getName()) != invalidatedPasses.end()) {
        return false;
    }

    return true;
}

void ARMPreRegAllocOptimizer::logPassExecution(const std::string& passName, bool changed, 
                                              const std::string& funcName) {
    if (verboseLogging) {
        std::string result = changed ? "修改" : "未修改";
        Utils::Debug::debug("Pass " + passName + " 在函数 " + funcName + " 中" + result);
    }
    
    if (changed) {
        executedPasses.push_back(passName);
    }
}

void ARMPreRegAllocOptimizer::updateInvalidatedPasses(const std::vector<std::string>& invalidated) {
    for (const auto& passName : invalidated) {
        invalidatedPasses.insert(passName);
    }
}

// PreRegAllocPassFactory 实现
std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createInstructionCombining() {
    return std::make_unique<ARMPreRegAllocInstructionCombining>();
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createPeepholeOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createPreRegAllocMachineCodePeephole() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createConditionalExecutionOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createVirtualRegisterCoalescing() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createInstructionScheduling() {
    Utils::Debug::debug("PreRegAllocPassFactory: 创建ARMInstructionScheduling Pass");
    return std::make_unique<ARMInstructionScheduling>();
}

std::unique_ptr<PreRegAllocPass> PreRegAllocPassFactory::createPass(const std::string& passName) {
    if (passName == "ARMPreRegAllocInstructionCombining") {
        return createInstructionCombining();
    } else if (passName == "ARMPreRegAllocPeepholeOptimization") {
        return createPeepholeOptimization();
    } else if (passName == "ARMPreRegAllocMachineCodePeephole") {
        return createPreRegAllocMachineCodePeephole();
    } else if (passName == "ARMConditionalExecutionOptimization") {
        return createConditionalExecutionOptimization();
    } else if (passName == "ARMVirtualRegisterCoalescing") {
        return createVirtualRegisterCoalescing();
    } else if (passName == "ARMInstructionScheduling") {
        return createInstructionScheduling();
    }
    return nullptr;
}

std::vector<std::string> PreRegAllocPassFactory::getAvailablePassNames() {
    return {
        "ARMPreRegAllocInstructionCombining",
        "ARMPreRegAllocPeepholeOptimization", 
        "ARMPreRegAllocMachineCodePeephole",
        "ARMConditionalExecutionOptimization",
        "ARMVirtualRegisterCoalescing",
        "ARMInstructionScheduling"
    };
}

} // namespace ARM
} // namespace Target
