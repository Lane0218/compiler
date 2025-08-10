/**
 * @file ARMPostRegAllocOptimizer.cpp
 * @brief ARM寄存器分配后优化器实现
 */

#include "ARMPostRegAllocOptimizer.h"
#include "passes/ARMPostRegAllocPasses.h"
#include "Debug.h"
#include <algorithm>

namespace Target {
namespace ARM {

ARMPostRegAllocOptimizer::ARMPostRegAllocOptimizer() 
    : dependencyCheckEnabled(true), verboseLogging(false), 
      stackOptimizationEnabled(true), branchOptimizationEnabled(true), totalChanges(0) {
}

bool ARMPostRegAllocOptimizer::optimize(ARMModule* module, int optLevel) {
    if (!module) {
        Utils::Debug::error("ARMPostRegAllocOptimizer: 无效的模块");
        return false;
    }

    if (passes.empty()) {
        initDefaultPasses(optLevel);
    }

    if (dependencyCheckEnabled && !validateDependencies()) {
        Utils::Debug::error("ARMPostRegAllocOptimizer: Pass依赖验证失败");
        return false;
    }

    bool overallSuccess = true;
    totalChanges = 0;

    for (auto& func : module->getFunctions()) {
        if (func->getExternal()) {
            continue; // 跳过外部函数
        }

        // 验证栈布局是否已确定
        if (!isStackLayoutFinalized(func.get())) {
            Utils::Debug::warn("ARMPostRegAllocOptimizer: 函数 " + func->getName() + 
                             " 的栈布局未确定，跳过优化");
            continue;
        }

        for (auto& pass : passes) {
            if (!shouldRunPass(pass.get(), optLevel)) {
                continue;
            }

            try {
                bool changed = pass->runOnFunction(func.get());
                if (changed) {
                    totalChanges++;
                }

                logPassExecution(pass->getName(), changed, func->getName());

                // 更新无效化的Pass列表
                updateInvalidatedPasses(pass->getInvalidatedPasses());

            } catch (const std::exception& e) {
                Utils::Debug::error("ARMPostRegAllocOptimizer: Pass " + pass->getName() + 
                                  " 在函数 " + func->getName() + " 中失败: " + e.what());
                overallSuccess = false;
            }
        }
    }

    return overallSuccess;
}

void ARMPostRegAllocOptimizer::addPass(std::unique_ptr<PostRegAllocPass> pass) {
    if (pass) {
        passes.push_back(std::move(pass));
    }
}

void ARMPostRegAllocOptimizer::initDefaultPasses(int optLevel) {
    clearPasses();

    if (optLevel >= 1) {
        // 基础优化Pass
        // 指令合并应该在其他优化之前进行
        addPass(PostRegAllocPassFactory::createInstructionCombining());
        addPass(PostRegAllocPassFactory::createPostRegAllocMachineCodePeephole());
        if (stackOptimizationEnabled) {
            addPass(PostRegAllocPassFactory::createStackOptimization());
        }
        addPass(PostRegAllocPassFactory::createRedundantInstructionElimination());
    }

    if (optLevel >= 2) {
        // 高级优化Pass
        if (branchOptimizationEnabled) {
            addPass(PostRegAllocPassFactory::createBranchOptimization());
        }
        addPass(PostRegAllocPassFactory::createRegisterCoalescing());
        addPass(PostRegAllocPassFactory::createTailCallOptimization());
        addPass(PostRegAllocPassFactory::createAddressComputationOptimization());
        addPass(PostRegAllocPassFactory::createPrologueEpilogueOptimization());
    }

    if (dependencyCheckEnabled) {
        sortPassesByDependency();
    }
}

void ARMPostRegAllocOptimizer::clearPasses() {
    passes.clear();
    executedPasses.clear();
    invalidatedPasses.clear();
    totalChanges = 0;
}

bool ARMPostRegAllocOptimizer::validateDependencies() {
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
                Utils::Debug::error("ARMPostRegAllocOptimizer: Pass " + pass->getName() + 
                                  " 需要 " + required + " 但未找到");
                return false;
            }
        }
    }
    return true;
}

void ARMPostRegAllocOptimizer::sortPassesByDependency() {
    // 简单的按优先级排序
    std::sort(passes.begin(), passes.end(), 
              [](const std::unique_ptr<PostRegAllocPass>& a, 
                 const std::unique_ptr<PostRegAllocPass>& b) {
                  return a->getPriority() < b->getPriority();
              });
}

bool ARMPostRegAllocOptimizer::shouldRunPass(const PostRegAllocPass* pass, int optLevel) const {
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

void ARMPostRegAllocOptimizer::logPassExecution(const std::string& passName, bool changed, 
                                               const std::string& funcName) {
    if (verboseLogging) {
        std::string result = changed ? "修改" : "未修改";
        Utils::Debug::debug("Pass " + passName + " 在函数 " + funcName + " 中" + result);
    }
    
    if (changed) {
        executedPasses.push_back(passName);
    }
}

void ARMPostRegAllocOptimizer::updateInvalidatedPasses(const std::vector<std::string>& invalidated) {
    for (const auto& passName : invalidated) {
        invalidatedPasses.insert(passName);
    }
}

bool ARMPostRegAllocOptimizer::isStackLayoutFinalized(const ARMFunction* func) const {
    // 简单检查：如果函数有栈帧大小信息，认为栈布局已确定
    return func != nullptr; // 暂时总是返回true
}

// PostRegAllocPassFactory 实现
std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createInstructionCombining() {
    return std::make_unique<ARMPostRegAllocInstructionCombining>();
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createPostRegAllocMachineCodePeephole() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createStackOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createBranchOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createRegisterCoalescing() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createTailCallOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createRedundantInstructionElimination() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createAddressComputationOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createPrologueEpilogueOptimization() {
    // 暂时返回nullptr，等待具体实现
    return nullptr;
}

std::unique_ptr<PostRegAllocPass> PostRegAllocPassFactory::createPass(const std::string& passName) {
    if (passName == "ARMPostRegAllocMachineCodePeephole") {
        return createPostRegAllocMachineCodePeephole();
    } else if (passName == "ARMStackOptimization") {
        return createStackOptimization();
    } else if (passName == "ARMBranchOptimization") {
        return createBranchOptimization();
    } else if (passName == "ARMPostRegAllocRegisterCoalescing") {
        return createRegisterCoalescing();
    } else if (passName == "ARMTailCallOptimization") {
        return createTailCallOptimization();
    } else if (passName == "ARMRedundantInstructionElimination") {
        return createRedundantInstructionElimination();
    } else if (passName == "ARMAddressComputationOptimization") {
        return createAddressComputationOptimization();
    } else if (passName == "ARMPrologueEpilogueOptimization") {
        return createPrologueEpilogueOptimization();
    }
    return nullptr;
}

std::vector<std::string> PostRegAllocPassFactory::getAvailablePassNames() {
    return {
        "ARMPostRegAllocMachineCodePeephole",
        "ARMStackOptimization",
        "ARMBranchOptimization",
        "ARMPostRegAllocRegisterCoalescing",
        "ARMTailCallOptimization",
        "ARMRedundantInstructionElimination",
        "ARMAddressComputationOptimization",
        "ARMPrologueEpilogueOptimization"
    };
}

} // namespace ARM
} // namespace Target
