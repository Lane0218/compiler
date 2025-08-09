/**
 * @file ARMOptimizationManager.cpp
 * @brief ARM优化管理器实现
 * 
 * 本文件实现了ARM优化管理器，负责统一管理两阶段优化流程。
 */

#include "ARMOptimizationManager.h"
#include "passes/ARMPreRegAllocPasses.h"
#include "passes/ARMPostRegAllocPasses.h"
#include "Debug.h"
#include <chrono>

namespace Target {
namespace ARM {

ARMOptimizationManager::ARMOptimizationManager() 
    : preRegAllocOptimizer(std::make_unique<ARMPreRegAllocOptimizer>()),
      postRegAllocOptimizer(std::make_unique<ARMPostRegAllocOptimizer>()) {
    // 初始化默认配置
    config = createDefaultConfig(1);
}

bool ARMOptimizationManager::optimizeModule(ARMModule* module, int optLevel) {
    auto defaultConfig = createDefaultConfig(optLevel);
    return optimizeModule(module, defaultConfig);
}

bool ARMOptimizationManager::optimizeModule(ARMModule* module, const OptimizationConfig& config) {
    if (!module) {
        Utils::Debug::error("ARMOptimizationManager: 无效的模块");
        return false;
    }

    // 验证配置
    if (!validateConfig(config)) {
        Utils::Debug::error("ARMOptimizationManager: 无效的优化配置");
        return false;
    }

    // 应用配置
    applyConfig(config);

    bool success = true;

    // 执行寄存器分配前优化
    if (config.enablePreRegAllocOpt) {
        success &= runPreRegAllocOptimization(module, config.optLevel);
    }

    // 注意：寄存器分配和栈布局生成在这里执行
    // 这部分由调用者负责，因为它们不属于优化管理器的职责

    // 执行寄存器分配后优化
    if (config.enablePostRegAllocOpt) {
        success &= runPostRegAllocOptimization(module, config.optLevel);
    }

    return success;
}

bool ARMOptimizationManager::runPreRegAllocOptimization(ARMModule* module, int optLevel) {
    if (!module) return false;

    logOptimizationStart("PreRegAlloc", module);

    auto startTime = std::chrono::high_resolution_clock::now();

    // 暂时返回true，等待具体实现
    // 使用optLevel避免未使用参数警告
    bool success = true; // preRegAllocOptimizer->optimize(module, optLevel);
    (void)optLevel; // 避免未使用参数警告

    auto endTime = std::chrono::high_resolution_clock::now();

    auto duration = std::chrono::duration_cast<std::chrono::milliseconds>(endTime - startTime);
    stats.preRegAllocTime = duration.count() / 1000.0;

    // 统计修改次数（这里需要从优化器获取）
    // stats.preRegAllocChanges = preRegAllocOptimizer->getChangeCount();

    logOptimizationEnd("PreRegAlloc", success, stats.preRegAllocChanges);
    return success;
}

bool ARMOptimizationManager::runPostRegAllocOptimization(ARMModule* module, int optLevel) {
    if (!module) return false;

    logOptimizationStart("PostRegAlloc", module);

    auto startTime = std::chrono::high_resolution_clock::now();

    // 暂时返回true，等待具体实现
    // 使用optLevel避免未使用参数警告
    bool success = true; // postRegAllocOptimizer->optimize(module, optLevel);
    (void)optLevel; // 避免未使用参数警告

    auto endTime = std::chrono::high_resolution_clock::now();

    auto duration = std::chrono::duration_cast<std::chrono::milliseconds>(endTime - startTime);
    stats.postRegAllocTime = duration.count() / 1000.0;

    // 统计修改次数
    // stats.postRegAllocChanges = postRegAllocOptimizer->getChangeCount();

    logOptimizationEnd("PostRegAlloc", success, stats.postRegAllocChanges);
    return success;
}

void ARMOptimizationManager::reset() {
    preRegAllocOptimizer = std::make_unique<ARMPreRegAllocOptimizer>();
    postRegAllocOptimizer = std::make_unique<ARMPostRegAllocOptimizer>();
    
    // 重置统计信息
    stats = {};
}

std::string ARMOptimizationManager::getOptimizationStats() const {
    std::ostringstream oss;
    oss << "=== ARM优化统计信息 ===\n";
    oss << "寄存器分配前优化:\n";
    oss << "  - 修改次数: " << stats.preRegAllocChanges << "\n";
    oss << "  - 耗时: " << stats.preRegAllocTime << "s\n";
    oss << "寄存器分配后优化:\n";
    oss << "  - 修改次数: " << stats.postRegAllocChanges << "\n";
    oss << "  - 耗时: " << stats.postRegAllocTime << "s\n";
    oss << "总计:\n";
    oss << "  - 优化函数数: " << stats.totalFunctionsOptimized << "\n";
    oss << "  - 总耗时: " << (stats.preRegAllocTime + stats.postRegAllocTime) << "s\n";
    return oss.str();
}

bool ARMOptimizationManager::validateConfig(const OptimizationConfig& config) {
    if (config.optLevel < 0 || config.optLevel > 3) {
        return false;
    }
    return true;
}

ARMOptimizationManager::OptimizationConfig 
ARMOptimizationManager::createDefaultConfig(int optLevel) {
    OptimizationConfig config;
    config.optLevel = optLevel;
    config.enablePreRegAllocOpt = (optLevel > 0);
    config.enablePostRegAllocOpt = (optLevel > 0);
    config.enableDependencyCheck = true;
    config.enableVerboseLogging = false;
    config.enableStackOptimization = (optLevel > 0);
    config.enableBranchOptimization = (optLevel >= 2);
    return config;
}

ARMOptimizationManager::OptimizationConfig 
ARMOptimizationManager::createDebugConfig(int optLevel) {
    auto config = createDefaultConfig(optLevel);
    config.enableVerboseLogging = true;
    config.enableDependencyCheck = true;
    return config;
}

ARMOptimizationManager::OptimizationConfig 
ARMOptimizationManager::createFastConfig(int optLevel) {
    OptimizationConfig config;
    config.optLevel = optLevel;
    config.enablePreRegAllocOpt = (optLevel > 0);
    config.enablePostRegAllocOpt = false;  // 禁用耗时的后优化
    config.enableDependencyCheck = false;  // 禁用依赖检查以加速
    config.enableVerboseLogging = false;
    config.enableStackOptimization = false;
    config.enableBranchOptimization = false;
    return config;
}

void ARMOptimizationManager::applyConfig(const OptimizationConfig& config) {
    this->config = config;
    
    // 配置寄存器分配前优化器
    preRegAllocOptimizer->setDependencyCheckEnabled(config.enableDependencyCheck);
    preRegAllocOptimizer->setVerboseLogging(config.enableVerboseLogging);
    
    // 配置寄存器分配后优化器
    postRegAllocOptimizer->setDependencyCheckEnabled(config.enableDependencyCheck);
    postRegAllocOptimizer->setVerboseLogging(config.enableVerboseLogging);
    postRegAllocOptimizer->setStackOptimizationEnabled(config.enableStackOptimization);
    postRegAllocOptimizer->setBranchOptimizationEnabled(config.enableBranchOptimization);
}

void ARMOptimizationManager::logOptimizationStart(const std::string& stage, const ARMModule* module) {
    if (config.enableVerboseLogging) {
        Utils::Debug::debug("开始 " + stage + " 优化，模块包含 " +
                          std::to_string(module->getFunctions().size()) + " 个函数");
    }
}

void ARMOptimizationManager::logOptimizationEnd(const std::string& stage, bool success, int changes) {
    if (config.enableVerboseLogging) {
        std::string result = success ? "成功" : "失败";
        Utils::Debug::debug(stage + " 优化" + result + "，共进行 " +
                          std::to_string(changes) + " 次修改");
    }
}

} // namespace ARM
} // namespace Target
