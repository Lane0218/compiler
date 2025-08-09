/**
 * @file ARMOptimizationManager.h
 * @brief ARM优化管理器
 * 
 * 本文件定义了ARM优化管理器，负责统一管理两阶段优化：
 * 1. 寄存器分配前优化 (PreRegAllocOptimizer)
 * 2. 寄存器分配后优化 (PostRegAllocOptimizer)
 * 
 * 提供了统一的接口来控制整个优化流程。
 */

#ifndef ARM_OPTIMIZATION_MANAGER_H
#define ARM_OPTIMIZATION_MANAGER_H

#include "ARM.h"
#include "ARMPreRegAllocOptimizer.h"
#include "ARMPostRegAllocOptimizer.h"
#include <memory>
#include <string>
#include <vector>
#include <unordered_map>

namespace Target {
namespace ARM {

/**
 * @brief ARM优化管理器
 * 
 * 统一管理ARM后端的两阶段优化流程，提供简洁的接口
 * 来控制寄存器分配前后的优化。
 */
class ARMOptimizationManager {
public:
    /**
     * @brief 优化配置结构
     */
    struct OptimizationConfig {
        int optLevel = 1;                    ///< 优化级别
        bool enablePreRegAllocOpt = true;    ///< 启用寄存器分配前优化
        bool enablePostRegAllocOpt = true;   ///< 启用寄存器分配后优化
        bool enableDependencyCheck = true;   ///< 启用依赖检查
        bool enableVerboseLogging = false;   ///< 启用详细日志
        bool enableStackOptimization = true; ///< 启用栈优化
        bool enableBranchOptimization = true; ///< 启用分支优化
        
        /// 自定义Pass列表 (Pass名称 -> 是否启用)
        std::unordered_map<std::string, bool> customPasses;
    };

    ARMOptimizationManager();
    ~ARMOptimizationManager() = default;

    /**
     * @brief 使用默认配置执行完整的优化流程
     * 
     * @param module ARM模块
     * @param optLevel 优化级别
     * @return true 优化成功
     */
    bool optimizeModule(ARMModule* module, int optLevel = 1);

    /**
     * @brief 使用自定义配置执行优化流程
     * 
     * @param module ARM模块
     * @param config 优化配置
     * @return true 优化成功
     */
    bool optimizeModule(ARMModule* module, const OptimizationConfig& config);

    /**
     * @brief 执行寄存器分配前优化
     * 
     * @param module ARM模块
     * @param optLevel 优化级别
     * @return true 优化成功
     */
    bool runPreRegAllocOptimization(ARMModule* module, int optLevel = 1);

    /**
     * @brief 执行寄存器分配后优化
     * 
     * @param module ARM模块
     * @param optLevel 优化级别
     * @return true 优化成功
     */
    bool runPostRegAllocOptimization(ARMModule* module, int optLevel = 1);

    /**
     * @brief 获取寄存器分配前优化器
     * 
     * @return 寄存器分配前优化器引用
     */
    ARMPreRegAllocOptimizer& getPreRegAllocOptimizer() {
        return *preRegAllocOptimizer;
    }

    /**
     * @brief 获取寄存器分配后优化器
     * 
     * @return 寄存器分配后优化器引用
     */
    ARMPostRegAllocOptimizer& getPostRegAllocOptimizer() {
        return *postRegAllocOptimizer;
    }

    /**
     * @brief 设置优化配置
     * 
     * @param config 优化配置
     */
    void setConfig(const OptimizationConfig& config) {
        this->config = config;
    }

    /**
     * @brief 获取当前优化配置
     * 
     * @return 优化配置
     */
    const OptimizationConfig& getConfig() const {
        return config;
    }

    /**
     * @brief 重置所有优化器状态
     */
    void reset();

    /**
     * @brief 获取优化统计信息
     * 
     * @return 优化统计信息字符串
     */
    std::string getOptimizationStats() const;

    /**
     * @brief 验证优化配置的有效性
     * 
     * @param config 要验证的配置
     * @return true 如果配置有效
     */
    static bool validateConfig(const OptimizationConfig& config);

    /**
     * @brief 创建默认优化配置
     * 
     * @param optLevel 优化级别
     * @return 默认配置
     */
    static OptimizationConfig createDefaultConfig(int optLevel = 1);

    /**
     * @brief 创建调试优化配置（启用详细日志）
     * 
     * @param optLevel 优化级别
     * @return 调试配置
     */
    static OptimizationConfig createDebugConfig(int optLevel = 1);

    /**
     * @brief 创建快速优化配置（禁用耗时的优化）
     * 
     * @param optLevel 优化级别
     * @return 快速配置
     */
    static OptimizationConfig createFastConfig(int optLevel = 1);

private:
    /**
     * @brief 应用配置到优化器
     * 
     * @param config 优化配置
     */
    void applyConfig(const OptimizationConfig& config);

    /**
     * @brief 记录优化开始
     * 
     * @param stage 优化阶段名称
     * @param module ARM模块
     */
    void logOptimizationStart(const std::string& stage, const ARMModule* module);

    /**
     * @brief 记录优化结束
     * 
     * @param stage 优化阶段名称
     * @param success 是否成功
     * @param changes 修改次数
     */
    void logOptimizationEnd(const std::string& stage, bool success, int changes);

    /// 寄存器分配前优化器
    std::unique_ptr<ARMPreRegAllocOptimizer> preRegAllocOptimizer;
    
    /// 寄存器分配后优化器
    std::unique_ptr<ARMPostRegAllocOptimizer> postRegAllocOptimizer;
    
    /// 当前优化配置
    OptimizationConfig config;
    
    /// 优化统计信息
    struct {
        int preRegAllocChanges = 0;   ///< 寄存器分配前优化修改次数
        int postRegAllocChanges = 0;  ///< 寄存器分配后优化修改次数
        int totalFunctionsOptimized = 0; ///< 优化的函数总数
        double preRegAllocTime = 0.0;     ///< 寄存器分配前优化耗时
        double postRegAllocTime = 0.0;    ///< 寄存器分配后优化耗时
    } stats;
};

} // namespace ARM
} // namespace Target

#endif // ARM_OPTIMIZATION_MANAGER_H
