/**
 * @file ARMOptimizer.h
 * @brief ARM指令级优化器
 * 
 * 本文件定义了ARM指令级优化器ARMOptimizer，负责在指令选择后、寄存器分配前
 * 对ARM指令序列进行优化。该优化器可应用多种针对ARM架构的优化Pass，
 * 以提高生成代码的质量和执行效率。
 */

#ifndef ARM_OPTIMIZER_H
#define ARM_OPTIMIZER_H

#include "ARM.h"
#include "passes/ARMPass.h"
#include <memory>
#include <vector>
#include <string>

namespace Target {
namespace ARM {

/**
 * @brief ARM指令级优化器
 * 
 * 负责管理和应用ARM指令级优化Pass，以优化指令序列。
 * 该优化器在指令选择后、寄存器分配前运行，可以利用ARM架构特性
 * 进行更有效的优化。
 */
class ARMOptimizer {
public:
    ARMOptimizer();
    ~ARMOptimizer() = default;

    /**
     * @brief 对ARM模块执行优化
     * 
     * @param module ARM模块
     * @param optLevel 优化级别
     * @return true 优化成功
     * @return false 优化失败
     */
    bool optimize(ARMModule* module, int optLevel = 1);

    /**
     * @brief 添加一个优化Pass
     * 
     * @param pass 优化Pass
     */
    void addPass(std::unique_ptr<ARMPass> pass);

    /**
     * @brief 根据优化级别初始化Pass
     * 
     * @param optLevel 优化级别
     */
    void initPasses(int optLevel);

private:
    /// 优化Pass列表
    std::vector<std::unique_ptr<ARMPass>> passes;
};

} // namespace ARM
} // namespace Target

#endif // ARM_OPTIMIZER_H 