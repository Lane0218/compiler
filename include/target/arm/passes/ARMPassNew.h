/**
 * @file ARMPassNew.h
 * @brief 重构后的ARM优化Pass基类
 * 
 * 本文件定义了重构后的ARM优化Pass基类，支持两阶段优化：
 * 1. PreRegAllocPass: 寄存器分配前优化
 * 2. PostRegAllocPass: 寄存器分配后优化
 * 
 * 新的设计提供了更好的阶段划分、依赖管理和扩展性。
 */

#ifndef ARM_PASS_NEW_H
#define ARM_PASS_NEW_H

#include "ARM.h"
#include <string>
#include <vector>
#include <memory>

namespace Target {
namespace ARM {

/**
 * @brief ARM优化Pass基类
 * 
 * 所有ARM优化Pass的基类，定义了通用接口和阶段标识。
 * 支持依赖管理和Pass无效化机制。
 */
class ARMPass {
public:
    /**
     * @brief 优化阶段枚举
     */
    enum class Stage {
        PRE_REG_ALLOC,    ///< 寄存器分配前阶段
        POST_REG_ALLOC    ///< 寄存器分配后阶段
    };

    ARMPass() = default;
    virtual ~ARMPass() = default;

    /**
     * @brief 对单个函数执行优化
     * 
     * @param func ARM函数
     * @return true 如果函数被修改
     * @return false 如果函数未被修改
     */
    virtual bool runOnFunction(ARMFunction* func) = 0;

    /**
     * @brief 获取Pass名称
     * 
     * @return Pass名称
     */
    virtual std::string getName() const = 0;

    /**
     * @brief 获取Pass所属的优化阶段
     * 
     * @return 优化阶段
     */
    virtual Stage getStage() const = 0;

    /**
     * @brief 获取此Pass依赖的其他Pass名称列表
     * 
     * @return 依赖的Pass名称列表
     */
    virtual std::vector<std::string> getRequiredPasses() const { 
        return {}; 
    }

    /**
     * @brief 获取此Pass会使无效的其他Pass名称列表
     * 
     * @return 会被无效化的Pass名称列表
     */
    virtual std::vector<std::string> getInvalidatedPasses() const { 
        return {}; 
    }

    /**
     * @brief 检查Pass是否可以在指定优化级别下运行
     * 
     * @param optLevel 优化级别
     * @return true 如果可以运行
     */
    virtual bool shouldRun(int optLevel) const {
        return optLevel >= getMinOptLevel();
    }

    /**
     * @brief 获取Pass运行所需的最小优化级别
     * 
     * @return 最小优化级别
     */
    virtual int getMinOptLevel() const { 
        return 1; 
    }

    /**
     * @brief 获取Pass的优先级（用于排序）
     * 数值越小优先级越高
     * 
     * @return 优先级值
     */
    virtual int getPriority() const { 
        return 100; 
    }
};

/**
 * @brief 寄存器分配前优化Pass基类
 * 
 * 在指令选择后、寄存器分配前执行的优化Pass。
 * 这个阶段的Pass操作虚拟寄存器，不依赖物理寄存器分配结果。
 */
class PreRegAllocPass : public ARMPass {
public:
    Stage getStage() const override { 
        return Stage::PRE_REG_ALLOC; 
    }

protected:
    /**
     * @brief 检查操作数是否为虚拟寄存器
     * 
     * @param operand ARM操作数
     * @return true 如果是虚拟寄存器
     */
    bool isVirtualRegister(const ARMOperand& operand) const;

    /**
     * @brief 检查指令是否可以在寄存器分配前优化
     * 
     * @param inst ARM指令
     * @return true 如果可以优化
     */
    bool canOptimizePreRegAlloc(const ARMInstruction* inst) const;
};

/**
 * @brief 寄存器分配后优化Pass基类
 * 
 * 在寄存器分配后、栈布局确定后、汇编生成前执行的优化Pass。
 * 这个阶段的Pass操作物理寄存器，可以利用寄存器分配和栈布局信息。
 */
class PostRegAllocPass : public ARMPass {
public:
    Stage getStage() const override { 
        return Stage::POST_REG_ALLOC; 
    }

protected:
    /**
     * @brief 检查操作数是否为物理寄存器
     * 
     * @param operand ARM操作数
     * @return true 如果是物理寄存器
     */
    bool isPhysicalRegister(const ARMOperand& operand) const;

    /**
     * @brief 检查指令是否可以在寄存器分配后优化
     * 
     * @param inst ARM指令
     * @return true 如果可以优化
     */
    bool canOptimizePostRegAlloc(const ARMInstruction* inst) const;

    /**
     * @brief 获取函数的栈帧信息
     * 
     * @param func ARM函数
     * @return 栈帧大小
     */
    int getStackFrameSize(const ARMFunction* func) const;

    /**
     * @brief 检查寄存器是否为callee-saved寄存器
     * 
     * @param regId 寄存器ID
     * @return true 如果是callee-saved寄存器
     */
    bool isCalleeSavedRegister(int regId) const;

    /**
     * @brief 检查寄存器是否为caller-saved寄存器
     * 
     * @param regId 寄存器ID
     * @return true 如果是caller-saved寄存器
     */
    bool isCallerSavedRegister(int regId) const;
};

/**
 * @brief Pass依赖分析器
 * 
 * 用于分析Pass之间的依赖关系，确保Pass按正确顺序执行。
 */
class PassDependencyAnalyzer {
public:
    /**
     * @brief 分析Pass依赖关系并排序
     * 
     * @param passes Pass列表
     * @return 排序后的Pass列表
     */
    template<typename PassType>
    static std::vector<std::unique_ptr<PassType>> 
    sortPassesByDependency(std::vector<std::unique_ptr<PassType>>& passes);

    /**
     * @brief 检查Pass依赖是否满足
     * 
     * @param pass 要检查的Pass
     * @param availablePasses 可用的Pass名称列表
     * @return true 如果依赖满足
     */
    static bool checkDependencies(const ARMPass* pass, 
                                const std::vector<std::string>& availablePasses);

private:
    /**
     * @brief 拓扑排序Pass
     */
    template<typename PassType>
    static void topologicalSort(std::vector<std::unique_ptr<PassType>>& passes);
};

} // namespace ARM
} // namespace Target

#endif // ARM_PASS_NEW_H
