/**
 * @file ARMPostRegAllocOptimizer.h
 * @brief ARM寄存器分配后优化器
 * 
 * 本文件定义了ARM寄存器分配后优化器，负责在寄存器分配后、栈布局确定后、
 * 汇编生成前对ARM指令序列进行优化。该阶段的优化操作物理寄存器，
 * 可以利用寄存器分配和栈布局信息。
 */

#ifndef ARM_POST_REG_ALLOC_OPTIMIZER_H
#define ARM_POST_REG_ALLOC_OPTIMIZER_H

#include "ARM.h"
#include "passes/ARMPassNew.h"
#include <memory>
#include <vector>
#include <string>
#include <unordered_set>

namespace Target {
namespace ARM {

/**
 * @brief ARM寄存器分配后优化器
 * 
 * 负责管理和执行寄存器分配后的优化Pass。
 * 这些优化在寄存器分配后、栈布局确定后、汇编生成前执行，操作物理寄存器。
 */
class ARMPostRegAllocOptimizer {
public:
    ARMPostRegAllocOptimizer();
    ~ARMPostRegAllocOptimizer() = default;

    /**
     * @brief 对ARM模块执行寄存器分配后优化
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
    void addPass(std::unique_ptr<PostRegAllocPass> pass);

    /**
     * @brief 根据优化级别初始化默认Pass
     * 
     * @param optLevel 优化级别
     */
    void initDefaultPasses(int optLevel);

    /**
     * @brief 清空所有Pass
     */
    void clearPasses();

    /**
     * @brief 获取当前Pass数量
     * 
     * @return Pass数量
     */
    size_t getPassCount() const { return passes.size(); }

    /**
     * @brief 启用/禁用Pass依赖检查
     * 
     * @param enable 是否启用
     */
    void setDependencyCheckEnabled(bool enable) { 
        dependencyCheckEnabled = enable; 
    }

    /**
     * @brief 启用/禁用详细日志
     * 
     * @param enable 是否启用
     */
    void setVerboseLogging(bool enable) { 
        verboseLogging = enable; 
    }

    /**
     * @brief 获取已执行的Pass名称列表
     * 
     * @return Pass名称列表
     */
    const std::vector<std::string>& getExecutedPasses() const {
        return executedPasses;
    }

    /**
     * @brief 设置是否启用栈优化
     * 
     * @param enable 是否启用
     */
    void setStackOptimizationEnabled(bool enable) {
        stackOptimizationEnabled = enable;
    }

    /**
     * @brief 设置是否启用分支优化
     * 
     * @param enable 是否启用
     */
    void setBranchOptimizationEnabled(bool enable) {
        branchOptimizationEnabled = enable;
    }

private:
    /**
     * @brief 验证Pass依赖关系
     * 
     * @return true 如果所有依赖都满足
     */
    bool validateDependencies();

    /**
     * @brief 按依赖关系排序Pass
     */
    void sortPassesByDependency();

    /**
     * @brief 检查Pass是否应该运行
     * 
     * @param pass Pass指针
     * @param optLevel 优化级别
     * @return true 如果应该运行
     */
    bool shouldRunPass(const PostRegAllocPass* pass, int optLevel) const;

    /**
     * @brief 记录Pass执行结果
     * 
     * @param passName Pass名称
     * @param changed 是否修改了代码
     * @param funcName 函数名称
     */
    void logPassExecution(const std::string& passName, bool changed, 
                         const std::string& funcName);

    /**
     * @brief 更新无效化的Pass列表
     * 
     * @param invalidatedPasses 被无效化的Pass名称列表
     */
    void updateInvalidatedPasses(const std::vector<std::string>& invalidatedPasses);

    /**
     * @brief 验证函数的栈布局是否已确定
     * 
     * @param func ARM函数
     * @return true 如果栈布局已确定
     */
    bool isStackLayoutFinalized(const ARMFunction* func) const;

    /// 优化Pass列表
    std::vector<std::unique_ptr<PostRegAllocPass>> passes;
    
    /// 已执行的Pass名称列表
    std::vector<std::string> executedPasses;
    
    /// 被无效化的Pass名称集合
    std::unordered_set<std::string> invalidatedPasses;
    
    /// 是否启用依赖检查
    bool dependencyCheckEnabled;
    
    /// 是否启用详细日志
    bool verboseLogging;
    
    /// 是否启用栈优化
    bool stackOptimizationEnabled;
    
    /// 是否启用分支优化
    bool branchOptimizationEnabled;
    
    /// 总的修改计数
    int totalChanges;
};

/**
 * @brief 预定义的寄存器分配后优化Pass工厂
 */
class PostRegAllocPassFactory {
public:
    /**
     * @brief 创建指令合并优化Pass (寄存器分配后版本)
     *
     * @return 指令合并优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createInstructionCombining();

    /**
     * @brief 创建机器码窥孔优化Pass (寄存器分配后版本)
     *
     * @return 机器码窥孔优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createPostRegAllocMachineCodePeephole();

    /**
     * @brief 创建栈操作优化Pass
     * 
     * @return 栈操作优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createStackOptimization();

    /**
     * @brief 创建分支优化Pass
     * 
     * @return 分支优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createBranchOptimization();

    /**
     * @brief 创建寄存器合并Pass
     * 
     * @return 寄存器合并Pass
     */
    static std::unique_ptr<PostRegAllocPass> createRegisterCoalescing();

    /**
     * @brief 创建尾调用优化Pass
     * 
     * @return 尾调用优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createTailCallOptimization();

    /**
     * @brief 创建冗余指令消除Pass
     *
     * @return 冗余指令消除Pass
     */
    static std::unique_ptr<PostRegAllocPass> createRedundantInstructionElimination();

    /**
     * @brief 创建函数序言/尾声优化Pass
     *
     * @return 函数序言/尾声优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createPrologueEpilogueOptimization();

    /**
     * @brief 创建地址计算优化Pass
     * 
     * @return 地址计算优化Pass
     */
    static std::unique_ptr<PostRegAllocPass> createAddressComputationOptimization();

    /**
     * @brief 根据名称创建Pass
     * 
     * @param passName Pass名称
     * @return Pass实例，如果名称不识别则返回nullptr
     */
    static std::unique_ptr<PostRegAllocPass> createPass(const std::string& passName);

    /**
     * @brief 获取所有可用的Pass名称
     * 
     * @return Pass名称列表
     */
    static std::vector<std::string> getAvailablePassNames();
};

} // namespace ARM
} // namespace Target

#endif // ARM_POST_REG_ALLOC_OPTIMIZER_H
