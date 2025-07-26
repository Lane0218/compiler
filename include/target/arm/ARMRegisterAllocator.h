/**
 * @file ARMRegisterAllocator.h
 * @brief ARM架构寄存器分配器
 */
#ifndef ARM_REGISTER_ALLOCATOR_H
#define ARM_REGISTER_ALLOCATOR_H

#include "MIR.h"
#include "ARM.h"
#include "ARMRegisterInfo.h"  // 添加ARMRegisterInfo.h以获取Register类型
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <set>
#include <map>
#include <queue>

namespace Target {
namespace ARM {

class ARMFunction;
class ARMInstruction;

/**
 * @brief ARM架构寄存器分配器
 * 
 * 使用图着色算法为MIR中的虚拟寄存器分配物理寄存器
 */
class ARMRegisterAllocator {
public:
    ARMRegisterAllocator();
    ~ARMRegisterAllocator() = default;

    /**
     * @brief 对一个ARM函数进行寄存器分配
     * 
     * @param func ARM函数
     * @return true 寄存器分配成功
     * @return false 寄存器分配失败
     */
    bool runOnFunction(ARMFunction* func);

private:
    // ===== 图着色算法的主要步骤 =====

    /**
     * @brief 构建虚拟寄存器之间的干涉图
     */
    void buildInterferenceGraph(ARMFunction* func);

    /**
     * @brief 执行图着色算法
     * @return true 着色成功
     * @return false 着色失败，需要处理溢出
     */
    bool colorGraph(ARMFunction* func);

    /**
     * @brief 处理寄存器溢出情况
     * @param spilledVReg 溢出的虚拟寄存器
     */
    void handleSpill(int spilledVReg);

    // ===== 活跃性分析 =====

    /**
     * @brief 计算程序点的活跃变量
     */
    void computeLiveness(ARMFunction* func);

    /**
     * @brief 计算指令的定义和使用的寄存器
     *
     * @param inst 指令
     * @param defs 定义的寄存器集合(输出)
     * @param uses 使用的寄存器集合(输出)
     */
    void computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses);

    /**
     * @brief 为临时变量添加与基本变量的干涉边
     *
     * 这是专门处理临时变量寄存器分配问题的补丁函数
     */
    void addTemporaryVariableInterferences();

    /**
     * @brief 嵌套循环寄存器分配优化
     *
     * 统一处理嵌套循环中的活跃性分析和干涉图构建问题
     */
    void optimizeNestedLoopRegisterAllocation(ARMFunction* func);

private:
    // 嵌套循环优化的内部数据结构
    struct VariableLifetime {
        int virtualReg;
        std::string defBlock;
        std::string useBlock;
        bool isCrossBlock;
        int loopLevel;
    };

    // 控制流图节点，用于精确的活跃性分析
    struct CFGNode {
        std::string blockName;
        int executionOrder;  // 执行顺序，用于生命周期重叠检测
        std::vector<std::string> successors;
        std::vector<std::string> predecessors;
        int nestingLevel;    // 嵌套层级深度
    };

    // 变量的精确生命周期信息
    struct PreciseLifetime {
        int virtualReg;
        int defOrder;        // 定义时的执行顺序
        int useOrder;        // 使用时的执行顺序
        std::vector<std::string> livePath;  // 从定义到使用的路径
        bool isNestedLoopVar; // 是否为嵌套循环变量
    };

    /**
     * @brief 构建控制流图，用于精确的活跃性分析
     */
    std::map<std::string, CFGNode> buildControlFlowGraph(ARMFunction* func);

    /**
     * @brief 计算基本块的执行顺序，用于生命周期重叠检测
     */
    void computeExecutionOrder(std::map<std::string, CFGNode>& cfg);

    /**
     * @brief 收集所有变量的精确生命周期信息
     */
    std::vector<PreciseLifetime> collectPreciseLifetimes(ARMFunction* func,
                                                        const std::map<std::string, CFGNode>& cfg);

    /**
     * @brief 系统性的嵌套循环活跃性分析修复
     */
    void systematicNestedLoopLivenessFix(ARMFunction* func,
                                        const std::vector<PreciseLifetime>& lifetimes,
                                        const std::map<std::string, CFGNode>& cfg);

    /**
     * @brief 基于生命周期重叠的系统性干涉边构建
     */
    void buildSystematicInterferences(const std::vector<PreciseLifetime>& lifetimes);

    /**
     * @brief 检查两个基本块之间是否存在控制流路径
     */
    bool hasControlFlowPath(const std::string& fromBlock,
                           const std::string& toBlock,
                           ARMFunction* func);

    /**
     * @brief 获取基本块的循环层级
     */
    int getLoopLevel(const std::string& blockName);

    /**
     * @brief 计算基本块的嵌套层级深度
     */
    int calculateNestingLevel(const std::string& blockName);

    /**
     * @brief 计算变量的生命周期路径
     */
    void computeLifetimePath(PreciseLifetime& lifetime, const std::map<std::string, CFGNode>& cfg);

    /**
     * @brief 检查两个变量的生命周期是否重叠
     */
    bool hasLifetimeOverlap(const PreciseLifetime& var1, const PreciseLifetime& var2);

    /**
     * @brief 从基本块名称中提取循环层级编号
     */
    int extractLoopLevel(const std::string& blockName);

    /**
     * @brief 为匹配指定模式的基本块分配执行顺序
     */
    void assignOrderToMatchingBlocks(std::map<std::string, CFGNode>& cfg,
                                   const std::string& pattern,
                                   int& order);

    // ===== 干涉图操作 =====

    /**
     * @brief 添加干涉边(表示两个寄存器不能分配到同一物理寄存器)
     */
    void addInterference(int vreg1, int vreg2);

    // ===== 寄存器池管理 =====

    /**
     * @brief 初始化可用物理寄存器池
     */
    void initAvailableRegisters();

    /**
     * @brief 获取ARM寄存器的颜色数(可用物理寄存器数)
     */
    int getNumColors() const;

    // ===== 调用约定处理 =====

    /**
     * @brief 保存被调用者保存的寄存器
     */
    void insertCalleeSavedRegisterCode(ARMFunction* func);

    // ===== 数据结构 =====

    // 干涉图：键是虚拟寄存器，值是与之冲突的虚拟寄存器集合
    std::map<int, std::set<int>> interferenceGraph;

    // 映射：虚拟寄存器 -> 物理寄存器
    std::map<int, ::ARM::Register> colorMapping;

    // 可用物理寄存器池
    std::vector<::ARM::Register> availableGPRegisters;   // 通用寄存器
    std::vector<::ARM::Register> availableFPRegisters;   // 浮点寄存器

    // 被调用者保存的寄存器集合
    std::set<::ARM::Register> calleeSavedRegs;
    std::set<::ARM::Register> callerSavedRegs;

    // 活跃性分析结果
    std::map<ARMInstruction*, std::set<int>> liveIn;
    std::map<ARMInstruction*, std::set<int>> liveOut;

    // 当前函数中使用的被调用者保存的寄存器
    std::set<::ARM::Register> usedCalleeSavedRegs;
    std::set<::ARM::Register> usedCallerSavedRegs;

    // 追踪当前寄存器分配是第几次尝试(用于处理溢出)
    int allocAttempt;

    // 需要溢出到栈上的虚拟寄存器
    std::set<int> spilledVRegs;
    
    // 当前处理的函数，用于溢出处理
    ARMFunction* currentFunc;
};

} // namespace ARM
} // namespace Target

#endif // ARM_REGISTER_ALLOCATOR_H
