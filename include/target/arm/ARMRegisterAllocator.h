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

private:

    // ===== 干涉图操作 =====

    /**
     * @brief 使用标准算法为指令添加干涉边
     */
    void addStandardInterferences(ARMInstruction* inst);

    /**
     * @brief 检查Move指令是否可以合并（源和目标共享寄存器）
     */
    bool isCoalescableMove(ARMInstruction* inst, int def, int use);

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
