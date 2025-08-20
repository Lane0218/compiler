/**
 * @file DeadMachineInstructionElimination.h
 * @brief 该文件定义了机器级死代码删除优化Pass，用于删除不会被执行或结果未被使用的指令
 */

#ifndef MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H
#define MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H

#include "MIR.h"
#include "MIROptimizer.h"
#include <vector>
#include <unordered_set>

namespace MIR {

/**
 * @brief 机器级死代码删除优化Pass
 */
class DeadMachineInstructionElimination : public MachineFunctionPass {
public:
    DeadMachineInstructionElimination() : MachineFunctionPass("DeadMachineInstructionElimination") {}
    ~DeadMachineInstructionElimination() = default;

    /**
     * @brief 在机器函数上运行死代码消除
     * @param func 需要优化的机器函数
     * @return 如果函数被修改则返回true，否则返回false
     */
    bool runOnFunction(MachineFunction *func);

private:
    /**
     * @brief 在单个基本块上进行死代码消除
     * @param block 需要优化的基本块
     * @return 如果基本块被修改则返回true
     */
    bool eliminateDeadInstructions(MachineBasicBlock* block);

    /**
     * @brief 标记有副作用的指令为活跃
     * @param block 基本块
     * @param isLive 活跃性标记数组
     */
    void markInstructionsWithSideEffects(MachineBasicBlock* block, std::vector<bool>& isLive);

    /**
     * @brief 标记活跃指令和寄存器
     * @param block 基本块
     * @param isLive 活跃性标记数组
     * @param liveRegisters 活跃寄存器集合
     */
    void markLiveInstructions(MachineBasicBlock* block, std::vector<bool>& isLive, std::unordered_set<int>& liveRegisters);

    /**
     * @brief 删除死代码指令
     * @param block 基本块
     * @param isLive 活跃性标记数组
     * @return 如果删除了指令则返回true
     */
    bool removeDeadInstructions(MachineBasicBlock* block, const std::vector<bool>& isLive);

    /**
     * @brief 检查指令是否有副作用
     * @param instr 指令
     * @return 如果有副作用则返回true
     */
    bool hasSideEffects(const MachineInstruction* instr) const;

    /**
     * @brief 标记指令使用的寄存器为活跃
     * @param instr 指令
     * @param liveRegisters 活跃寄存器集合
     */
    void markUsedRegisters(const MachineInstruction* instr, std::unordered_set<int>& liveRegisters) const;

    /**
     * @brief 检查指令是否定义了活跃寄存器
     * @param instr 指令
     * @param liveRegisters 活跃寄存器集合
     * @return 如果定义了活跃寄存器则返回true
     */
    bool definesLiveRegister(const MachineInstruction* instr, const std::unordered_set<int>& liveRegisters) const;
};

} // namespace MIR

#endif // MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H
