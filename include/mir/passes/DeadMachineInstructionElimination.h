/**
 * @file DeadMachineInstructionElimination.h
 * @brief 该文件定义了机器级死代码删除优化Pass，用于删除不会被执行或结果未被使用的指令
 */

#ifndef MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H
#define MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H

#include "mir/MIR.h"

namespace MIR {

/**
 * @brief 机器级死代码删除优化Pass
 */
class DeadMachineInstructionElimination {
public:
    DeadMachineInstructionElimination() = default;
    ~DeadMachineInstructionElimination() = default;

    /**
     * @brief 在机器函数上运行死代码消除
     * @param func 需要优化的机器函数
     * @return 如果函数被修改则返回true，否则返回false
     */
    bool runOnFunction(MachineFunction *func);
};

} // namespace MIR

#endif // MIR_DEAD_MACHINE_INSTRUCTION_ELIMINATION_H
