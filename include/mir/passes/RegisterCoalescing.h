/**
 * @file RegisterCoalescing.h
 * @brief 该文件定义了寄存器合并优化Pass，用于消除冗余的寄存器间复制操作
 */

#ifndef MIR_REGISTER_COALESCING_H
#define MIR_REGISTER_COALESCING_H

#include "MIR.h"
#include "MIROptimizer.h"

namespace MIR {

/**
 * @brief 寄存器合并优化Pass
 *
 * 该Pass通过分析寄存器的生命周期来消除不必要的MOVE指令：
 * - 消除自复制指令 (MOVE R1, R1)
 * - 合并生命周期不冲突的寄存器
 * - 将使用目标寄存器的地方替换为源寄存器
 */
class RegisterCoalescing : public MachineFunctionPass {
public:
    RegisterCoalescing() : MachineFunctionPass("RegisterCoalescing"), movesEliminated(0) {}
    ~RegisterCoalescing() = default;

    /**
     * @brief 在机器函数上运行寄存器合并优化
     * @param func 需要优化的机器函数
     * @return 如果函数被修改则返回true，否则返回false
     */
    bool runOnFunction(MachineFunction* func) override;

    /**
     * @brief 打印优化统计信息
     */
    void printStatistics() const override {
        std::cout << "    Moves eliminated: " << movesEliminated << std::endl;
    }

    /**
     * @brief 重置统计信息
     */
    void resetStatistics() override {
        movesEliminated = 0;
    }

private:
    /**
     * @brief 在单个基本块上进行寄存器合并
     * @param block 需要优化的基本块
     * @return 如果基本块被修改则返回true
     */
    bool coalesceRegisters(MachineBasicBlock* block);

    /**
     * @brief 检查两个寄存器是否可以合并
     * @param srcReg 源寄存器
     * @param dstReg 目标寄存器
     * @param block 基本块
     * @param movePos MOVE指令的位置
     * @return 如果可以合并则返回true
     */
    bool canCoalesce(int srcReg, int dstReg, MachineBasicBlock* block, size_t movePos);

    /**
     * @brief 执行寄存器合并
     * @param block 基本块
     * @param movePos MOVE指令的位置
     * @param srcReg 源寄存器
     * @param dstReg 目标寄存器
     * @return 如果成功合并则返回true
     */
    bool performCoalescing(MachineBasicBlock* block, size_t movePos, int srcReg, int dstReg);

    /**
     * @brief 检查指令是否定义寄存器
     * @param instr 指令
     * @return 如果指令定义寄存器则返回true
     */
    bool isDefiningInstruction(const MachineInstruction* instr) const;

    // 统计信息
    mutable int movesEliminated;  ///< 消除的MOVE指令数量
};

} // namespace MIR

#endif // MIR_REGISTER_COALESCING_H
