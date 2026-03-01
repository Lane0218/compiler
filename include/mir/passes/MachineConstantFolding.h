/**
 * @file MachineConstantFolding.h
 * @brief 该文件定义了机器级常量折叠优化Pass，用于在编译时计算常量表达式
 */

#ifndef MIR_MACHINE_CONSTANT_FOLDING_H
#define MIR_MACHINE_CONSTANT_FOLDING_H

#include "MIR.h"
#include "MIROptimizer.h"
#include <memory>

namespace MIR {

/**
 * @brief 机器级常量折叠优化Pass
 *
 * 该Pass在MIR级别进行常量折叠，补充IR级别可能遗漏的常量计算：
 * - 折叠两个立即数的算术运算
 * - 折叠位运算和移位运算
 * - 将计算结果替换为单个MOVE指令
 */
class MachineConstantFolding : public MachineFunctionPass {
public:
    MachineConstantFolding() : MachineFunctionPass("MachineConstantFolding"), constantsFolded(0) {}
    ~MachineConstantFolding() = default;

    /**
     * @brief 在机器函数上运行常量折叠优化
     * @param func 需要优化的机器函数
     * @return 如果函数被修改则返回true，否则返回false
     */
    bool runOnFunction(MachineFunction* func) override;

    /**
     * @brief 打印优化统计信息
     */
    void printStatistics() const override {
        std::cout << "    Constants folded: " << constantsFolded << std::endl;
    }

    /**
     * @brief 重置统计信息
     */
    void resetStatistics() override {
        constantsFolded = 0;
    }

private:
    /**
     * @brief 在单个基本块上进行常量折叠
     * @param block 需要优化的基本块
     * @return 如果基本块被修改则返回true
     */
    bool foldConstants(MachineBasicBlock* block);

    /**
     * @brief 尝试折叠单条指令
     * @param instr 要检查的指令
     * @return 如果可以折叠，返回替换的MOVE指令，否则返回nullptr
     */
    std::unique_ptr<MachineInstruction> tryFoldInstruction(const MachineInstruction* instr);

    /**
     * @brief 检查运算是否会溢出
     * @param a 第一个操作数
     * @param b 第二个操作数
     * @param isAddition 是否是加法运算
     * @return 如果会溢出则返回true
     */
    bool willOverflow(int64_t a, int64_t b, bool isAddition) const;

    // 统计信息
    mutable int constantsFolded;  ///< 折叠的常量数量
};

} // namespace MIR

#endif // MIR_MACHINE_CONSTANT_FOLDING_H
