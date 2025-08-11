/**
 * @file ARMPostRegAllocInstructionCombining.h
 * @brief ARM寄存器分配后指令合并优化Pass (头文件)
 * 
 * 本文件定义了ARM寄存器分配后指令合并优化Pass，专门处理需要准确寄存器
 * 生命周期信息的优化，如自我赋值MOV删除、非连续MOV优化等。
 */

#ifndef ARM_POST_REG_ALLOC_INSTRUCTION_COMBINING_H
#define ARM_POST_REG_ALLOC_INSTRUCTION_COMBINING_H

#include "passes/ARMPassNew.h"
#include "ARM.h"
#include "ARMInstruction.h"
#include <memory>

namespace Target {
namespace ARM {

/**
 * @brief ARM寄存器分配后指令合并优化Pass
 *
 * 该Pass在寄存器分配完成后执行，可以安全地进行以下优化：
 * - 删除自我赋值的MOV指令 (MOV X, X)
 * - 优化非连续的相关MOV指令
 * - 优化栈操作周围的寄存器传输
 * - 合并相邻的MOV指令
 * - 合并连续的内存访问指令
 * - 优化ARM寻址模式 (基址+偏移合并)
 */
class ARMPostRegAllocInstructionCombining : public PostRegAllocPass {
public:
    ARMPostRegAllocInstructionCombining() = default;
    virtual ~ARMPostRegAllocInstructionCombining() = default;

    /**
     * @brief 在函数上运行优化Pass
     * @param func 要优化的ARM函数
     * @return 如果进行了修改则返回true
     */
    bool runOnFunction(ARMFunction* func) override;

    /**
     * @brief 获取Pass名称
     * @return Pass名称
     */
    std::string getName() const override {
        return "ARMPostRegAllocInstructionCombining";
    }

    /**
     * @brief 获取最小优化级别
     * @return 最小优化级别
     */
    int getMinOptLevel() const override { return 1; }

    /**
     * @brief 获取Pass优先级
     * @return 优先级（数值越小优先级越高）
     */
    int getPriority() const override { return 5; }

private:
    /**
     * @brief 在基本块上进行指令合并
     * @param bb 要处理的基本块
     * @return 如果进行了修改则返回true
     */
    bool combineInstructions(ARMBasicBlock* bb);

    /**
     * @brief 移除冗余的自我赋值MOV指令
     * @param bb 要处理的基本块
     * @return 如果进行了修改则返回true
     */
    bool removeRedundantSelfMoves(ARMBasicBlock* bb);

    /**
     * @brief 优化被其他指令分隔的相关MOV指令
     * @param bb 要处理的基本块
     * @return 如果进行了修改则返回true
     */
    bool optimizeNonAdjacentMoves(ARMBasicBlock* bb);

    /**
     * @brief 优化栈操作周围的寄存器传输
     * @param bb 要处理的基本块
     * @return 如果进行了修改则返回true
     */
    bool optimizeRegisterTransferAroundStackOps(ARMBasicBlock* bb);

    /**
     * @brief 尝试合并两条相邻的MOV指令
     * @param inst1 第一条指令
     * @param inst2 第二条指令
     * @return 合并后的指令，如果无法合并则返回nullptr
     */
    std::unique_ptr<ARMInstruction> tryCombinemovInstructions(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 尝试合并两条相邻的内存访问指令
     * @param inst1 第一条指令
     * @param inst2 第二条指令
     * @return 合并后的指令，如果无法合并则返回nullptr
     */
    std::unique_ptr<ARMInstruction> tryCombineMemoryInstructions(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 优化ARM寻址模式
     *
     * 将基址+偏移的计算合并到内存访问指令中，例如：
     * ADD r1, r0, #4; LDR r2, [r1] -> LDR r2, [r0, #4]
     *
     * 该优化在寄存器分配后进行，因为需要看到最终的物理寄存器使用情况。
     *
     * @param bb 要处理的基本块
     * @return 如果进行了修改则返回true
     */
    bool optimizeAddressingModes(ARMBasicBlock* bb);
};

} // namespace ARM
} // namespace Target

#endif // ARM_POST_REG_ALLOC_INSTRUCTION_COMBINING_H
