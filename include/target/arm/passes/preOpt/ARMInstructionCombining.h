/**
 * @file ARMInstructionCombining.h
 * @brief ARM指令合并优化Pass (寄存器分配前版本)
 * 
 * 本文件定义了ARM指令合并优化Pass，用于识别和合并可以用更少或更高效指令
 * 表示的指令序列。此优化在寄存器分配前执行，操作虚拟寄存器。
 */

#ifndef ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H
#define ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H

#include "passes/ARMPassNew.h"
#include <vector>
#include <utility>

namespace Target {
namespace ARM {

/**
 * @brief ARM指令合并优化Pass (寄存器分配前版本)
 * 
 * 此Pass查找可以合并或简化的指令序列，并用更高效的指令替代。
 * 专注于ARM特有的指令合并模式，避免与IR阶段重复。
 */
class ARMPreRegAllocInstructionCombining : public PreRegAllocPass {
public:
    ARMPreRegAllocInstructionCombining() = default;
    ~ARMPreRegAllocInstructionCombining() = default;

    /**
     * @brief 对函数执行指令合并优化
     * 
     * @param func ARM函数
     * @return true 如果函数被修改
     * @return false 如果函数未被修改
     */
    bool runOnFunction(ARMFunction* func) override;

    /**
     * @brief 获取Pass名称
     * 
     * @return Pass名称
     */
    std::string getName() const override {
        return "ARMPreRegAllocInstructionCombining";
    }

    /**
     * @brief 获取Pass优先级
     * 
     * @return 优先级值
     */
    int getPriority() const override { 
        return 10; 
    }

    /**
     * @brief 获取最小优化级别
     * 
     * @return 最小优化级别
     */
    int getMinOptLevel() const override { 
        return 1; 
    }

private:
    /**
     * @brief 尝试合并基本块中的指令
     * 
     * @param bb ARM基本块
     * @return true 如果基本块被修改
     * @return false 如果基本块未被修改
     */
    bool combineInstructions(ARMBasicBlock* bb);

    /**
     * @brief 检查是否可以合并连续的MOV指令
     * 
     * @param inst1 第一条指令
     * @param inst2 第二条指令
     * @return 合并后的指令，或nullptr如果不能合并
     */
    std::unique_ptr<ARMInstruction> tryCombinemovInstructions(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 检查是否可以合并加载/存储指令
     * 
     * @param inst1 第一条指令
     * @param inst2 第二条指令
     * @return 合并后的指令，或nullptr如果不能合并
     */
    std::unique_ptr<ARMInstruction> tryCombineMemoryInstructions(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 检测并移除冗余的自我赋值MOV指令
     * 
     * @param bb ARM基本块
     * @return true 如果移除了任何指令
     * @return false 如果没有移除指令
     */
    bool removeRedundantSelfMoves(ARMBasicBlock* bb);
    
    /**
     * @brief 优化被其他指令分隔的相关MOV指令
     * 
     * 该方法处理模式如：MOV X, Y; [非影响指令]; MOV Y, X
     * 这种模式中，值被临时存入一个寄存器，然后在几条指令后又被移回原始寄存器
     * 
     * @param bb ARM基本块
     * @return true 如果移除了任何指令
     * @return false 如果没有移除指令
     */
    bool optimizeNonAdjacentMoves(ARMBasicBlock* bb);
    
    /**
     * @brief 优化在栈操作指令周围的寄存器传输
     * 
     * 专门处理这种模式：MOV X, Y; ADD SP, SP, #imm; MOV Y, X
     * 这种模式通常出现在函数返回值处理时，值被临时存储在寄存器中，然后栈调整后又被移回
     * 
     * @param bb ARM基本块
     * @return true 如果优化了任何指令
     * @return false 如果没有优化指令
     */
    bool optimizeRegisterTransferAroundStackOps(ARMBasicBlock* bb);

    /**
     * @brief 优化ARM寻址模式
     * 
     * 将基址+偏移的计算合并到内存访问指令中
     * 
     * @param bb ARM基本块
     * @return true 如果优化了任何指令
     */
    bool optimizeAddressingModes(ARMBasicBlock* bb);

    /**
     * @brief 合并ARM条件执行指令
     * 
     * 利用ARM的条件执行特性合并简单的分支
     * 
     * @param bb ARM基本块
     * @return true 如果优化了任何指令
     */
    bool combineConditionalInstructions(ARMBasicBlock* bb);

    /**
     * @brief 生成ARM复合指令
     * 
     * 生成MADD, MSUB等复合指令
     * 
     * @param bb ARM基本块
     * @return true 如果优化了任何指令
     */
    bool generateCompoundInstructions(ARMBasicBlock* bb);
};

} // namespace ARM
} // namespace Target

#endif // ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H
