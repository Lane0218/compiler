/**
 * @file ARMPreRegAllocInstructionCombining.h
 * @brief ARM寄存器分配前指令合并优化Pass (头文件)
 *
 * 本文件定义了ARM寄存器分配前指令合并优化Pass，专门处理不需要准确寄存器
 * 生命周期信息的优化，如复合指令生成、条件执行合并、寻址模式优化等。
 */

#ifndef ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H
#define ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H

#include "passes/ARMPassNew.h"
#include <vector>
#include <utility>

namespace Target {
namespace ARM {

/**
 * @brief ARM寄存器分配前指令合并优化Pass
 *
 * 该Pass在寄存器分配前执行，专门处理不需要准确寄存器生命周期信息的优化：
 * - 复合指令生成 (如 ADD + MUL → MADD)
 * - 条件执行合并 (利用ARM条件执行特性)
 *
 * 注意：涉及寄存器生命周期的优化(如MOV合并、寻址模式优化)应在PostRegAlloc阶段进行。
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

    /**
     * @brief 检查寄存器在指定位置之后是否还被使用
     *
     * @param bb 基本块
     * @param startIndex 开始检查的指令索引
     * @param regId 寄存器ID
     * @return true 如果寄存器在之后还被使用
     */
    bool isRegisterUsedAfter(ARMBasicBlock* bb, size_t startIndex, int regId);
};

} // namespace ARM
} // namespace Target

#endif // ARM_PRE_REG_ALLOC_INSTRUCTION_COMBINING_H
