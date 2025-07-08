/**
 * @file ARMInstructionCombining.h
 * @brief ARM指令合并优化Pass
 * 
 * 本文件定义了ARM指令合并优化Pass，用于识别和合并可以用更少或更高效指令
 * 表示的指令序列。此优化可以减少代码大小，提高执行效率。
 */

#ifndef ARM_INSTRUCTION_COMBINING_H
#define ARM_INSTRUCTION_COMBINING_H

#include "passes/ARMPass.h"
#include <vector>
#include <utility>

namespace Target {
namespace ARM {

/**
 * @brief ARM指令合并优化Pass
 * 
 * 此Pass查找可以合并或简化的指令序列，并用更高效的指令替代。
 * 例如，合并连续的加载/存储、使用特殊指令替换指令序列等。
 */
class ARMInstructionCombining : public ARMPass {
public:
    ARMInstructionCombining() = default;
    ~ARMInstructionCombining() = default;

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
        return "ARMInstructionCombining";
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
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTRUCTION_COMBINING_H 