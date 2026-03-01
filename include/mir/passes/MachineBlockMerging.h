/**
 * @file MachineBlockMerging.h
 * @brief 该文件定义了机器级基本块合并优化Pass，用于减少跳转指令
 */

#ifndef MIR_MACHINE_BLOCK_MERGING_H
#define MIR_MACHINE_BLOCK_MERGING_H

#include "MIR.h"
#include "MIROptimizer.h"

namespace MIR {

/**
 * @brief 机器级基本块合并优化Pass
 *
 * 该Pass通过合并相邻的基本块来减少不必要的跳转指令：
 * - 识别以无条件跳转结尾的基本块
 * - 检查跳转目标是否只有一个前驱
 * - 合并基本块并删除跳转指令
 */
class MachineBlockMerging : public MachineFunctionPass {
public:
    MachineBlockMerging() : MachineFunctionPass("MachineBlockMerging"), blocksMerged(0) {}
    ~MachineBlockMerging() = default;

    /**
     * @brief 打印优化统计信息
     */
    void printStatistics() const override {
        std::cout << "    Blocks merged: " << blocksMerged << std::endl;
    }

    /**
     * @brief 重置统计信息
     */
    void resetStatistics() override {
        blocksMerged = 0;
    }

    /**
     * @brief 在机器函数上运行基本块合并优化
     * @param func 需要优化的机器函数
     * @return 如果函数被修改则返回true，否则返回false
     */
    bool runOnFunction(MachineFunction *func);

private:
    /**
     * @brief 尝试将基本块与其后继合并
     * @param func 机器函数
     * @param block 要检查的基本块
     * @return 如果成功合并则返回true
     */
    bool tryMergeWithSuccessor(MachineFunction* func, MachineBasicBlock* block);

    /**
     * @brief 检查目标基本块是否只有一个前驱
     * @param func 机器函数
     * @param targetBlock 目标基本块
     * @param expectedPred 期望的前驱基本块
     * @return 如果只有一个前驱且是期望的前驱则返回true
     */
    bool hasOnlyOnePredecessor(MachineFunction* func,
                              MachineBasicBlock* targetBlock,
                              MachineBasicBlock* expectedPred);

    /**
     * @brief 检查基本块是否跳转到指定目标
     * @param from 源基本块
     * @param to 目标基本块
     * @return 如果跳转到目标则返回true
     */
    bool jumpsToBlock(MachineBasicBlock* from, MachineBasicBlock* to);

    /**
     * @brief 合并两个基本块
     * @param func 机器函数
     * @param sourceBlock 源基本块
     * @param targetBlock 目标基本块
     * @return 如果成功合并则返回true
     */
    bool mergeBlocks(MachineFunction* func,
                    MachineBasicBlock* sourceBlock,
                    MachineBasicBlock* targetBlock);

    /**
     * @brief 检查操作码是否为条件分支
     * @param opcode 操作码
     * @return 如果是条件分支则返回true
     */
    bool isConditionalBranch(MachineOpcode opcode);

    /**
     * @brief 更新所有跳转到旧目标的指令，让它们跳转到新目标
     * @param func 机器函数
     * @param oldTarget 旧目标基本块
     * @param newTarget 新目标基本块
     */
    void updateJumpsToBlock(MachineFunction* func,
                           MachineBasicBlock* oldTarget,
                           MachineBasicBlock* newTarget);

    /**
     * @brief 检查合并是否可能破坏循环结构
     * @param func 机器函数
     * @param sourceBlock 源基本块
     * @param targetBlock 目标基本块
     * @return 如果可能破坏循环结构则返回true
     */
    bool mightBreakLoopStructure(MachineFunction* func,
                                MachineBasicBlock* sourceBlock,
                                MachineBasicBlock* targetBlock);

    /**
     * @brief 从函数中删除基本块
     * @param func 机器函数
     * @param blockToRemove 要删除的基本块
     */
    void removeBasicBlock(MachineFunction* func, MachineBasicBlock* blockToRemove);

private:
    // 统计信息
    mutable int blocksMerged;  ///< 合并的基本块数量
};

} // namespace MIR

#endif // MIR_MACHINE_BLOCK_MERGING_H
