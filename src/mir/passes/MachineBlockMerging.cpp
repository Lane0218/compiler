/**
 * @file MachineBlockMerging.cpp
 * @brief 该文件实现了机器级基本块合并优化，通过合并相邻基本块减少跳转指令，提高指令缓存利用率
 */

#include "passes/MachineBlockMerging.h"
#include "Debug.h"
#include <iostream>
#include <unordered_set>

namespace MIR {

bool MachineBlockMerging::runOnFunction(MachineFunction *func) {
    if (!func) {
        return false;
    }

    bool changed = false;
    bool madeChanges = true;

    // 重复合并直到没有更多可合并的基本块
    while (madeChanges) {
        madeChanges = false;

        for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
            auto* block = func->getBasicBlocks()[i].get();

            if (tryMergeWithSuccessor(func, block)) {
                madeChanges = true;
                changed = true;
                // 合并后需要重新开始，因为基本块索引可能改变
                break;
            }
        }
    }

    return changed;
}

bool MachineBlockMerging::tryMergeWithSuccessor(MachineFunction* func, MachineBasicBlock* block) {
    if (!block || block->getInstructionCount() == 0) {
        return false;
    }

    // 获取基本块的最后一条指令
    auto* lastInstr = block->getInstructions().back().get();

    // 检查是否以无条件跳转结尾
    if (lastInstr->getOpcode() != MachineOpcode::JUMP) {
        return false;
    }

    // 获取跳转目标
    if (lastInstr->getNumOperands() == 0) {
        return false;
    }

    auto& targetOp = lastInstr->getOperand(0);
    if (targetOp.getType() != OperandType::BasicBlockLabel) {
        return false;
    }

    MachineBasicBlock* targetBlock = targetOp.getBasicBlock();
    if (!targetBlock) {
        return false;
    }

    // 检查目标基本块是否只有当前基本块一个前驱
    if (!hasOnlyOnePredecessor(func, targetBlock, block)) {
        return false;
    }

    // 保守策略：避免合并可能破坏循环结构的基本块
    if (mightBreakLoopStructure(func, block, targetBlock)) {
        return false;
    }

    // 执行合并
    return mergeBlocks(func, block, targetBlock);
}

bool MachineBlockMerging::hasOnlyOnePredecessor(MachineFunction* func,
                                               MachineBasicBlock* targetBlock,
                                               MachineBasicBlock* expectedPred) {
    int predecessorCount = 0;
    MachineBasicBlock* actualPred = nullptr;

    // 遍历所有基本块，查找跳转到目标块的基本块
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();

        if (block == targetBlock) continue;

        // 检查基本块是否跳转到目标块
        if (jumpsToBlock(block, targetBlock)) {
            predecessorCount++;
            actualPred = block;

            if (predecessorCount > 1) {
                return false; // 有多个前驱
            }
        }
    }

    // 检查唯一的前驱是否是期望的前驱
    return predecessorCount == 1 && actualPred == expectedPred;
}

bool MachineBlockMerging::jumpsToBlock(MachineBasicBlock* from, MachineBasicBlock* to) {
    if (!from || !to || from->getInstructionCount() == 0) {
        return false;
    }

    auto* lastInstr = from->getInstructions().back().get();

    // 检查无条件跳转
    if (lastInstr->getOpcode() == MachineOpcode::JUMP) {
        if (lastInstr->getNumOperands() > 0) {
            auto& targetOp = lastInstr->getOperand(0);
            if (targetOp.getType() == OperandType::BasicBlockLabel) {
                return targetOp.getBasicBlock() == to;
            }
        }
    }

    // 检查条件跳转
    if (isConditionalBranch(lastInstr->getOpcode())) {
        if (lastInstr->getNumOperands() > 0) {
            auto& targetOp = lastInstr->getOperand(lastInstr->getNumOperands() - 1);
            if (targetOp.getType() == OperandType::BasicBlockLabel) {
                return targetOp.getBasicBlock() == to;
            }
        }
    }

    return false;
}

bool MachineBlockMerging::mergeBlocks(MachineFunction* func,
                                    MachineBasicBlock* sourceBlock,
                                    MachineBasicBlock* targetBlock) {
    if (!sourceBlock || !targetBlock) {
        return false;
    }

    // 删除源基本块的最后一条跳转指令
    if (sourceBlock->getInstructionCount() > 0) {
        sourceBlock->removeInstruction(sourceBlock->getInstructionCount() - 1);
    }

    // 将目标基本块的所有指令移动到源基本块
    // 由于removeInstruction不返回指令，我们需要先获取指令再删除
    auto& targetInstructions = targetBlock->getInstructions();
    while (!targetInstructions.empty()) {
        // 移动第一条指令到源基本块
        auto instr = std::move(targetInstructions[0]);
        targetBlock->removeInstruction(0);
        sourceBlock->addInstruction(std::move(instr));
    }

    // 更新所有跳转到目标基本块的指令，让它们跳转到源基本块
    updateJumpsToBlock(func, targetBlock, sourceBlock);

    // 注意：目标基本块现在是空的，但我们暂时不删除它
    // 在更完整的实现中，应该从函数中删除空的基本块

    blocksMerged++;
    return true;
}

bool MachineBlockMerging::isConditionalBranch(MachineOpcode opcode) {
    switch (opcode) {
        case MachineOpcode::BRANCH:
        case MachineOpcode::BRANCH_COND:
        case MachineOpcode::BRANCH_EQ:
        case MachineOpcode::BRANCH_NE:
        case MachineOpcode::BRANCH_LT:
        case MachineOpcode::BRANCH_GT:
        case MachineOpcode::BRANCH_LE:
        case MachineOpcode::BRANCH_GE:
            return true;
        default:
            return false;
    }
}

void MachineBlockMerging::updateJumpsToBlock(MachineFunction* func,
                                           MachineBasicBlock* oldTarget,
                                           MachineBasicBlock* newTarget) {
    // 遍历所有基本块的所有指令，更新跳转目标
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();

        for (size_t j = 0; j < block->getInstructionCount(); ++j) {
            auto* instr = block->getInstructions()[j].get();

            // 检查指令的所有操作数
            for (size_t k = 0; k < instr->getNumOperands(); ++k) {
                auto& op = instr->getOperand(k);
                if (op.getType() == OperandType::BasicBlockLabel &&
                    op.getBasicBlock() == oldTarget) {
                    // 更新跳转目标
                    instr->setOperand(k, MachineOperand::createLabel(newTarget));
                }
            }
        }
    }
}

bool MachineBlockMerging::mightBreakLoopStructure(MachineFunction* func,
                                                MachineBasicBlock* sourceBlock,
                                                MachineBasicBlock* targetBlock) {
    (void)sourceBlock; // 暂时不使用
    // 简单的启发式检查：如果目标基本块有回边（被后面的基本块跳转到），
    // 那么它可能是循环头，合并可能会破坏循环结构

    // 获取目标基本块在函数中的位置
    size_t targetIndex = 0;
    bool foundTarget = false;
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        if (func->getBasicBlocks()[i].get() == targetBlock) {
            targetIndex = i;
            foundTarget = true;
            break;
        }
    }

    if (!foundTarget) return true; // 保守处理

    // 检查是否有来自后面基本块的跳转（回边）
    for (size_t i = targetIndex + 1; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();
        if (jumpsToBlock(block, targetBlock)) {
            // 发现回边，可能是循环结构
            return true;
        }
    }

    return false;
}

void MachineBlockMerging::removeBasicBlock(MachineFunction* func, MachineBasicBlock* blockToRemove) {
    // 暂时不实现基本块删除，因为MachineFunction没有removeBasicBlock方法
    // 在实际应用中，空的基本块会在后续的清理pass中被处理
    (void)func;
    (void)blockToRemove;
}

} // namespace MIR
