/**
 * @file RegisterCoalescing.cpp
 * @brief 该文件实现了寄存器合并优化，通过合并具有相关性的虚拟寄存器减少寄存器间的移动指令
 */

#include "passes/RegisterCoalescing.h"
#include "Debug.h"
#include <iostream>
#include <unordered_set>
#include <unordered_map>

namespace MIR {

bool RegisterCoalescing::runOnFunction(MachineFunction* func) {
    if (!func) {
        return false;
    }

    bool changed = false;

    // 对每个基本块进行寄存器合并
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();
        if (coalesceRegisters(block)) {
            changed = true;
        }
    }

    return changed;
}

bool RegisterCoalescing::coalesceRegisters(MachineBasicBlock* block) {
    if (!block) {
        return false;
    }

    bool changed = false;
    std::vector<size_t> toRemove;

    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        // 查找MOVE指令
        if (instr->getOpcode() == MachineOpcode::MOVE &&
            instr->getNumOperands() >= 2 &&
            instr->getOperand(0).isRegister() &&
            instr->getOperand(1).isRegister()) {

            int dstReg = instr->getOperand(0).getRegister();
            int srcReg = instr->getOperand(1).getRegister();

            // 跳过自复制
            if (dstReg == srcReg) {
                toRemove.push_back(i);
                movesEliminated++;
                changed = true;
                continue;
            }

            // 尝试合并寄存器
            if (canCoalesce(srcReg, dstReg, block, i)) {
                if (performCoalescing(block, i, srcReg, dstReg)) {
                    toRemove.push_back(i);
                    movesEliminated++;
                    changed = true;
                }
            }
        }
    }

    // 删除被消除的MOVE指令
    for (auto it = toRemove.rbegin(); it != toRemove.rend(); ++it) {
        block->removeInstruction(*it);
    }

    return changed;
}

bool RegisterCoalescing::canCoalesce(int srcReg, int dstReg, MachineBasicBlock* block, size_t movePos) {
    // 检查源寄存器在MOVE指令之后是否还被使用
    bool srcUsedAfter = false;
    bool dstRedefinedAfter = false;

    for (size_t i = movePos + 1; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        // 检查指令的所有操作数
        for (size_t j = 0; j < instr->getNumOperands(); ++j) {
            auto& op = instr->getOperand(j);
            if (op.isRegister()) {
                int reg = op.getRegister();

                if (reg == srcReg) {
                    if (j == 0 && isDefiningInstruction(instr)) {
                        // 源寄存器被重新定义，可以安全合并
                        break;
                    } else {
                        // 源寄存器被使用
                        srcUsedAfter = true;
                    }
                }

                if (reg == dstReg && j == 0 && isDefiningInstruction(instr)) {
                    // 目标寄存器被重新定义
                    dstRedefinedAfter = true;
                }
            }
        }

        // 如果源寄存器在后面被使用，不能简单删除MOVE
        if (srcUsedAfter) {
            return false;
        }

        // 如果目标寄存器被重新定义，可以安全合并
        if (dstRedefinedAfter) {
            break;
        }
    }

    return true;
}

bool RegisterCoalescing::performCoalescing(MachineBasicBlock* block, size_t movePos, int srcReg, int dstReg) {
    // 将MOVE指令之后所有使用dstReg的地方替换为srcReg
    bool replaced = false;

    for (size_t i = movePos + 1; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        for (size_t j = 0; j < instr->getNumOperands(); ++j) {
            auto& op = instr->getOperand(j);
            if (op.isRegister() && op.getRegister() == dstReg) {
                // 替换为源寄存器
                instr->setOperand(j, MachineOperand::createRegister(srcReg, op.getRegType()));
                replaced = true;
            }
        }

        // 如果遇到重新定义目标寄存器的指令，停止替换
        if (instr->getNumOperands() > 0 &&
            instr->getOperand(0).isRegister() &&
            instr->getOperand(0).getRegister() == dstReg &&
            isDefiningInstruction(instr)) {
            break;
        }
    }

    return replaced;
}

bool RegisterCoalescing::isDefiningInstruction(const MachineInstruction* instr) const {
    if (!instr || instr->getNumOperands() == 0) {
        return false;
    }

    // 大多数指令的第一个操作数是目标寄存器
    switch (instr->getOpcode()) {
        // 这些指令的第一个操作数不是目标寄存器
        case MachineOpcode::STORE:
        case MachineOpcode::CMP_EQ:
        case MachineOpcode::CMP_NE:
        case MachineOpcode::CMP_LT:
        case MachineOpcode::CMP_GT:
        case MachineOpcode::CMP_LE:
        case MachineOpcode::CMP_GE:
        case MachineOpcode::FCMP_EQ:
        case MachineOpcode::FCMP_NE:
        case MachineOpcode::FCMP_LT:
        case MachineOpcode::FCMP_GT:
        case MachineOpcode::FCMP_LE:
        case MachineOpcode::FCMP_GE:
        case MachineOpcode::JUMP:
        case MachineOpcode::BRANCH:
        case MachineOpcode::BRANCH_COND:
        case MachineOpcode::BRANCH_EQ:
        case MachineOpcode::BRANCH_NE:
        case MachineOpcode::BRANCH_LT:
        case MachineOpcode::BRANCH_GT:
        case MachineOpcode::BRANCH_LE:
        case MachineOpcode::BRANCH_GE:
        case MachineOpcode::RETURN:
            return false;
        default:
            return true;
    }
}

} // namespace MIR
