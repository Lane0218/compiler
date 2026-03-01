/**
 * @file MachineConstantFolding.cpp
 * @brief 该文件实现了机器级常量折叠优化，将涉及常量的计算在编译时完成，减少运行时计算量
 */

#include "passes/MachineConstantFolding.h"
#include "Debug.h"
#include <iostream>
#include <limits>

namespace MIR {

bool MachineConstantFolding::runOnFunction(MachineFunction* func) {
    if (!func) {
        return false;
    }

    bool changed = false;

    // 对每个基本块进行常量折叠
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();
        if (foldConstants(block)) {
            changed = true;
        }
    }

    return changed;
}

bool MachineConstantFolding::foldConstants(MachineBasicBlock* block) {
    if (!block) {
        return false;
    }

    bool changed = false;
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;

    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        if (auto foldedInstr = tryFoldInstruction(instr)) {
            replacements.emplace_back(i, std::move(foldedInstr));
            constantsFolded++;
            changed = true;
        }
    }

    // 执行替换
    for (auto it = replacements.rbegin(); it != replacements.rend(); ++it) {
        size_t index = it->first;
        block->removeInstruction(index);
        block->insertInstruction(index, std::move(it->second));
    }

    return changed;
}

std::unique_ptr<MachineInstruction> MachineConstantFolding::tryFoldInstruction(const MachineInstruction* instr) {
    if (!instr || instr->getNumOperands() < 3) {
        return nullptr;
    }

    // 检查是否是两个立即数的运算
    if (!instr->getOperand(1).isImmediate() || !instr->getOperand(2).isImmediate()) {
        return nullptr;
    }

    int64_t val1 = instr->getOperand(1).getImmediate();
    int64_t val2 = instr->getOperand(2).getImmediate();
    int64_t result = 0;
    bool canFold = false;

    switch (instr->getOpcode()) {
        case MachineOpcode::ADD:
            if (!willOverflow(val1, val2, true)) {
                result = val1 + val2;
                canFold = true;
            }
            break;

        case MachineOpcode::SUB:
            if (!willOverflow(val1, -val2, true)) {
                result = val1 - val2;
                canFold = true;
            }
            break;

        case MachineOpcode::MUL:
            if (!willOverflow(val1, val2, false)) {
                result = val1 * val2;
                canFold = true;
            }
            break;

        case MachineOpcode::DIV:
            if (val2 != 0) {
                result = val1 / val2;
                canFold = true;
            }
            break;

        case MachineOpcode::MOD:
            if (val2 != 0) {
                result = val1 % val2;
                canFold = true;
            }
            break;

        case MachineOpcode::AND:
            result = val1 & val2;
            canFold = true;
            break;

        case MachineOpcode::OR:
            result = val1 | val2;
            canFold = true;
            break;

        case MachineOpcode::XOR:
            result = val1 ^ val2;
            canFold = true;
            break;

        case MachineOpcode::SHL:
            if (val2 >= 0 && val2 < 64) {
                result = val1 << val2;
                canFold = true;
            }
            break;

        case MachineOpcode::SHR:
        case MachineOpcode::SAR:
            if (val2 >= 0 && val2 < 64) {
                result = val1 >> val2;
                canFold = true;
            }
            break;

        default:
            return nullptr;
    }

    if (!canFold) {
        return nullptr;
    }

    // 创建MOVE指令替换原指令
    auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
    moveInstr->addOperand(instr->getOperand(0)); // 目标寄存器
    moveInstr->addOperand(MachineOperand::createImmediate(result)); // 计算结果

    return moveInstr;
}

bool MachineConstantFolding::willOverflow(int64_t a, int64_t b, bool isAddition) const {
    if (isAddition) {
        // 检查加法溢出
        if (b > 0 && a > std::numeric_limits<int64_t>::max() - b) {
            return true;
        }
        if (b < 0 && a < std::numeric_limits<int64_t>::min() - b) {
            return true;
        }
    } else {
        // 检查乘法溢出（简化检查）
        if (a != 0 && std::abs(b) > std::numeric_limits<int64_t>::max() / std::abs(a)) {
            return true;
        }
    }
    return false;
}

} // namespace MIR
