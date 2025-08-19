/**
 * @file DeadMachineInstructionElimination.cpp
 * @brief 该文件实现了机器级死代码删除优化，通过识别和删除不会被执行或结果不会被使用的指令减少代码体积
 */

#include "passes/DeadMachineInstructionElimination.h"
#include "Debug.h"
#include <iostream>
#include <unordered_set>
#include <vector>

namespace MIR {

bool DeadMachineInstructionElimination::runOnFunction(MachineFunction *func) {
    if (!func) {
        return false;
    }

    bool changed = false;

    // 对每个基本块进行死代码消除
    for (size_t i = 0; i < func->getBasicBlockCount(); ++i) {
        auto* block = func->getBasicBlocks()[i].get();
        if (eliminateDeadInstructions(block)) {
            changed = true;
        }
    }

    return changed;
}

bool DeadMachineInstructionElimination::eliminateDeadInstructions(MachineBasicBlock* block) {
    if (!block) {
        return false;
    }

    std::vector<bool> isLive(block->getInstructionCount(), false);
    std::unordered_set<int> liveRegisters;

    // 第一遍：标记所有有副作用的指令为活跃
    markInstructionsWithSideEffects(block, isLive);

    // 第二遍：反向遍历，标记被活跃指令使用的寄存器和指令
    markLiveInstructions(block, isLive, liveRegisters);

    // 第三遍：删除未标记为活跃的指令
    return removeDeadInstructions(block, isLive);
}

void DeadMachineInstructionElimination::markInstructionsWithSideEffects(
    MachineBasicBlock* block, std::vector<bool>& isLive) {

    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        if (hasSideEffects(instr)) {
            isLive[i] = true;
        }
    }
}

void DeadMachineInstructionElimination::markLiveInstructions(
    MachineBasicBlock* block, std::vector<bool>& isLive, std::unordered_set<int>& liveRegisters) {

    // 反向遍历指令
    for (int i = static_cast<int>(block->getInstructionCount()) - 1; i >= 0; --i) {
        auto* instr = block->getInstructions()[i].get();

        if (isLive[i]) {
            // 如果指令是活跃的，标记其使用的寄存器为活跃
            markUsedRegisters(instr, liveRegisters);
        } else {
            // 检查指令是否定义了活跃寄存器
            if (definesLiveRegister(instr, liveRegisters)) {
                isLive[i] = true;
                markUsedRegisters(instr, liveRegisters);
            }
        }
    }
}

bool DeadMachineInstructionElimination::removeDeadInstructions(
    MachineBasicBlock* block, const std::vector<bool>& isLive) {

    bool changed = false;
    std::vector<size_t> toRemove;

    // 收集需要删除的指令索引
    for (size_t i = 0; i < isLive.size(); ++i) {
        if (!isLive[i]) {
            toRemove.push_back(i);
            changed = true;
        }
    }

    // 从后往前删除，避免索引问题
    for (auto it = toRemove.rbegin(); it != toRemove.rend(); ++it) {
        block->removeInstruction(*it);
    }

    return changed;
}

bool DeadMachineInstructionElimination::hasSideEffects(const MachineInstruction* instr) const {
    if (!instr) return false;

    switch (instr->getOpcode()) {
        // 绝对有副作用的指令
        case MachineOpcode::STORE:
        case MachineOpcode::CALL:
        case MachineOpcode::RETURN:
        case MachineOpcode::ALLOCA:
            return true;

        // 控制流指令
        case MachineOpcode::JUMP:
        case MachineOpcode::BRANCH:
        case MachineOpcode::BRANCH_COND:
        case MachineOpcode::BRANCH_EQ:
        case MachineOpcode::BRANCH_NE:
        case MachineOpcode::BRANCH_LT:
        case MachineOpcode::BRANCH_GT:
        case MachineOpcode::BRANCH_LE:
        case MachineOpcode::BRANCH_GE:
            return true;

        // LOAD通常是安全的（除非访问设备寄存器，但在用户代码中很少见）
        case MachineOpcode::LOAD:
            return false;  // 改为false，更激进的优化

        // 比较指令本身没有副作用，只有当后面有条件分支时才有意义
        // 这里我们让死代码分析来决定是否需要保留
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
            return false;  // 改为false，让活跃性分析决定

        default:
            return false;
    }
}

void DeadMachineInstructionElimination::markUsedRegisters(
    const MachineInstruction* instr, std::unordered_set<int>& liveRegisters) const {

    if (!instr) return;

    // 标记指令使用的所有寄存器（除了第一个操作数，它通常是目标寄存器）
    for (size_t i = 1; i < instr->getNumOperands(); ++i) {
        auto& op = instr->getOperand(i);
        if (op.isRegister()) {
            liveRegisters.insert(op.getRegister());
        }
    }

    // 对于某些指令，第一个操作数也可能是源寄存器
    switch (instr->getOpcode()) {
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
            // 这些指令的第一个操作数也是源寄存器
            if (instr->getNumOperands() > 0) {
                auto& op = instr->getOperand(0);
                if (op.isRegister()) {
                    liveRegisters.insert(op.getRegister());
                }
            }
            break;
        default:
            break;
    }
}

bool DeadMachineInstructionElimination::definesLiveRegister(
    const MachineInstruction* instr, const std::unordered_set<int>& liveRegisters) const {

    if (!instr || instr->getNumOperands() == 0) {
        return false;
    }

    // 检查指令是否定义了活跃寄存器
    // 大多数指令的第一个操作数是目标寄存器
    auto& op = instr->getOperand(0);
    if (op.isRegister()) {
        int reg = op.getRegister();

        // 检查这个寄存器是否在活跃寄存器集合中
        if (liveRegisters.find(reg) != liveRegisters.end()) {
            return true;
        }
    }

    return false;
}

} // namespace MIR
