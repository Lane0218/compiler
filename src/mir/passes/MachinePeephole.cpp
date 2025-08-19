#include "passes/MachinePeephole.h"
#include "Debug.h"
#include <iostream>

namespace MIR {

bool MachinePeephole::runOnBasicBlock(MachineBasicBlock* block) {
    if (!block) {
        return false;
    }

    bool changed = false;

    // 应用多种窥孔优化，按优化效果排序
    changed |= optimizeTrivialArithmetic(block);
    changed |= optimizeStrengthReduction(block);
    changed |= optimizeArithmeticChains(block);

    return changed;
}

bool MachinePeephole::optimizeTrivialArithmetic(MachineBasicBlock* block) {
    bool changed = false;

    // 收集需要替换的指令，避免在遍历时修改
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;

    // 遍历基本块中的所有指令
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        // 检查是否是加法指令
        if (instr->getOpcode() == MachineOpcode::ADD &&
            instr->getNumOperands() >= 3) {

            // 检查第三个操作数是否为0的立即数
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 0) {

                // 创建新的移动指令
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                moveInstr->addOperand(instr->getOperand(1)); // 源寄存器

                replacements.emplace_back(i, std::move(moveInstr));
                trivialArithmeticOptimized++;
                changed = true;
            }
        }
        // 检查是否是乘法指令
        else if (instr->getOpcode() == MachineOpcode::MUL &&
                 instr->getNumOperands() >= 3) {

            // 检查第三个操作数是否为1的立即数
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 1) {

                // 创建新的移动指令
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                moveInstr->addOperand(instr->getOperand(1)); // 源寄存器

                replacements.emplace_back(i, std::move(moveInstr));
                trivialArithmeticOptimized++;
                changed = true;
            }
        }
    }

    // 执行替换（从后往前，避免索引问题）
    for (auto it = replacements.rbegin(); it != replacements.rend(); ++it) {
        size_t index = it->first;
        block->removeInstruction(index);
        block->insertInstruction(index, std::move(it->second));
    }

    return changed;
}

bool MachinePeephole::optimizeStrengthReduction(MachineBasicBlock* block) {
    bool changed = false;

    // 收集需要替换的指令，避免在遍历时修改
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;

    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();

        // 优化乘法为移位操作
        if (instr->getOpcode() == MachineOpcode::MUL &&
            instr->getNumOperands() >= 3) {

            // 检查是否乘以2的幂
            if (instr->getOperand(2).isImmediate()) {
                int64_t value = instr->getOperand(2).getImmediate();
                if (isPowerOfTwo(value) && value > 1) {
                    // 创建左移指令 (在MIR层面，我们用ADD来模拟移位)
                    // value = 2^n, 所以 x * value = x << n
                    int shiftAmount = getLog2(value);

                    // 对于小的移位，我们可以用连续的ADD来优化
                    if (shiftAmount == 1) {
                        // x * 2 = x + x
                        auto addInstr = std::make_unique<MachineInstruction>(MachineOpcode::ADD);
                        addInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                        addInstr->addOperand(instr->getOperand(1)); // 源寄存器
                        addInstr->addOperand(instr->getOperand(1)); // 同一个源寄存器

                        replacements.emplace_back(i, std::move(addInstr));
                        strengthReductionOptimized++;
                        changed = true;
                    }
                    // 对于较大的移位，使用左移指令
                    else if (shiftAmount >= 2 && shiftAmount <= 31) {
                        // x * 2^n = x << n
                        auto shlInstr = std::make_unique<MachineInstruction>(MachineOpcode::SHL);
                        shlInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                        shlInstr->addOperand(instr->getOperand(1)); // 源寄存器
                        shlInstr->addOperand(MachineOperand::createImmediate(shiftAmount)); // 移位量

                        replacements.emplace_back(i, std::move(shlInstr));
                        strengthReductionOptimized++;
                        changed = true;
                    }
                }
            }
        }

        // 优化除法为右移操作
        else if (instr->getOpcode() == MachineOpcode::DIV &&
                 instr->getNumOperands() >= 3) {

            if (instr->getOperand(2).isImmediate()) {
                int64_t value = instr->getOperand(2).getImmediate();
                if (isPowerOfTwo(value) && value > 1) {
                    // x / 2^n = x >> n (算术右移)
                    int shiftAmount = getLog2(value);

                    if (shiftAmount >= 1 && shiftAmount <= 31) {
                        auto sarInstr = std::make_unique<MachineInstruction>(MachineOpcode::SAR);
                        sarInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                        sarInstr->addOperand(instr->getOperand(1)); // 源寄存器
                        sarInstr->addOperand(MachineOperand::createImmediate(shiftAmount)); // 移位量

                        replacements.emplace_back(i, std::move(sarInstr));
                        strengthReductionOptimized++;
                        changed = true;
                    }
                }
            }
        }
    }

    // 执行替换（从后往前，避免索引问题）
    for (auto it = replacements.rbegin(); it != replacements.rend(); ++it) {
        size_t index = it->first;
        block->removeInstruction(index);
        block->insertInstruction(index, std::move(it->second));
    }

    return changed;
}

bool MachinePeephole::optimizeArithmeticChains(MachineBasicBlock* block) {
    bool changed = false;

    // 查找可以合并的算术运算链
    // 使用while循环，因为我们可能会删除指令
    size_t i = 0;
    while (i < block->getInstructionCount() - 1) {
        auto* instr1 = block->getInstructions()[i].get();
        auto* instr2 = block->getInstructions()[i + 1].get();

        // 查找 ADD Rx, Ry, #imm1; ADD Rx, Rx, #imm2 模式
        if (instr1->getOpcode() == MachineOpcode::ADD &&
            instr2->getOpcode() == MachineOpcode::ADD &&
            instr1->getNumOperands() >= 3 &&
            instr2->getNumOperands() >= 3) {

            // 检查是否可以合并立即数
            if (instr1->getOperand(2).isImmediate() &&
                instr2->getOperand(2).isImmediate() &&
                instr1->getOperand(0).isRegister() &&
                instr2->getOperand(0).isRegister() &&
                instr2->getOperand(1).isRegister() &&
                instr1->getOperand(0).getRegister() == instr2->getOperand(1).getRegister()) {

                int64_t imm1 = instr1->getOperand(2).getImmediate();
                int64_t imm2 = instr2->getOperand(2).getImmediate();
                int64_t combinedImm = imm1 + imm2;

                // 检查合并后的立即数是否在有效范围内
                if (combinedImm >= -4096 && combinedImm <= 4095) {
                    // 修改第一条指令的立即数
                    instr1->setOperand(2, MachineOperand::createImmediate(combinedImm));

                    // 删除第二条指令
                    block->removeInstruction(i + 1);

                    arithmeticChainOptimized++;
                    changed = true;

                    // 不增加i，因为我们删除了一条指令，需要重新检查当前位置
                    continue;
                }
            }
        }

        // 只有在没有进行优化时才增加i
        ++i;
    }

    return changed;
}

// 辅助方法实现
bool MachinePeephole::isPowerOfTwo(int64_t value) const {
    return value > 0 && (value & (value - 1)) == 0;
}

int MachinePeephole::getLog2(int64_t value) const {
    int log = 0;
    while (value > 1) {
        value >>= 1;
        log++;
    }
    return log;
}

bool MachinePeephole::isRedundantMove(const MachineInstruction* instr) const {
    if (instr->getOpcode() != MachineOpcode::MOVE &&
        instr->getOpcode() != MachineOpcode::COPY) {
        return false;
    }

    if (instr->getNumOperands() < 2) {
        return false;
    }

    // 检查是否是 MOV Rx, Rx
    if (instr->getOperand(0).isRegister() &&
        instr->getOperand(1).isRegister() &&
        instr->getOperand(0).getRegister() == instr->getOperand(1).getRegister()) {
        return true;
    }

    return false;
}

void MachinePeephole::printStatistics() const {
    std::cout << "  MachinePeephole Statistics:" << std::endl;
    std::cout << "    Trivial arithmetic optimized: " << trivialArithmeticOptimized << std::endl;
    std::cout << "    Redundant address calc optimized: " << redundantAddressCalcOptimized << std::endl;
    std::cout << "    Strength reduction optimized: " << strengthReductionOptimized << std::endl;
    std::cout << "    Redundant moves optimized: " << redundantMoveOptimized << std::endl;
    std::cout << "    Arithmetic chains optimized: " << arithmeticChainOptimized << std::endl;
}

void MachinePeephole::resetStatistics() {
    trivialArithmeticOptimized = 0;
    redundantAddressCalcOptimized = 0;
    strengthReductionOptimized = 0;
    redundantMoveOptimized = 0;
    arithmeticChainOptimized = 0;
}

} // namespace MIR
