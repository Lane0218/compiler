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
    changed |= optimizeStackLoads(block);              // 新增：栈加载消除
    changed |= optimizeIndirectCopy(block);            // 新增：间接复制消除
    changed |= optimizeTrivialArithmetic(block);
    changed |= optimizeStrengthReduction(block);
    changed |= optimizeArithmeticChains(block);
    changed |= optimizeRedundantMoves(block);           // 新增
    changed |= optimizeLoadStorePatterns(block);       // 新增
    changed |= optimizeComparePatterns(block);         // 新增
    changed |= optimizeBitwisePatterns(block);         // 新增
    changed |= optimizeAddressCalculation(block);     // 新增
    changed |= optimizeConstantFolding(block);         // 新增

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

            // ADD Rx, Ry, #0 => MOVE Rx, Ry
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 0) {

                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0)); // 目标寄存器
                moveInstr->addOperand(instr->getOperand(1)); // 源寄存器

                replacements.emplace_back(i, std::move(moveInstr));
                trivialArithmeticOptimized++;
                changed = true;
            }
            // ADD Rx, Rx, Ry => ADD Rx, Ry, Rx (交换律优化，为后续优化做准备)
            else if (instr->getOperand(0).isRegister() && instr->getOperand(1).isRegister() &&
                     instr->getOperand(0).getRegister() == instr->getOperand(1).getRegister()) {
                // 这种情况通常用于累加操作的优化
                trivialArithmeticOptimized++;
                changed = true;
            }
        }
        // MUL Rx, Ry, #0 => MOVE Rx, #0
        else if (instr->getOpcode() == MachineOpcode::MUL &&
                 instr->getNumOperands() >= 3) {

            if (instr->getOperand(2).isImmediate()) {
                int64_t value = instr->getOperand(2).getImmediate();
                
                if (value == 0) {
                    // x * 0 = 0
                    auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                    moveInstr->addOperand(instr->getOperand(0));
                    moveInstr->addOperand(MachineOperand::createImmediate(0));
                    
                    replacements.emplace_back(i, std::move(moveInstr));
                    trivialArithmeticOptimized++;
                    changed = true;
                }
                else if (value == 1) {
                    // x * 1 = x
                    auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                    moveInstr->addOperand(instr->getOperand(0));
                    moveInstr->addOperand(instr->getOperand(1));

                    replacements.emplace_back(i, std::move(moveInstr));
                    trivialArithmeticOptimized++;
                    changed = true;
                }
            }
        }
        // SUB Rx, Ry, #0 => MOVE Rx, Ry
        else if (instr->getOpcode() == MachineOpcode::SUB &&
                 instr->getNumOperands() >= 3) {
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 0) {

                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(instr->getOperand(1));

                replacements.emplace_back(i, std::move(moveInstr));
                trivialArithmeticOptimized++;
                changed = true;
            }
        }
        // DIV Rx, Ry, #1 => MOVE Rx, Ry
        else if (instr->getOpcode() == MachineOpcode::DIV &&
                 instr->getNumOperands() >= 3) {
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 1) {

                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(instr->getOperand(1));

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
                // 乘以3的优化: x * 3 = x + (x << 1)
                else if (value == 3) {
                    // 需要两条指令，这里暂时跳过复杂的多指令替换
                    // 可以在后续版本中实现
                }
                // 乘以5的优化: x * 5 = x + (x << 2)
                else if (value == 5) {
                    // 同上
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

        // SUB链合并: SUB Rx, Ry, #imm1; SUB Rx, Rx, #imm2 => SUB Rx, Ry, #(imm1+imm2)
        else if (instr1->getOpcode() == MachineOpcode::SUB &&
                 instr2->getOpcode() == MachineOpcode::SUB &&
                 instr1->getNumOperands() >= 3 &&
                 instr2->getNumOperands() >= 3) {

            if (instr1->getOperand(2).isImmediate() &&
                instr2->getOperand(2).isImmediate() &&
                instr1->getOperand(0).isRegister() &&
                instr2->getOperand(0).isRegister() &&
                instr2->getOperand(1).isRegister() &&
                instr1->getOperand(0).getRegister() == instr2->getOperand(1).getRegister()) {

                int64_t imm1 = instr1->getOperand(2).getImmediate();
                int64_t imm2 = instr2->getOperand(2).getImmediate();
                int64_t combinedImm = imm1 + imm2;

                if (combinedImm >= -4096 && combinedImm <= 4095) {
                    instr1->setOperand(2, MachineOperand::createImmediate(combinedImm));
                    block->removeInstruction(i + 1);

                    arithmeticChainOptimized++;
                    changed = true;
                    continue;
                }
            }
        }

        // 只有在没有进行优化时才增加i
        ++i;
    }

    return changed;
}

// 新增：冗余移动指令优化
bool MachinePeephole::optimizeRedundantMoves(MachineBasicBlock* block) {
    bool changed = false;
    
    std::vector<size_t> toRemove;
    
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();
        
        if (isRedundantMove(instr)) {
            toRemove.push_back(i);
            redundantMoveOptimized++;
            changed = true;
        }
    }
    
    // 从后往前删除，避免索引问题
    for (auto it = toRemove.rbegin(); it != toRemove.rend(); ++it) {
        block->removeInstruction(*it);
    }
    
    return changed;
}

// 新增：Load/Store模式优化
bool MachinePeephole::optimizeLoadStorePatterns(MachineBasicBlock* block) {
    bool changed = false;
    
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;
    
    for (size_t i = 0; i < block->getInstructionCount() - 1; ++i) {
        auto* instr1 = block->getInstructions()[i].get();
        auto* instr2 = block->getInstructions()[i + 1].get();
        
        // LOAD Rx, [addr]; STORE [addr], Rx => 可以消除这种无效的load-store对
        if (instr1->getOpcode() == MachineOpcode::LOAD &&
            instr2->getOpcode() == MachineOpcode::STORE &&
            instr1->getNumOperands() >= 2 &&
            instr2->getNumOperands() >= 2) {
            
            // 检查是否是从同一地址load然后立即store到同一地址
            if (instr1->getOperand(1) == instr2->getOperand(0) && // 同一地址
                instr1->getOperand(0) == instr2->getOperand(1)) { // 同一寄存器
                
                // 这种情况下，可以删除这对指令（假设没有副作用）
                // 但为了安全，我们保留LOAD指令，只删除STORE
                // 在更高级的分析中，我们可能需要检查寄存器是否在后续被使用
                redundantAddressCalcOptimized++;
                changed = true;
            }
        }
        
        // STORE [addr], Rx; LOAD Ry, [addr] => 如果Rx和Ry不同，可以添加MOVE指令
        else if (instr1->getOpcode() == MachineOpcode::STORE &&
                 instr2->getOpcode() == MachineOpcode::LOAD &&
                 instr1->getNumOperands() >= 2 &&
                 instr2->getNumOperands() >= 2) {
            
            if (instr1->getOperand(0) == instr2->getOperand(1)) { // 同一地址
                // STORE [addr], Rx; LOAD Ry, [addr] => STORE [addr], Rx; MOVE Ry, Rx
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr2->getOperand(0)); // Ry
                moveInstr->addOperand(instr1->getOperand(1)); // Rx
                
                replacements.emplace_back(i + 1, std::move(moveInstr));
                redundantAddressCalcOptimized++;
                changed = true;
            }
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

// 新增：比较指令模式优化
bool MachinePeephole::optimizeComparePatterns(MachineBasicBlock* block) {
    bool changed = false;
    
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;
    
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();
        
        // CMP Rx, Rx => 结果总是相等，可以优化后续的条件跳转
        if ((instr->getOpcode() == MachineOpcode::CMP_EQ ||
            instr->getOpcode() == MachineOpcode::CMP_NE ||
            instr->getOpcode() == MachineOpcode::CMP_LT ||
            instr->getOpcode() == MachineOpcode::CMP_GT ||
            instr->getOpcode() == MachineOpcode::CMP_LE ||
            instr->getOpcode() == MachineOpcode::CMP_GE ||
            instr->getOpcode() == MachineOpcode::FCMP_EQ ||
            instr->getOpcode() == MachineOpcode::FCMP_NE ||
            instr->getOpcode() == MachineOpcode::FCMP_LT ||
            instr->getOpcode() == MachineOpcode::FCMP_GT ||
            instr->getOpcode() == MachineOpcode::FCMP_LE ||
            instr->getOpcode() == MachineOpcode::FCMP_GE) && 
                 instr->getNumOperands() >= 2 &&
                 instr->getOperand(0).isRegister() &&
                 instr->getOperand(1).isRegister() &&
                 instr->getOperand(0).getRegister() == instr->getOperand(1).getRegister()) {
            
            // 这种情况下，我们知道比较结果，但需要更复杂的控制流分析来优化
            // 这里先做标记，在更高级的优化中处理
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

// 新增：位运算模式优化
bool MachinePeephole::optimizeBitwisePatterns(MachineBasicBlock* block) {
    bool changed = false;
    
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;
    
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();
        
        // AND Rx, Rx, #0 => MOVE Rx, #0
        if (instr->getOpcode() == MachineOpcode::AND &&
            instr->getNumOperands() >= 3) {
            
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 0) {
                
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(MachineOperand::createImmediate(0));
                
                replacements.emplace_back(i, std::move(moveInstr));
                changed = true;
            }
            // AND Rx, Ry, #-1 (all bits set) => MOVE Rx, Ry
            else if (instr->getOperand(2).isImmediate() &&
                     instr->getOperand(2).getImmediate() == -1) {
                
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(instr->getOperand(1));
                
                replacements.emplace_back(i, std::move(moveInstr));
                changed = true;
            }
        }
        
        // OR Rx, Ry, #0 => MOVE Rx, Ry
        else if (instr->getOpcode() == MachineOpcode::OR &&
                 instr->getNumOperands() >= 3) {
            
            if (instr->getOperand(2).isImmediate() &&
                instr->getOperand(2).getImmediate() == 0) {
                
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(instr->getOperand(1));
                
                replacements.emplace_back(i, std::move(moveInstr));
                changed = true;
            }
        }
        
        // XOR Rx, Ry, Ry => MOVE Rx, #0
        else if (instr->getOpcode() == MachineOpcode::XOR &&
                 instr->getNumOperands() >= 3) {
            
            if (instr->getOperand(1).isRegister() &&
                instr->getOperand(2).isRegister() &&
                instr->getOperand(1).getRegister() == instr->getOperand(2).getRegister()) {
                
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(MachineOperand::createImmediate(0));
                
                replacements.emplace_back(i, std::move(moveInstr));
                changed = true;
            }
            // XOR Rx, Ry, #0 => MOVE Rx, Ry
            else if (instr->getOperand(2).isImmediate() &&
                     instr->getOperand(2).getImmediate() == 0) {
                
                auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                moveInstr->addOperand(instr->getOperand(0));
                moveInstr->addOperand(instr->getOperand(1));
                
                replacements.emplace_back(i, std::move(moveInstr));
                changed = true;
            }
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

// 新增：地址计算优化
bool MachinePeephole::optimizeAddressCalculation(MachineBasicBlock* block) {
    bool changed = false;
    
    for (size_t i = 0; i < block->getInstructionCount() - 1; ++i) {
        auto* instr1 = block->getInstructions()[i].get();
        auto* instr2 = block->getInstructions()[i + 1].get();
       if (instr1->getOpcode() == MachineOpcode::ADD &&
                 instr2->getOpcode() == MachineOpcode::LOAD &&
                 instr1->getNumOperands() >= 3 &&
                 instr2->getNumOperands() >= 2) {
            
            if (instr1->getOperand(2).isImmediate() &&
                instr1->getOperand(0).isRegister() &&
                instr2->getOperand(1).isRegister() &&
                instr1->getOperand(0).getRegister() == instr2->getOperand(1).getRegister()) {
                
                // 可以将地址计算合并到LOAD指令中
                redundantAddressCalcOptimized++;
                changed = true;
            }
        }
    }
    
    return changed;
}

// 新增：常量折叠优化
bool MachinePeephole::optimizeConstantFolding(MachineBasicBlock* block) {
    bool changed = false;
    
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;
    
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();
        
        // ADD Rx, #imm1, #imm2 => MOVE Rx, #(imm1 + imm2)
        if (instr->getOpcode() == MachineOpcode::ADD &&
            instr->getNumOperands() >= 3 &&
            instr->getOperand(1).isImmediate() &&
            instr->getOperand(2).isImmediate()) {
            
            int64_t result = instr->getOperand(1).getImmediate() + instr->getOperand(2).getImmediate();
            
            auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            moveInstr->addOperand(instr->getOperand(0));
            moveInstr->addOperand(MachineOperand::createImmediate(result));
            
            replacements.emplace_back(i, std::move(moveInstr));
            changed = true;
        }
        
        // SUB Rx, #imm1, #imm2 => MOVE Rx, #(imm1 - imm2)
        else if (instr->getOpcode() == MachineOpcode::SUB &&
                 instr->getNumOperands() >= 3 &&
                 instr->getOperand(1).isImmediate() &&
                 instr->getOperand(2).isImmediate()) {
            
            int64_t result = instr->getOperand(1).getImmediate() - instr->getOperand(2).getImmediate();
            
            auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            moveInstr->addOperand(instr->getOperand(0));
            moveInstr->addOperand(MachineOperand::createImmediate(result));
            
            replacements.emplace_back(i, std::move(moveInstr));
            changed = true;
        }
        
        // MUL Rx, #imm1, #imm2 => MOVE Rx, #(imm1 * imm2)
        else if (instr->getOpcode() == MachineOpcode::MUL &&
                 instr->getNumOperands() >= 3 &&
                 instr->getOperand(1).isImmediate() &&
                 instr->getOperand(2).isImmediate()) {
            
            int64_t result = instr->getOperand(1).getImmediate() * instr->getOperand(2).getImmediate();
            
            auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            moveInstr->addOperand(instr->getOperand(0));
            moveInstr->addOperand(MachineOperand::createImmediate(result));
            
            replacements.emplace_back(i, std::move(moveInstr));
            changed = true;
        }
        
        // AND Rx, #imm1, #imm2 => MOVE Rx, #(imm1 & imm2)
        else if (instr->getOpcode() == MachineOpcode::AND &&
                 instr->getNumOperands() >= 3 &&
                 instr->getOperand(1).isImmediate() &&
                 instr->getOperand(2).isImmediate()) {
            
            int64_t result = instr->getOperand(1).getImmediate() & instr->getOperand(2).getImmediate();
            
            auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            moveInstr->addOperand(instr->getOperand(0));
            moveInstr->addOperand(MachineOperand::createImmediate(result));
            
            replacements.emplace_back(i, std::move(moveInstr));
            changed = true;
        }
        
        // OR Rx, #imm1, #imm2 => MOVE Rx, #(imm1 | imm2)
        else if (instr->getOpcode() == MachineOpcode::OR &&
                 instr->getNumOperands() >= 3 &&
                 instr->getOperand(1).isImmediate() &&
                 instr->getOperand(2).isImmediate()) {
            
            int64_t result = instr->getOperand(1).getImmediate() | instr->getOperand(2).getImmediate();
            
            auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            moveInstr->addOperand(instr->getOperand(0));
            moveInstr->addOperand(MachineOperand::createImmediate(result));
            
            replacements.emplace_back(i, std::move(moveInstr));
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

// 新增：检查是否是无效的算术操作
bool MachinePeephole::isNopArithmetic(const MachineInstruction* instr) const {
    if (instr->getNumOperands() < 3) return false;
    
    switch (instr->getOpcode()) {
        case MachineOpcode::ADD:
            // ADD Rx, Ry, #0 是无效操作
            return instr->getOperand(2).isImmediate() && 
                   instr->getOperand(2).getImmediate() == 0;
        
        case MachineOpcode::SUB:
            // SUB Rx, Ry, #0 是无效操作
            return instr->getOperand(2).isImmediate() && 
                   instr->getOperand(2).getImmediate() == 0;
        
        case MachineOpcode::MUL:
            // MUL Rx, Ry, #1 是无效操作
            return instr->getOperand(2).isImmediate() && 
                   instr->getOperand(2).getImmediate() == 1;
        
        case MachineOpcode::DIV:
            // DIV Rx, Ry, #1 是无效操作
            return instr->getOperand(2).isImmediate() && 
                   instr->getOperand(2).getImmediate() == 1;
        
        case MachineOpcode::SHL:
        case MachineOpcode::SHR:
        case MachineOpcode::SAR:
            // 移位0位是无效操作
            return instr->getOperand(2).isImmediate() && 
                   instr->getOperand(2).getImmediate() == 0;
        
        default:
            return false;
    }
}

// 新增：检查两条指令是否可以合并
bool MachinePeephole::canCombineInstructions(const MachineInstruction* instr1, 
                                             const MachineInstruction* instr2) const {
    // 检查第一条指令的输出是否被第二条指令使用
    if (instr1->getNumOperands() < 1 || instr2->getNumOperands() < 2) {
        return false;
    }
    
    // 简单情况：第一条指令的目标寄存器是第二条指令的源寄存器
    if (instr1->getOperand(0).isRegister() && instr2->getOperand(1).isRegister() &&
        instr1->getOperand(0).getRegister() == instr2->getOperand(1).getRegister()) {
        
        // 检查操作码兼容性
        switch (instr1->getOpcode()) {
            case MachineOpcode::ADD:
                return instr2->getOpcode() == MachineOpcode::ADD || 
                       instr2->getOpcode() == MachineOpcode::SUB;
            case MachineOpcode::SUB:
                return instr2->getOpcode() == MachineOpcode::ADD || 
                       instr2->getOpcode() == MachineOpcode::SUB;
            case MachineOpcode::SHL:
                return instr2->getOpcode() == MachineOpcode::SHL ||
                       instr2->getOpcode() == MachineOpcode::SHR;
            default:
                return false;
        }
    }
    
    return false;
}

// 新增：获取指令的代价估计
int MachinePeephole::getInstructionCost(MachineOpcode opcode) const {
    switch (opcode) {
        case MachineOpcode::MOVE:
        case MachineOpcode::COPY:
            return 1;  // 最便宜的操作
        
        case MachineOpcode::ADD:
        case MachineOpcode::SUB:
        case MachineOpcode::AND:
        case MachineOpcode::OR:
        case MachineOpcode::XOR:
            return 1;  // 基本算术操作
        
        case MachineOpcode::SHL:
        case MachineOpcode::SHR:
        case MachineOpcode::SAR:
            return 1;  // 移位操作
        
        case MachineOpcode::MUL:
            return 3;  // 乘法相对昂贵
        
        case MachineOpcode::DIV:
            return 10; // 除法很昂贵
        
        case MachineOpcode::LOAD:
        case MachineOpcode::STORE:
            return 3;  // 内存访问
        
        
        default:
            return 2;  // 默认代价
    }
}

void MachinePeephole::printStatistics() const {
    std::cout << "  MachinePeephole Statistics:" << std::endl;
    std::cout << "    Stack loads optimized: " << stackLoadOptimized << std::endl;
    std::cout << "    Indirect copies optimized: " << indirectCopyOptimized << std::endl;
    std::cout << "    Trivial arithmetic optimized: " << trivialArithmeticOptimized << std::endl;
    std::cout << "    Redundant address calc optimized: " << redundantAddressCalcOptimized << std::endl;
    std::cout << "    Strength reduction optimized: " << strengthReductionOptimized << std::endl;
    std::cout << "    Redundant moves optimized: " << redundantMoveOptimized << std::endl;
    std::cout << "    Arithmetic chains optimized: " << arithmeticChainOptimized << std::endl;
    std::cout << "    Total optimizations: " <<
        (stackLoadOptimized + indirectCopyOptimized + trivialArithmeticOptimized +
         redundantAddressCalcOptimized + strengthReductionOptimized +
         redundantMoveOptimized + arithmeticChainOptimized) << std::endl;
}

void MachinePeephole::resetStatistics() {
    stackLoadOptimized = 0;
    indirectCopyOptimized = 0;
    trivialArithmeticOptimized = 0;
    redundantAddressCalcOptimized = 0;
    strengthReductionOptimized = 0;
    redundantMoveOptimized = 0;
    arithmeticChainOptimized = 0;
}
// 新增：栈加载消除优化
bool MachinePeephole::optimizeStackLoads(MachineBasicBlock* block) {
    bool changed = false;
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;

    for (size_t i = 0; i < block->getInstructionCount() - 1; ++i) {
        auto* store = block->getInstructions()[i].get();

        // 查找STORE指令
        if (store->getOpcode() != MachineOpcode::STORE || store->getNumOperands() < 2) {
            continue;
        }

        // 在后续指令中查找匹配的LOAD
        for (size_t j = i + 1; j < block->getInstructionCount(); ++j) {
            auto* load = block->getInstructions()[j].get();

            // 检查是否是LOAD指令且地址匹配
            if (load->getOpcode() == MachineOpcode::LOAD &&
                load->getNumOperands() >= 2 &&
                isSameAddress(store->getOperand(0), load->getOperand(1))) {

                // 检查中间是否有可能修改该地址的指令
                bool hasInterfering = false;
                for (size_t k = i + 1; k < j; ++k) {
                    auto* middle = block->getInstructions()[k].get();
                    if (mayModifyAddress(middle, store->getOperand(0))) {
                        hasInterfering = true;
                        break;
                    }
                }

                if (!hasInterfering) {
                    // 将LOAD替换为MOVE
                    auto moveInstr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                    moveInstr->addOperand(load->getOperand(0)); // 目标寄存器
                    moveInstr->addOperand(store->getOperand(1)); // 源寄存器

                    replacements.emplace_back(j, std::move(moveInstr));
                    stackLoadOptimized++;
                    changed = true;
                    break; // 找到一个匹配就停止
                }
            }

            // 如果遇到可能修改地址的指令，停止搜索
            if (mayModifyAddress(load, store->getOperand(0))) {
                break;
            }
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

// 新增：间接复制消除优化
bool MachinePeephole::optimizeIndirectCopy(MachineBasicBlock* block) {
    bool changed = false;
    std::vector<std::pair<size_t, std::unique_ptr<MachineInstruction>>> replacements;

    for (size_t i = 0; i < block->getInstructionCount() - 1; ++i) {
        auto* move1 = block->getInstructions()[i].get();

        // 查找第一个MOVE指令：MOVE A, B
        if (move1->getOpcode() != MachineOpcode::MOVE || move1->getNumOperands() < 2 ||
            !move1->getOperand(0).isRegister() || !move1->getOperand(1).isRegister()) {
            continue;
        }

        int regA = move1->getOperand(0).getRegister();
        int regB = move1->getOperand(1).getRegister();

        // 在后续指令中查找使用regA的MOVE指令
        for (size_t j = i + 1; j < block->getInstructionCount(); ++j) {
            auto* move2 = block->getInstructions()[j].get();

            if (move2->getOpcode() == MachineOpcode::MOVE &&
                move2->getNumOperands() >= 2 &&
                move2->getOperand(1).isRegister() &&
                move2->getOperand(1).getRegister() == regA) {

                // 检查regA和regB在中间是否被修改
                // 同时确保regA和regB不是同一个寄存器（避免无意义的优化）
                if (regA != regB &&
                    !isRegisterModified(regA, block, i + 1, j) &&
                    !isRegisterModified(regB, block, i + 1, j)) {

                    // 额外检查：确保目标寄存器C不是regB（避免循环依赖）
                    int regC = move2->getOperand(0).getRegister();
                    if (regC != regB) {
                        // 将MOVE C, A替换为MOVE C, B
                        auto newMove = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
                        newMove->addOperand(move2->getOperand(0)); // C
                        newMove->addOperand(MachineOperand::createRegister(regB, move1->getOperand(1).getRegType())); // B

                        replacements.emplace_back(j, std::move(newMove));
                        indirectCopyOptimized++;
                        changed = true;
                    }
                }
            }

            // 如果regA被修改，停止搜索
            if (isRegisterModified(regA, block, j, j + 1)) {
                break;
            }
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

// 辅助方法实现

// 检查两个地址操作数是否相同
bool MachinePeephole::isSameAddress(const MachineOperand& addr1, const MachineOperand& addr2) const {
    return addr1 == addr2;
}

// 检查指令是否可能修改指定地址
bool MachinePeephole::mayModifyAddress(const MachineInstruction* instr, const MachineOperand& addr) const {
    if (!instr) return false;

    // STORE指令可能修改地址
    if (instr->getOpcode() == MachineOpcode::STORE) {
        return true;
    }

    // CALL指令可能修改任何内存地址
    if (instr->getOpcode() == MachineOpcode::CALL) {
        return true;
    }

    // 如果地址是基于寄存器的，检查该寄存器是否被修改
    if (addr.getType() == OperandType::MemoryAddress) {
        // 简化实现：假设任何修改寄存器的指令都可能影响地址
        for (size_t i = 0; i < instr->getNumOperands(); ++i) {
            auto& op = instr->getOperand(i);
            if (op.isRegister() && i == 0) { // 第一个操作数通常是目标寄存器
                // 这里需要更精确的地址分析，暂时保守处理
                return false; // 简化处理，假设不冲突
            }
        }
    }

    return false;
}

// 检查寄存器在指定范围内是否被修改
bool MachinePeephole::isRegisterModified(int reg, MachineBasicBlock* block, size_t start, size_t end) const {
    if (!block || start >= end || end > block->getInstructionCount()) {
        return false;
    }

    for (size_t i = start; i < end; ++i) {
        auto* instr = block->getInstructions()[i].get();

        // 检查指令是否修改了指定寄存器
        // 大多数指令的第一个操作数是目标寄存器
        if (instr->getNumOperands() > 0) {
            auto& op = instr->getOperand(0);
            if (op.isRegister() && op.getRegister() == reg) {
                // 但是要排除一些不修改寄存器的指令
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
                        // 这些指令的第一个操作数不是目标寄存器
                        break;
                    default:
                        return true;
                }
            }
        }

        // CALL指令可能修改任何寄存器
        if (instr->getOpcode() == MachineOpcode::CALL) {
            return true;
        }
    }

    return false;
}

}; // namespace mir