/**
 * @file MachinePeephole.cpp
 * @brief 该文件实现了机器级窥孔优化，通过局部指令序列替换提高代码质量
 */

#include "passes/MachinePeephole.h"
#include "Debug.h"
#include <iostream>

namespace MIR {

bool MachinePeephole::runOnBasicBlock(MachineBasicBlock* block) {
    if (!block) {
        return false;
    }
    
    
    // 输出基本块中的指令信息，帮助调试
    
    for (size_t i = 0; i < block->getInstructionCount(); ++i) {
        auto* instr = block->getInstructions()[i].get();
    }
    
    // 只应用有效的窥孔优化
    bool changed = optimizeTrivialArithmetic(block);
    
    return changed;
}

bool MachinePeephole::optimizeTrivialArithmetic(MachineBasicBlock* block) {
    bool changed = false;
    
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
                
                // 替换原指令
                block->removeInstruction(i);
                block->insertInstruction(i, std::move(moveInstr));
                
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
                
                // 替换原指令
                block->removeInstruction(i);
                block->insertInstruction(i, std::move(moveInstr));
                
                trivialArithmeticOptimized++;
                changed = true;
                
            }
        }
    }
    
    return changed;
}

void MachinePeephole::printStatistics() const {
    std::cout << "  MachinePeephole Statistics:" << std::endl;
    std::cout << "    Trivial arithmetic optimized: " << trivialArithmeticOptimized << std::endl;
}

void MachinePeephole::resetStatistics() {
    trivialArithmeticOptimized = 0;
}

} // namespace MIR
