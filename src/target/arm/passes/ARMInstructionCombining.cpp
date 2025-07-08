/**
 * @file ARMInstructionCombining.cpp
 * @brief ARM指令合并优化Pass实现
 * 
 * 本文件实现了ARM指令合并优化Pass，用于合并可以简化的ARM指令序列，
 * 以产生更高效的代码。该Pass寻找可以用更少或更高效指令替换的指令模式。
 */

#include "passes/ARMInstructionCombining.h"
#include "ARMInstruction.h"
#include "Debug.h"
#include <vector>

namespace Target {
namespace ARM {

bool ARMInstructionCombining::runOnFunction(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMInstructionCombining: 无效的函数");
        return false;
    }
    
    Utils::Debug::info("ARMInstructionCombining: 开始优化函数 " + func->getName());
    
    bool changed = false;
    
    // 对每个基本块尝试合并指令
    for (auto& bb : func->getBasicBlocks()) {
        if (combineInstructions(bb.get())) {
            changed = true;
        }
    }
    
    if (changed) {
        Utils::Debug::info("ARMInstructionCombining: 函数 " + func->getName() + " 中的指令已合并优化");
    } else {
        Utils::Debug::info("ARMInstructionCombining: 函数 " + func->getName() + " 中未发现可合并的指令序列");
    }
    
    return changed;
}

bool ARMInstructionCombining::combineInstructions(ARMBasicBlock* bb) {
    if (!bb) {
        return false;
    }
    
    Utils::Debug::debug("检查基本块 " + bb->getName() + " 中的指令合并机会");
    Utils::Debug::debug("该基本块包含 " + std::to_string(bb->getInstructions().size()) + " 条指令");
    
    bool changed = false;
    
    // 由于我们可能会修改指令列表，我们需要使用索引而不是迭代器
    // 因为迭代器在修改列表时可能会失效
    for (size_t i = 0; i < bb->getInstructions().size() - 1; i++) {
        auto& inst1 = bb->getInstructions()[i];
        auto armInst1 = static_cast<ARMInstruction*>(inst1.get());
        
        // 检查是否已经到达基本块末尾
        if (i + 1 >= bb->getInstructions().size()) {
            break;
        }
        
        auto& inst2 = bb->getInstructions()[i + 1];
        auto armInst2 = static_cast<ARMInstruction*>(inst2.get());
        
        Utils::Debug::verbose("检查指令 " + std::to_string(i) + " 和 " + 
                            std::to_string(i + 1) + " 是否可合并");
        
        // 尝试合并MOV指令
        std::unique_ptr<ARMInstruction> combined = tryCombinemovInstructions(armInst1, armInst2);
        
        if (!combined) {
            // 如果MOV指令合并失败，尝试合并内存指令
            combined = tryCombineMemoryInstructions(armInst1, armInst2);
        }
        
        if (combined) {
            // 合并成功，用新指令替换两条原指令
            Utils::Debug::debug("ARMInstructionCombining: 在基本块 " + bb->getName() + 
                              " 中合并指令 " + std::to_string(i) + " 和 " + 
                              std::to_string(i + 1));
            
            bb->removeInstruction(i + 1); // 先删除第二条指令
            bb->removeInstruction(i);      // 再删除第一条指令
            bb->insertInstruction(i, std::move(combined)); // 在相同位置插入合并后的指令
            
            changed = true;
            
            // 由于我们已经处理了索引i的指令，需要回退i以再次检查新插入的指令
            i--;
        }
    }
    
    if (changed) {
        Utils::Debug::debug("基本块 " + bb->getName() + " 中有指令被合并");
    } else {
        Utils::Debug::debug("基本块 " + bb->getName() + " 中没有找到可合并的指令");
    }
    
    return changed;
}

std::unique_ptr<ARMInstruction> ARMInstructionCombining::tryCombinemovInstructions(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 检查两条指令是否都是MOV指令
    if (inst1->getType() != ARMInstrType::MOV || inst2->getType() != ARMInstrType::MOV) {
        return nullptr;
    }
    
    // 添加更多调试输出，查看指令的实际状态
    Utils::Debug::verbose("检查两条MOV指令是否可合并: ");
    Utils::Debug::verbose("  指令1: MOV 类型");
    Utils::Debug::verbose("  指令2: MOV 类型");
    
    // 检查是否有足够的操作数
    if (inst1->getNumOperands() < 2 || inst2->getNumOperands() < 2) {
        Utils::Debug::verbose("  操作数数量不足，无法合并");
        return nullptr;
    }
    
    const auto& inst1Dst = inst1->getOperand(0);
    const auto& inst1Src = inst1->getOperand(1);
    const auto& inst2Dst = inst2->getOperand(0);
    const auto& inst2Src = inst2->getOperand(1);
    
    Utils::Debug::verbose("  指令1目标: " + std::to_string(inst1Dst.getValue()) + 
                         (inst1Dst.isRegister() ? " (寄存器)" : " (非寄存器)"));
    Utils::Debug::verbose("  指令1源: " + std::to_string(inst1Src.getValue()) + 
                         (inst1Src.isRegister() ? " (寄存器)" : " (非寄存器)"));
    Utils::Debug::verbose("  指令2目标: " + std::to_string(inst2Dst.getValue()) + 
                         (inst2Dst.isRegister() ? " (寄存器)" : " (非寄存器)"));
    Utils::Debug::verbose("  指令2源: " + std::to_string(inst2Src.getValue()) + 
                         (inst2Src.isRegister() ? " (寄存器)" : " (非寄存器)"));
    
    // 检查模式：MOV X, Y; MOV Y, Z -> MOV X, Z
    if (inst2Src.isRegister() && inst1Dst.isRegister() &&
        inst2Dst.isRegister() && inst1Src.isRegister() &&
        inst2Dst.getValue() == inst1Src.getValue()) {
        
        Utils::Debug::info("找到可合并的MOV指令序列: MOV X, Y; MOV Y, Z -> MOV X, Z");
        Utils::Debug::info("  X=" + std::to_string(inst1Dst.getValue()) + 
                          ", Y=" + std::to_string(inst1Src.getValue()) + 
                          ", Z=" + std::to_string(inst2Src.getValue()));
        
        // 创建新的MOV指令：MOV X, Z
        auto newInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
        newInst->addOperand(inst1Dst); // 目标寄存器X
        newInst->addOperand(inst2Src); // 源寄存器Z
        
        Utils::Debug::debug("ARMInstructionCombining: 合并MOV指令序列");
        return newInst;
    }
    
    // 添加另一种常见的MOV合并模式：MOV X, Z; MOV Y, X -> MOV Y, Z
    if (inst2Src.isRegister() && inst1Dst.isRegister() &&
        inst2Dst.isRegister() && inst1Src.isRegister() &&
        inst2Src.getValue() == inst1Dst.getValue()) {
        
        Utils::Debug::info("找到可合并的MOV指令序列: MOV X, Z; MOV Y, X -> MOV Y, Z");
        Utils::Debug::info("  X=" + std::to_string(inst1Dst.getValue()) + 
                          ", Y=" + std::to_string(inst2Dst.getValue()) + 
                          ", Z=" + std::to_string(inst1Src.getValue()));
        
        // 创建新的MOV指令：MOV Y, Z
        auto newInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
        newInst->addOperand(inst2Dst); // 目标寄存器Y
        newInst->addOperand(inst1Src); // 源寄存器Z
        
        Utils::Debug::debug("ARMInstructionCombining: 合并MOV指令序列 (模式2)");
        return newInst;
    }
    
    Utils::Debug::verbose("  MOV指令不符合合并条件");
    return nullptr;
}

std::unique_ptr<ARMInstruction> ARMInstructionCombining::tryCombineMemoryInstructions(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 检查是否为连续的LDR/STR指令
    if ((inst1->getType() == ARMInstrType::LDR && inst2->getType() == ARMInstrType::LDR) ||
        (inst1->getType() == ARMInstrType::STR && inst2->getType() == ARMInstrType::STR)) {
        
        // 检查是否有足够的操作数
        if (inst1->getNumOperands() < 2 || inst2->getNumOperands() < 2) {
            return nullptr;
        }
        
        const auto& inst1Reg = inst1->getOperand(0);
        const auto& inst1Mem = inst1->getOperand(1);
        const auto& inst2Reg = inst2->getOperand(0);
        const auto& inst2Mem = inst2->getOperand(1);
        
        // 检查是否访问连续的内存位置
        if (inst1Mem.isMemory() && inst2Mem.isMemory() &&
            inst1Mem.getValue() == inst2Mem.getValue()) {
            
            // 如果是访问连续的内存位置的32位寄存器（相差4字节）
            if (abs(inst1Mem.getOffset() - inst2Mem.getOffset()) == 4) {
                // 创建LDP或STP指令
                ARMInstrType newType = (inst1->getType() == ARMInstrType::LDR) ? 
                                       ARMInstrType::LDP : ARMInstrType::STP;
                
                auto newInst = std::make_unique<ARMInstruction>(newType);
                
                // 确定顺序（根据偏移量）
                if (inst1Mem.getOffset() < inst2Mem.getOffset()) {
                    newInst->addOperand(inst1Reg);
                    newInst->addOperand(inst2Reg);
                } else {
                    newInst->addOperand(inst2Reg);
                    newInst->addOperand(inst1Reg);
                }
                
                // 使用较小的偏移量
                int baseOffset = std::min(inst1Mem.getOffset(), inst2Mem.getOffset());
                newInst->addOperand(ARMOperand::createMemory(inst1Mem.getValue(), baseOffset));
                
                Utils::Debug::debug("ARMInstructionCombining: 合并LDR/STR指令为LDP/STP");
                return newInst;
            }
        }
    }
    
    return nullptr;
}

} // namespace ARM
} // namespace Target 