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
    
    // 首先移除自我赋值的MOV指令
    if (removeRedundantSelfMoves(bb)) {
        changed = true;
    }
    
    // 尝试优化被其他指令分隔的相关MOV指令
    if (optimizeNonAdjacentMoves(bb)) {
        changed = true;
    }
    
    // 尝试优化特定模式：MOV X, Y; [栈操作]; MOV Y, X
    if (optimizeRegisterTransferAroundStackOps(bb)) {
        changed = true;
    }
    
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

/**
 * @brief 检测并移除冗余的自我赋值MOV指令
 * 
 * @param bb ARM基本块
 * @return true 如果移除了任何指令
 * @return false 如果没有移除指令
 */
bool ARMInstructionCombining::removeRedundantSelfMoves(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().empty()) {
        return false;
    }
    
    bool changed = false;
    std::vector<size_t> toRemove;
    
    // 标识需要移除的指令索引
    for (size_t i = 0; i < bb->getInstructions().size(); i++) {
        auto& inst = bb->getInstructions()[i];
        auto armInst = static_cast<ARMInstruction*>(inst.get());
        
        // 检查是否是MOV指令
        if (armInst->getType() == ARMInstrType::MOV && armInst->getNumOperands() >= 2) {
            const auto& dst = armInst->getOperand(0);
            const auto& src = armInst->getOperand(1);
            
            // 检查是否是自我赋值 (MOV X, X)
            if (dst.isRegister() && src.isRegister() && dst.getValue() == src.getValue()) {
                Utils::Debug::info("找到冗余的自我赋值指令: MOV X, X");
                Utils::Debug::info("  X=" + std::to_string(dst.getValue()));
                toRemove.push_back(i);
                changed = true;
            }
        }
    }
    
    // 从后向前移除指令，以避免索引失效问题
    for (auto it = toRemove.rbegin(); it != toRemove.rend(); ++it) {
        Utils::Debug::debug("ARMInstructionCombining: 移除冗余的自我赋值指令，索引 " + std::to_string(*it));
        bb->removeInstruction(*it);
    }
    
    if (changed) {
        Utils::Debug::debug("基本块 " + bb->getName() + " 中有冗余的自我赋值指令被移除");
    }
    
    return changed;
}

/**
 * @brief 优化被其他指令分隔的相关MOV指令
 * 
 * 该方法处理模式如：MOV X, Y; [非影响指令]; MOV Y, X
 * 这种模式中，值被临时存入一个寄存器，然后在几条指令后又被移回原始寄存器
 * 
 * @param bb ARM基本块
 * @return true 如果移除了任何指令
 * @return false 如果没有移除指令
 */
bool ARMInstructionCombining::optimizeNonAdjacentMoves(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().size() < 3) {
        return false;
    }
    
    bool changed = false;
    
    // 我们需要找到模式：MOV X, Y; [其他指令]; MOV Y, X
    for (size_t i = 0; i < bb->getInstructions().size(); i++) {
        auto& inst1 = bb->getInstructions()[i];
        auto* armInst1 = static_cast<ARMInstruction*>(inst1.get());
        
        // 检查第一条指令是否为MOV
        if (armInst1->getType() != ARMInstrType::MOV || armInst1->getNumOperands() < 2) {
            continue;
        }
        
        const auto& inst1Dst = armInst1->getOperand(0); // 寄存器X
        const auto& inst1Src = armInst1->getOperand(1); // 寄存器Y
        
        // 确保都是寄存器操作数
        if (!inst1Dst.isRegister() || !inst1Src.isRegister()) {
            continue;
        }
        
        // 查找从当前指令之后到基本块末尾的指令
        for (size_t j = i + 1; j < bb->getInstructions().size(); j++) {
            auto& inst2 = bb->getInstructions()[j];
            auto* armInst2 = static_cast<ARMInstruction*>(inst2.get());
            
            // 检查是否找到了第二条MOV指令
            if (armInst2->getType() == ARMInstrType::MOV && armInst2->getNumOperands() >= 2) {
                const auto& inst2Dst = armInst2->getOperand(0); // 寄存器Y
                const auto& inst2Src = armInst2->getOperand(1); // 寄存器X
                
                // 检查是否匹配模式：MOV X, Y; [其他指令]; MOV Y, X
                if (inst2Dst.isRegister() && inst2Src.isRegister() &&
                    inst2Dst.getValue() == inst1Src.getValue() &&
                    inst2Src.getValue() == inst1Dst.getValue()) {
                    
                    // 检查中间的指令是否修改了这些寄存器
                    bool safeToRemove = true;
                    for (size_t k = i + 1; k < j; k++) {
                        auto& midInst = bb->getInstructions()[k];
                        auto* armMidInst = static_cast<ARMInstruction*>(midInst.get());
                        
                        // 如果中间指令修改了X或Y寄存器，则不安全
                        if (armMidInst->modifiesRegister(inst1Dst.getValue()) ||
                            armMidInst->modifiesRegister(inst1Src.getValue())) {
                            safeToRemove = false;
                            break;
                        }
                    }
                    
                    if (safeToRemove) {
                        Utils::Debug::info("找到冗余的MOV指令对: MOV X, Y; [其他指令]; MOV Y, X");
                        Utils::Debug::info("  X=" + std::to_string(inst1Dst.getValue()) + 
                                         ", Y=" + std::to_string(inst1Src.getValue()));
                        Utils::Debug::info("  指令索引: " + std::to_string(i) + " 和 " + std::to_string(j));
                        
                        // 移除第二条MOV指令
                        bb->removeInstruction(j);
                        changed = true;
                        break;
                    }
                }
            }
            
            // 如果中间指令修改了源寄存器Y的值，则停止搜索
            // 因为这意味着MOV Y, X不再是把X的原始值还原回Y
            if (armInst2->modifiesRegister(inst1Src.getValue())) {
                break;
            }
        }
    }
    
    return changed;
}

/**
 * @brief 优化在栈操作指令周围的寄存器传输
 * 
 * 专门处理这种模式：MOV X, Y; ADD SP, SP, #imm; MOV Y, X
 * 这种模式通常出现在函数返回值处理时，值被临时存储在寄存器中，然后栈调整后又被移回
 * 
 * @param bb ARM基本块
 * @return true 如果优化了任何指令
 * @return false 如果没有优化指令
 */
bool ARMInstructionCombining::optimizeRegisterTransferAroundStackOps(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().size() < 3) {
        return false;
    }
    
    bool changed = false;
    
    // 遍历指令寻找模式
    for (size_t i = 0; i < bb->getInstructions().size() - 2; i++) {
        auto& inst1 = bb->getInstructions()[i];
        auto& inst2 = bb->getInstructions()[i + 1];
        auto& inst3 = bb->getInstructions()[i + 2];
        
        auto* mov1 = static_cast<ARMInstruction*>(inst1.get());
        auto* stackOp = static_cast<ARMInstruction*>(inst2.get());
        auto* mov2 = static_cast<ARMInstruction*>(inst3.get());
        
        // 检查第一条和第三条指令是否为MOV指令
        if (mov1->getType() != ARMInstrType::MOV || mov2->getType() != ARMInstrType::MOV) {
            continue;
        }
        
        // 检查中间指令是否为栈操作
        bool isStackOperation = false;
        if (stackOp->getType() == ARMInstrType::ADD || stackOp->getType() == ARMInstrType::SUB) {
            // 检查是否是栈指针操作
            if (stackOp->getNumOperands() >= 2 && 
                stackOp->getOperand(0).isRegister() && 
                stackOp->getOperand(0).isStackPointer() &&
                stackOp->getOperand(1).isRegister() && 
                stackOp->getOperand(1).isStackPointer()) {
                isStackOperation = true;
            }
        }
        
        if (!isStackOperation) {
            continue;
        }
        
        // 确保操作数足够
        if (mov1->getNumOperands() < 2 || mov2->getNumOperands() < 2) {
            continue;
        }
        
        const auto& mov1Dst = mov1->getOperand(0);
        const auto& mov1Src = mov1->getOperand(1);
        const auto& mov2Dst = mov2->getOperand(0);
        const auto& mov2Src = mov2->getOperand(1);
        
        // 检查是否符合模式：MOV X, Y; [栈操作]; MOV Y, X
        if (mov1Dst.isRegister() && mov1Src.isRegister() &&
            mov2Dst.isRegister() && mov2Src.isRegister() &&
            mov1Dst.getValue() == mov2Src.getValue() &&
            mov1Src.getValue() == mov2Dst.getValue()) {
            
            Utils::Debug::info("找到可优化的寄存器传输与栈操作模式:");
            Utils::Debug::info("  MOV X, Y; [栈操作]; MOV Y, X");
            Utils::Debug::info("  X=" + std::to_string(mov1Dst.getValue()) + 
                              ", Y=" + std::to_string(mov1Src.getValue()));
            
            // 移除两个MOV指令，只保留栈操作
            // 先移除后面的MOV指令，以避免索引失效
            bb->removeInstruction(i + 2);
            bb->removeInstruction(i);
            
            Utils::Debug::debug("ARMInstructionCombining: 移除冗余的寄存器传输指令，只保留栈操作");
            changed = true;
            
            // 索引已经改变，需要重新检查当前位置
            i--;
        }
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
        
        // 检查是否会生成自我赋值MOV X, X，如果是则跳过
        if (inst1Dst.getValue() == inst2Src.getValue()) {
            Utils::Debug::info("检测到合并后会产生自我赋值 MOV X, X，跳过该优化");
            Utils::Debug::info("  X=" + std::to_string(inst1Dst.getValue()));
            return nullptr;
        }
        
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
        
        // 检查是否会生成自我赋值MOV Y, Y，如果是则跳过
        if (inst2Dst.getValue() == inst1Src.getValue()) {
            Utils::Debug::info("检测到合并后会产生自我赋值 MOV Y, Y，跳过该优化");
            Utils::Debug::info("  Y=" + std::to_string(inst2Dst.getValue()));
            return nullptr;
        }
        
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