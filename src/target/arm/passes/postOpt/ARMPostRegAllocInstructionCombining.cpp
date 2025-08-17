/**
 * @file ARMPostRegAllocInstructionCombining.cpp
 * @brief ARM寄存器分配后指令合并优化Pass实现
 * 
 * 本文件实现了ARM寄存器分配后指令合并优化Pass，专门处理需要准确寄存器
 * 生命周期信息的优化。该Pass在寄存器分配完成后执行，操作物理寄存器。
 */

#include "passes/postOpt/ARMPostRegAllocInstructionCombining.h"
#include "ARMInstruction.h"
#include "Debug.h"
#include <vector>
#include <algorithm>

namespace Target {
namespace ARM {

bool ARMPostRegAllocInstructionCombining::runOnFunction(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMPostRegAllocInstructionCombining: 无效的函数");
        return false;
    }
    
    bool changed = false;
    
    // 对每个基本块尝试合并指令
    for (auto& bb : func->getBasicBlocks()) {
        if (!bb) {
            continue;
        }
        
        // 添加调试信息
        size_t originalInstCount = bb->getInstructions().size();
        
        if (combineInstructions(bb.get())) {
            changed = true;
            
            // 输出优化结果
            size_t newInstCount = bb->getInstructions().size();
            Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 基本块 " + bb->getName() + 
                              " 指令数从 " + std::to_string(originalInstCount) + 
                              " 减少到 " + std::to_string(newInstCount));
        }
    }
    
    if (changed) {
        Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 函数 " + func->getName() + " 已优化");
    }
    
    return changed;
}

bool ARMPostRegAllocInstructionCombining::combineInstructions(ARMBasicBlock* bb) {
    if (!bb) {
        return false;
    }
    
    bool changed = false;
    
    // 添加调试信息
    Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 处理基本块 " + bb->getName() + 
                      "，包含 " + std::to_string(bb->getInstructions().size()) + " 条指令");
    
    // 寄存器分配后可以安全进行的优化
    
    // 1. 移除自我赋值的MOV指令
    if (removeRedundantSelfMoves(bb)) {
        changed = true;
    }
    
    // 2. 优化被其他指令分隔的相关MOV指令
    //if (optimizeNonAdjacentMoves(bb)) {
        //changed = true;
    //}
    
    // 3. 优化栈操作周围的寄存器传输
    if (optimizeRegisterTransferAroundStackOps(bb)) {
        changed = true;
    }

    // 4. 优化ARM寻址模式 (在寄存器分配后进行，因为需要看到最终的物理寄存器)
    //if (optimizeAddressingModes(bb)) {
        //changed = true;
    //}
    /*
    // 5. 相邻指令合并
    bool adjacentChanged = true;
    while (adjacentChanged) {
        adjacentChanged = false;
        
        // 检查相邻指令对
        for (size_t i = 0; i + 1 < bb->getInstructions().size(); i++) {
            auto& inst1 = bb->getInstructions()[i];
            auto& inst2 = bb->getInstructions()[i + 1];
            
            if (!inst1 || !inst2) {
                continue;
            }
            
            auto armInst1 = static_cast<ARMInstruction*>(inst1.get());
            auto armInst2 = static_cast<ARMInstruction*>(inst2.get());
            
            // 尝试合并MOV指令
            std::unique_ptr<ARMInstruction> combined = tryCombinemovInstructions(armInst1, armInst2);
            
            if (!combined) {
                // 如果MOV指令合并失败，尝试合并内存指令
                combined = tryCombineMemoryInstructions(armInst1, armInst2);
            }
            
            if (combined) {
                // 合并成功，用新指令替换两条原指令
                bb->removeInstruction(i + 1); // 先删除第二条指令
                bb->removeInstruction(i);      // 再删除第一条指令
                bb->insertInstruction(i, std::move(combined)); // 在相同位置插入合并后的指令
                
                changed = true;
                adjacentChanged = true;
                break; // 重新开始扫描
            }
        }
    }
    */
    return changed;
}

bool ARMPostRegAllocInstructionCombining::removeRedundantSelfMoves(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().empty()) {
        return false;
    }
    
    bool changed = false;
    std::vector<size_t> toRemove;
    
    // 标识需要移除的指令索引
    for (size_t i = 0; i < bb->getInstructions().size(); i++) {
        auto& inst = bb->getInstructions()[i];
        if (!inst) {
            continue;
        }
        
        auto armInst = static_cast<ARMInstruction*>(inst.get());
        
        // 检查是否是MOV指令
        if (armInst->getType() == ARMInstrType::MOV && armInst->getNumOperands() >= 2) {
            const auto& dst = armInst->getOperand(0);
            const auto& src = armInst->getOperand(1);
            
            // 检查是否是自我赋值 (MOV X, X) - 现在是物理寄存器，可以安全比较
            if (dst.isRegister() && src.isRegister() && dst.getValue() == src.getValue()) {
                toRemove.push_back(i);
                changed = true;
                
                Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 移除冗余的自我赋值MOV " +
                                  std::to_string(dst.getValue()) + " <- " + std::to_string(src.getValue()));
            }
        }
    }
    
    // 从后向前移除指令，以避免索引失效问题
    for (auto it = toRemove.rbegin(); it != toRemove.rend(); ++it) {
        bb->removeInstruction(*it);
    }
    
    if (changed) {
        Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 移除了 " + 
                          std::to_string(toRemove.size()) + " 条冗余的自我赋值MOV指令");
    }
    
    return changed;
}

bool ARMPostRegAllocInstructionCombining::optimizeNonAdjacentMoves(ARMBasicBlock* bb) {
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
                        // 移除第二条MOV指令
                        bb->removeInstruction(j);
                        changed = true;
                        break;
                    }
                }
            }

            // 如果中间指令修改了源寄存器Y的值，则停止搜索
            if (armInst2->modifiesRegister(inst1Src.getValue())) {
                break;
            }
        }
    }

    return changed;
}

bool ARMPostRegAllocInstructionCombining::optimizeRegisterTransferAroundStackOps(ARMBasicBlock* bb) {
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

            // 移除两个MOV指令，只保留栈操作
            bb->removeInstruction(i + 2);
            bb->removeInstruction(i);

            changed = true;
            i--; // 索引已经改变，需要重新检查当前位置
        }
    }

    return changed;
}

std::unique_ptr<ARMInstruction> ARMPostRegAllocInstructionCombining::tryCombinemovInstructions(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 安全检查
    if (!inst1 || !inst2) {
        return nullptr;
    }

    // 检查两条指令是否都是MOV指令
    if (inst1->getType() != ARMInstrType::MOV || inst2->getType() != ARMInstrType::MOV) {
        return nullptr;
    }

    // 检查是否有足够的操作数
    if (inst1->getNumOperands() < 2 || inst2->getNumOperands() < 2) {
        return nullptr;
    }

    const auto& inst1Dst = inst1->getOperand(0);
    const auto& inst1Src = inst1->getOperand(1);
    const auto& inst2Dst = inst2->getOperand(0);
    const auto& inst2Src = inst2->getOperand(1);

    // 确保所有操作数都是寄存器
    if (!inst1Dst.isRegister() || !inst1Src.isRegister() ||
        !inst2Dst.isRegister() || !inst2Src.isRegister()) {
        return nullptr;
    }

    // 检查模式：MOV X, Y; MOV Z, X -> MOV Z, Y (传递性)
    if (inst2Src.getValue() == inst1Dst.getValue()) {

        // 检查是否会生成自我赋值MOV Z, Z，如果是则跳过
        if (inst2Dst.getValue() == inst1Src.getValue()) {
            return nullptr;
        }

        // 创建新的MOV指令：MOV Z, Y
        auto newInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
        newInst->addOperand(inst2Dst); // 目标寄存器Z
        newInst->addOperand(inst1Src); // 源寄存器Y

        Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 合并MOV指令 " +
                          std::to_string(inst1Dst.getValue()) + " <- " + std::to_string(inst1Src.getValue()) +
                          " 和 " + std::to_string(inst2Dst.getValue()) + " <- " + std::to_string(inst2Src.getValue()) +
                          " 为 " + std::to_string(inst2Dst.getValue()) + " <- " + std::to_string(inst1Src.getValue()));

        return newInst;
    }

    return nullptr;
}

std::unique_ptr<ARMInstruction> ARMPostRegAllocInstructionCombining::tryCombineMemoryInstructions(ARMInstruction* inst1, ARMInstruction* inst2) {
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

                return newInst;
            }
        }
    }

    return nullptr;
}

bool ARMPostRegAllocInstructionCombining::optimizeAddressingModes(ARMBasicBlock* bb) {
    if (!bb || bb->getInstructions().empty()) {
        return false;
    }

    bool changed = false;

    // 寻址模式优化：将基址+偏移的计算合并到内存访问指令中
    // 例如：ADD r1, r0, #4; LDR r2, [r1] -> LDR r2, [r0, #4]

    for (size_t i = 0; i + 1 < bb->getInstructions().size(); i++) {
        auto& inst1 = bb->getInstructions()[i];
        auto& inst2 = bb->getInstructions()[i + 1];

        if (!inst1 || !inst2) {
            continue;
        }

        auto* addInst = static_cast<ARMInstruction*>(inst1.get());
        auto* memInst = static_cast<ARMInstruction*>(inst2.get());

        // 检查第一条指令是否为ADD指令
        if (addInst->getType() != ARMInstrType::ADD || addInst->getNumOperands() < 3) {
            continue;
        }

        // 检查第二条指令是否为内存访问指令
        if ((memInst->getType() != ARMInstrType::LDR && memInst->getType() != ARMInstrType::STR) ||
            memInst->getNumOperands() < 2) {
            continue;
        }

        const auto& addDst = addInst->getOperand(0);  // 目标寄存器
        const auto& addSrc1 = addInst->getOperand(1); // 基址寄存器
        const auto& addSrc2 = addInst->getOperand(2); // 偏移量

        const auto& memReg = memInst->getOperand(0);  // 数据寄存器
        const auto& memAddr = memInst->getOperand(1); // 地址操作数

        // 检查ADD的目标寄存器是否被内存指令用作地址
        if (addDst.isRegister() && memAddr.isRegister() &&
            addDst.getValue() == memAddr.getValue()) {

            // 检查偏移量是否为立即数且在ARM寻址模式范围内
            if (addSrc2.isImmediate() &&
                addSrc2.getValue() >= -4095 && addSrc2.getValue() <= 4095) {

                // 检查ADD的目标寄存器在内存指令后是否还被使用
                bool targetUsedLater = false;
                for (size_t j = i + 2; j < bb->getInstructions().size(); j++) {
                    auto& laterInst = bb->getInstructions()[j];
                    auto* armLaterInst = static_cast<ARMInstruction*>(laterInst.get());
                    // 检查后续指令是否使用或修改了ADD的目标寄存器
                    for (size_t k = 0; k < armLaterInst->getNumOperands(); k++) {
                        const auto& operand = armLaterInst->getOperand(k);
                        if (operand.isRegister() && operand.getValue() == addDst.getValue()) {
                            targetUsedLater = true;
                            break;
                        }
                    }
                    if (targetUsedLater) break;
                }

                if (!targetUsedLater) {
                    // 可以安全地合并寻址模式
                    // 创建新的内存指令，使用基址+偏移寻址模式
                    auto newMemInst = std::make_unique<ARMInstruction>(memInst->getType());
                    newMemInst->addOperand(memReg); // 数据寄存器

                    // 创建基址+偏移的内存操作数
                    newMemInst->addOperand(ARMOperand::createMemory(addSrc1.getValue(), addSrc2.getValue()));

                    // 替换两条指令为一条
                    bb->removeInstruction(i + 1); // 先删除内存指令
                    bb->removeInstruction(i);     // 再删除ADD指令
                    bb->insertInstruction(i, std::move(newMemInst)); // 插入新的内存指令

                    changed = true;

                    std::string memType = (memInst->getType() == ARMInstrType::LDR) ? "LDR" : "STR";
                    Utils::Debug::debug("ARMPostRegAllocInstructionCombining: 合并寻址模式 ADD + " + memType +
                                      " -> " + memType + " [r" + std::to_string(addSrc1.getValue()) + ", #" +
                                      std::to_string(addSrc2.getValue()) + "]");

                    // 重新检查当前位置
                    i--;
                }
            }
        }
    }

    return changed;
}

} // namespace ARM
} // namespace Target
