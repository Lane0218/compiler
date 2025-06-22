#include "ir/passes/IRUtils.h"
#include <iostream>

namespace IRpass {

// 删除指令的安全实现
void removeInstruction(sysy::Instruction* inst) {
    if (!inst) {
        std::cout << "[WARNING] removeInstruction: null instruction" << std::endl;
        return;
    }
    
    std::cout << "[DEBUG] Removing instruction: " << inst;
    if (inst->hasName()) {
        std::cout << " (" << inst->getName() << ")";
    }
    std::cout << std::endl;
    
    try {
        // 1. 先处理该指令的所有使用（如果有的话）
        // 注意：通常删除指令前应该已经调用了 replaceAllUsesWith
        if (!inst->getUses().empty()) {
            std::cout << "[WARNING] removeInstruction: instruction still has " 
                      << inst->getUses().size() << " uses!" << std::endl;
            // 可以选择抛出异常或继续执行
        }
        
        // 2. 清理该指令对其操作数的引用
        // 使用 User::removeOperand 来正确清理 use 关系
        for (int i = inst->getNumOperands() - 1; i >= 0; --i) {
            inst->removeOperand(i);
        }
        
        // 3. 从基本块的指令列表中删除
        if (auto block = inst->getParent()) {
            auto& instList = block->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == inst) {
                    instList.erase(it);
                    std::cout << "[DEBUG] Instruction successfully removed from block" << std::endl;
                    return;
                }
            }
            std::cout << "[ERROR] removeInstruction: instruction not found in block" << std::endl;
        } else {
            std::cout << "[ERROR] removeInstruction: instruction has no parent block" << std::endl;
        }
        
    } catch (const std::exception& e) {
        std::cout << "[ERROR] removeInstruction: exception: " << e.what() << std::endl;
    } catch (...) {
        std::cout << "[ERROR] removeInstruction: unknown exception" << std::endl;
    }
}

} // namespace IRpass
