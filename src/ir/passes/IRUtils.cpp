#include "passes/IRUtils.h"
#include <iostream>
#include <string>
#include <unordered_set>

#include "ir/IRBuilder.h"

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

void printCFG(Function* func, std::ostream& os) {
    os << "digraph CFG_" << func->getName() << " {\n";
    std::set<BasicBlock*> visited;
    for (auto& blockPtr : func->getBasicBlockList()) {
        BasicBlock* block = blockPtr.get();
        std::string blockName = block->getName();
        if (blockName.empty()) blockName = "bb" + std::to_string(reinterpret_cast<uintptr_t>(block) & 0xFFF);
        os << "    \"" << blockName << "\";\n";
        for (auto* succ : block->getSuccessors()) {
            std::string succName = succ->getName();
            if (succName.empty()) succName = "bb" + std::to_string(reinterpret_cast<uintptr_t>(succ) & 0xFFF);
            os << "    \"" << blockName << "\" -> \"" << succName << "\";\n";
        }
    }
    os << "}\n";
}

// 新增：统一重命名SSA变量和基本块
void renameSSA(sysy::Function* func) {
    if (!func) return;
    for (auto& bb_ptr : func->getBasicBlocks()) {
        sysy::BasicBlock* bb = bb_ptr.get();
        int instId = 0;
        for (auto& instPtr : bb->getInstructions()) {
            sysy::Instruction* inst = instPtr.get();
            // 只给没有名字的指令命名
            if (!inst->hasName()) {
                inst->setName("v" + std::to_string(instId++));
            }
        }
    }
}

// 新增：批量安全删除指令
void removeDeadInstructions(sysy::Function* func, const std::vector<sysy::Instruction*>& toRemove) {
    if (!func) return;
    std::unordered_set<sysy::Instruction*> toDel(toRemove.begin(), toRemove.end());
    for (auto& bb_ptr : func->getBasicBlocks()) {
        sysy::BasicBlock* bb = bb_ptr.get();
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ) {
            sysy::Instruction* inst = it->get();
            if (toDel.count(inst)) {
                inst->dropAllUses();
                for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                    inst->setOperand(i, nullptr);
                }
                it = instList.erase(it);
            } else {
                ++it;
            }
        }
    }
}

std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* inst) {
    
    if (!inst) return nullptr;

    // Create a temporary block and IRBuilder to clone instructions
    auto tempBlock = std::make_unique<sysy::BasicBlock>("temp");
    sysy::IRBuilder builder(tempBlock.get());
    
    switch (inst->getKind()) {
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kMul:
        case sysy::Value::kDiv:
        case sysy::Value::kRem: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            auto newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kICmpEQ:
        case sysy::Value::kICmpNE:
        case sysy::Value::kICmpLT:
        case sysy::Value::kICmpGT:
        case sysy::Value::kICmpLE:
        case sysy::Value::kICmpGE: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            auto newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kFAdd:
        case sysy::Value::kFSub:
        case sysy::Value::kFMul:
        case sysy::Value::kFDiv:
        case sysy::Value::kFRem: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            auto newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kFCmpEQ:
        case sysy::Value::kFCmpNE:
        case sysy::Value::kFCmpLT:
        case sysy::Value::kFCmpGT:
        case sysy::Value::kFCmpLE:
        case sysy::Value::kFCmpGE: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            auto newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kNeg:
        case sysy::Value::kNot:
        case sysy::Value::kFNeg:
        case sysy::Value::kFtoI:
        case sysy::Value::kIToF:
        case sysy::Value::kZext: {
            sysy::Value* operand = inst->getOperand(0);
            auto newInst = builder.createUnaryInst(inst->getKind(), inst->getType(), operand);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kLoad: {
            sysy::Value* ptr = inst->getOperand(0);
            auto newInst = builder.createLoadInst(ptr);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kStore: {
            sysy::Value* val = inst->getOperand(0);
            sysy::Value* ptr = inst->getOperand(1);
            auto newInst = builder.createStoreInst(val, ptr);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kAlloca: {
            auto newInst = builder.createAllocaInst(inst->getType());
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kGetElementPtr: {
            std::vector<sysy::Value*> indices;
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                indices.push_back(inst->getOperand(i));
            }
            auto newInst = builder.createGetElementPtrInst(inst->getType(), inst->getOperand(0), indices);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        case sysy::Value::kCall: {
            sysy::Function* callee = dynamic_cast<sysy::Function*>(inst->getOperand(0));
            if (!callee) break;
            std::vector<sysy::Value*> args;
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                args.push_back(inst->getOperand(i));
            }
            auto newInst = builder.createCallInst(callee, args);
            tempBlock->getInstructions().pop_back();
            newInst->setParent(nullptr);
            return std::unique_ptr<sysy::Instruction>(newInst);
        }
        default:
            break;
    }
    return nullptr;
}

void cloneInstructions(sysy::BasicBlock* src, sysy::BasicBlock* dst, std::map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!src || !dst) return;
    for (auto& inst : src->getInstructions()) {
        if (inst->isTerminator()) break;
        sysy::Instruction* newInst = nullptr;
        switch (inst->getKind()) {
            case sysy::Value::kAdd:
            case sysy::Value::kSub:
            case sysy::Value::kMul:
            case sysy::Value::kDiv:
            case sysy::Value::kRem: {
                sysy::Value* lhs = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* rhs = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                sysy::IRBuilder builder(dst);
                newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
                break;
            }
            case sysy::Value::kLoad: {
                sysy::Value* ptr = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::IRBuilder builder(dst);
                newInst = builder.createLoadInst(ptr);
                break;
            }
            case sysy::Value::kStore: {
                sysy::Value* val = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* ptr = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                sysy::IRBuilder builder(dst);
                newInst = builder.createStoreInst(val, ptr);
                break;
            }
            default:
                continue;
        }
        if (newInst) {
            dst->getInstructions().push_back(std::unique_ptr<sysy::Instruction>(newInst));
            valueMap[inst.get()] = newInst;
        }
    }
}

} // namespace IRpass
