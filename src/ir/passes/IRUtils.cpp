#include "passes/IRUtils.h"
#include "analysis/LoopAnalysis.h"
#include "Debug.h"
#include <iostream>
#include <string>
#include <unordered_set>
#include <sstream>
#include <algorithm>
#include <set>

#include "IRBuilder.h"

namespace IRpass {

// 辅助函数：获取值的名称或指针地址
static std::string getNameOrPtr(sysy::Value* value) {
    if (!value) return "nullptr";
    std::string name = value->getName();
    if (name.empty()) {
        std::ostringstream oss;
        oss << std::hex << reinterpret_cast<uintptr_t>(value);
        return oss.str();
    }
    return name;
}

// 删除指令的安全实现
void removeInstruction(sysy::Instruction* inst) {
    if (!inst) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[WARNING] removeInstruction: null instruction");
        return;
    }
    
    std::string instName = inst->hasName() ? " (" + inst->getName() + ")" : "";
    
    try {
        // 1. 先处理该指令的所有使用（如果有的话）
        // 注意：通常删除指令前应该已经调用了 replaceAllUsesWith
        if (!inst->getUses().empty()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[WARNING] removeInstruction: instruction still has " +
                           std::to_string(inst->getUses().size()) + " uses!");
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
                    return;
                }
            }
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT, "[ERROR] removeInstruction: instruction not found in block");
        } else {
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT, "[ERROR] removeInstruction: instruction has no parent block");
        }

    } catch (const std::exception& e) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT, "[ERROR] removeInstruction: exception: " + std::string(e.what()));
    } catch (...) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT, "[ERROR] removeInstruction: unknown exception");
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

    // 创建一个临时基本块用于 IRBuilder
    auto tempBlock = std::make_unique<sysy::BasicBlock>("temp");
    sysy::IRBuilder builder(tempBlock.get());
    
    sysy::Instruction* newInst = nullptr;
    
    switch (inst->getKind()) {
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kMul:
        case sysy::Value::kDiv:
        case sysy::Value::kRem: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            break;
        }
        case sysy::Value::kICmpEQ:
        case sysy::Value::kICmpNE:
        case sysy::Value::kICmpLT:
        case sysy::Value::kICmpGT:
        case sysy::Value::kICmpLE:
        case sysy::Value::kICmpGE: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            break;
        }
        case sysy::Value::kFAdd:
        case sysy::Value::kFSub:
        case sysy::Value::kFMul:
        case sysy::Value::kFDiv:
        case sysy::Value::kFRem: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            break;
        }
        case sysy::Value::kFCmpEQ:
        case sysy::Value::kFCmpNE:
        case sysy::Value::kFCmpLT:
        case sysy::Value::kFCmpGT:
        case sysy::Value::kFCmpLE:
        case sysy::Value::kFCmpGE: {
            sysy::Value* lhs = inst->getOperand(0);
            sysy::Value* rhs = inst->getOperand(1);
            newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
            break;
        }
        case sysy::Value::kNeg:
        case sysy::Value::kNot:
        case sysy::Value::kFNeg:
        case sysy::Value::kFtoI:
        case sysy::Value::kIToF:
        case sysy::Value::kZext: {
            sysy::Value* operand = inst->getOperand(0);
            newInst = builder.createUnaryInst(inst->getKind(), inst->getType(), operand);
            break;
        }
        case sysy::Value::kLoad: {
            sysy::Value* ptr = inst->getOperand(0);
            newInst = builder.createLoadInst(ptr);
            break;
        }
        case sysy::Value::kStore: {
            sysy::Value* val = inst->getOperand(0);
            sysy::Value* ptr = inst->getOperand(1);
            newInst = builder.createStoreInst(val, ptr);
            break;
        }
        case sysy::Value::kAlloca: {
            newInst = builder.createAllocaInst(inst->getType());
            break;
        }
        case sysy::Value::kGetElementPtr: {
            std::vector<sysy::Value*> indices;
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                indices.push_back(inst->getOperand(i));
            }
            newInst = builder.createGetElementPtrInst(inst->getType(), inst->getOperand(0), indices);
            break;
        }
        case sysy::Value::kCall: {
            sysy::Function* callee = dynamic_cast<sysy::Function*>(inst->getOperand(0));
            if (!callee) break;
            std::vector<sysy::Value*> args;
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                args.push_back(inst->getOperand(i));
            }
            newInst = builder.createCallInst(callee, args);
            break;
        }
        default:
            break;
    }
    
    if (!newInst) return nullptr;

    // 安全地从临时块中移除指令并设置父块为 nullptr
    auto& instructions = tempBlock->getInstructions();
    if (!instructions.empty()) {
        // 释放unique_ptr的所有权，但不删除对象
        auto lastInst = std::move(instructions.back());
        instructions.pop_back();
        newInst->setParent(nullptr);
        return lastInst;
    }

    return nullptr;
}



// 克隆指令到指定位置
void cloneInstructionsAt(sysy::BasicBlock* src, sysy::BasicBlock* dst,
                         std::list<std::unique_ptr<sysy::Instruction>>::iterator insertPos,
                         std::map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!src || !dst) return;

    // 直接使用目标基本块创建IRBuilder
    // 注意：IRBuilder会将指令添加到基本块的末尾，我们稍后需要重新排列
    sysy::IRBuilder builder(dst);

    // 记录插入前的指令数量，以便稍后重新排列
    size_t originalInstructionCount = dst->getInstructions().size();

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
                newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
                break;
            }
            // 添加浮点运算指令
            case sysy::Value::kFAdd:
            case sysy::Value::kFSub:
            case sysy::Value::kFMul:
            case sysy::Value::kFDiv:
            case sysy::Value::kFRem: {
                sysy::Value* lhs = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* rhs = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
                break;
            }
            // 添加整数比较指令
            case sysy::Value::kICmpEQ:
            case sysy::Value::kICmpNE:
            case sysy::Value::kICmpLT:
            case sysy::Value::kICmpGT:
            case sysy::Value::kICmpLE:
            case sysy::Value::kICmpGE: {
                sysy::Value* lhs = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* rhs = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
                break;
            }
            // 添加浮点比较指令
            case sysy::Value::kFCmpEQ:
            case sysy::Value::kFCmpNE:
            case sysy::Value::kFCmpLT:
            case sysy::Value::kFCmpGT:
            case sysy::Value::kFCmpLE:
            case sysy::Value::kFCmpGE: {
                sysy::Value* lhs = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* rhs = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                newInst = builder.createBinaryInst(inst->getKind(), inst->getType(), lhs, rhs);
                break;
            }
            case sysy::Value::kLoad: {
                sysy::Value* ptr = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createLoadInst(ptr);
                break;
            }
            case sysy::Value::kStore: {
                sysy::Value* val = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                sysy::Value* ptr = valueMap.count(inst->getOperand(1)) ? valueMap[inst->getOperand(1)] : inst->getOperand(1);
                newInst = builder.createStoreInst(val, ptr);
                break;
            }
            case sysy::Value::kCall: {
                // 处理函数调用指令
                sysy::Function* callee = dynamic_cast<sysy::Function*>(inst->getOperand(0));
                if (callee) {
                    std::vector<sysy::Value*> args;
                    for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                        sysy::Value* arg = valueMap.count(inst->getOperand(i)) ? valueMap[inst->getOperand(i)] : inst->getOperand(i);
                        args.push_back(arg);
                    }
                    newInst = builder.createCallInst(callee, args);
                }
                break;
            }
            case sysy::Value::kNeg: {
                // 处理取负指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createNegInst(operand);
                break;
            }
            case sysy::Value::kNot: {
                // 处理逻辑非指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createNotInst(operand);
                break;
            }
            case sysy::Value::kFNeg: {
                // 处理浮点取负指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createFNegInst(operand);
                break;
            }
            case sysy::Value::kFtoI: {
                // 处理浮点转整数指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createFtoIInst(operand);
                break;
            }
            case sysy::Value::kIToF: {
                // 处理整数转浮点指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createItoFInst(operand);
                break;
            }
            case sysy::Value::kZext: {
                // 处理零扩展指令
                sysy::Value* operand = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                newInst = builder.createZextInst(operand, inst->getType());
                break;
            }
            case sysy::Value::kGetElementPtr: {
                // 处理gep指令
                sysy::Value* ptr = valueMap.count(inst->getOperand(0)) ? valueMap[inst->getOperand(0)] : inst->getOperand(0);
                std::vector<sysy::Value*> indices;
                for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                    sysy::Value* index = valueMap.count(inst->getOperand(i)) ? valueMap[inst->getOperand(i)] : inst->getOperand(i);
                    indices.push_back(index);
                }
                newInst = builder.createGetElementPtrInst(inst->getType(), ptr, indices);
                break;
            }
            case sysy::Value::kAlloca: {
                // 处理alloca指令
                auto* allocaInst = dynamic_cast<sysy::AllocaInst*>(inst.get());
                if (allocaInst) {
                    // 获取维度信息
                    std::vector<sysy::Value*> dims;
                    for (size_t i = 0; i < allocaInst->getNumOperands(); ++i) {
                        sysy::Value* dim = valueMap.count(inst->getOperand(i)) ? valueMap[inst->getOperand(i)] : inst->getOperand(i);
                        dims.push_back(dim);
                    }
                    newInst = builder.createAllocaInst(inst->getType(), dims);
                }
                break;
            }
            case sysy::Value::kPhi: {
                // 处理Phi指令
                auto* phiInst = dynamic_cast<sysy::PhiInst*>(inst.get());
                if (phiInst) {
                    auto* newPhiInst = builder.createPhiInst(inst->getType(), inst->getName());

                    // 复制PHI指令的incoming值，但不立即添加incoming
                    // 在循环展开等场景中，incoming block的映射关系需要在外部处理
                    // 这里只创建空的PHI节点，incoming值由调用者负责添加

                    // 注释：原来的代码直接复制incoming会导致循环展开时PHI节点的incoming关系错误
                    // 因为在循环展开时，基本块的引用关系已经发生变化
                    // 例如：原来的latch块在展开后变成了unrolledBody块
                    // 所以这里只创建PHI节点，不复制incoming关系

                    newInst = newPhiInst;
                }
                break;
            }
            case sysy::Value::kMemset: {
                // 处理Memset指令 - 暂时跳过，因为IRBuilder中没有对应方法
                // 如果需要支持，可以在这里添加特殊处理
                break;
            }
            case sysy::Value::kUnreachable: {
                // 处理Unreachable指令
                newInst = builder.createUnreachableInst();
                break;
            }
            default:
                continue;
        }
        if (newInst) {
            // IRBuilder已经将指令添加到目标基本块，只需要更新值映射
            valueMap[inst.get()] = newInst;
        }
    }

    // 如果insertPos不是末尾，需要重新排列指令
    auto& instructions = dst->getInstructions();
    size_t newInstructionCount = instructions.size();

    if (newInstructionCount > originalInstructionCount && insertPos != instructions.end()) {
        // 将新添加的指令移动到指定位置
        size_t numNewInstructions = newInstructionCount - originalInstructionCount;

        // 将末尾的新指令移动到insertPos位置
        auto startIt = instructions.end();
        std::advance(startIt, -static_cast<int>(numNewInstructions));

        // 创建临时容器保存新指令
        std::vector<std::unique_ptr<sysy::Instruction>> newInstructions;
        for (auto it = startIt; it != instructions.end(); ++it) {
            newInstructions.push_back(std::move(*it));
        }

        // 删除末尾的新指令
        instructions.erase(startIt, instructions.end());

        // 在指定位置插入新指令
        for (auto& inst : newInstructions) {
            instructions.insert(insertPos, std::move(inst));
        }
    }
}

// 安全删除基本块（从SCCP移植过来的成熟实现）
void removeBasicBlockSafe(sysy::BasicBlock* block) {
    if (!block) return;


    // 0. 预清理：在删除基本块之前，先清理所有phi节点中对该基本块的引用
    // 这是从SCCP移植过来的关键逻辑
    sysy::Function* function = block->getParent();
    if (function) {
        std::set<sysy::PhiInst*> phisToCheck;

        // 遍历所有基本块，查找引用了要删除基本块的phi节点
        for (auto& bbPtr : function->getBasicBlockList()) {
            sysy::BasicBlock* bb = bbPtr.get();
            if (!bb || bb == block) continue; // 跳过要删除的块本身

            for (auto& instPtr : bb->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                    // 检查phi节点是否引用了要删除的基本块
                    for (int i = phi->getNumIncomings() - 1; i >= 0; i--) {
                        if (phi->getIncomingBlock(i) == block) {

                            // 检查是否是自引用的情况
                            sysy::Value* incomingValue = phi->getIncomingValue(i);
                            if (incomingValue == phi) {
                                // 对于自引用的情况，直接移除操作数，不调用removeIncomingValue
                                phi->removeOperand(i * 2);     // 移除值
                                phi->removeOperand(i * 2);     // 移除基本块
                            } else {
                                phi->removeIncoming(i);
                            }
                            phisToCheck.insert(phi);
                        }
                    }
                }
            }
        }

        // 检查并处理变成无效的phi节点
        for (auto* phi : phisToCheck) {
            if (phi->getNumIncomings() == 0) {
                // 删除空的phi节点
                phi->dropAllUses();
                if (phi->getParent()) {
                    phi->getParent()->removeInstructionSafe(phi);
                }
            } else if (phi->getNumIncomings() == 1) {
                // 如果phi节点只有一个incoming，可以用该值替换整个phi节点
                sysy::Value* singleValue = phi->getIncomingValue(0);
                if (singleValue && singleValue != phi) {

                    // 检查是否会形成循环引用
                    bool hasCircularRef = false;
                    for (auto use : phi->getUses()) {
                        if (use->getUser() == singleValue) {
                            hasCircularRef = true;
                            break;
                        }
                    }

                    if (!hasCircularRef) {
                        phi->replaceAllUsesWith(singleValue);
                        if (phi->getParent()) {
                            phi->getParent()->removeInstructionSafe(phi);
                        }
                    }
                }
            }
        }
    }

    // 1. 处理前驱块的终结指令
    std::vector<sysy::BasicBlock*> predecessors = block->getPredecessors(); // 复制一份，避免迭代时修改

    for (auto* pred : predecessors) {
        if (!pred) continue;

        sysy::Instruction* terminator = pred->getTerminator();
        if (!terminator) continue;

        if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(terminator)) {
            // 条件跳转指令
            sysy::BasicBlock* thenBlock = condBr->getThenBlock();
            sysy::BasicBlock* elseBlock = condBr->getElseBlock();

            if (thenBlock == block && elseBlock == block) {
                // 两个分支都指向要删除的块

                if (!block->getSuccessors().empty()) {
                    pred->removeInstructionSafe(terminator);
                    sysy::IRBuilder builder(pred);
                    sysy::BasicBlock* target = block->getSuccessors()[0];
                    builder.createUncondBrInst(target,{});

                    // 更新 CFG
                    pred->removeSuccessor(block);
                    pred->addSuccessor(target);
                    target->addPredecessor(pred);
                }

            } else if (thenBlock == block) {
                // then 分支指向要删除的块，转换为无条件跳转到 else 分支

                pred->removeInstructionSafe(terminator);
                sysy::IRBuilder builder(pred);
                builder.createUncondBrInst(elseBlock,{});

                // 更新 CFG：pred 现在只跳转到 elseBlock
                pred->removeSuccessor(block); // 移除到 block 的连接

            } else if (elseBlock == block) {
                // else 分支指向要删除的块，转换为无条件跳转到 then 分支

                pred->removeInstructionSafe(terminator);
                sysy::IRBuilder builder(pred);
                builder.createUncondBrInst(thenBlock,{});

                // 更新 CFG：pred 现在只跳转到 thenBlock
                pred->removeSuccessor(block); // 移除到 block 的连接
            }

        } else if (auto* br = dynamic_cast<sysy::UncondBrInst*>(terminator)) {
            // 无条件跳转指向要删除的块

            // 只有当要删除的块有且仅有一个后继时，才重定向
            if (block->getSuccessors().size() == 1) {
                sysy::BasicBlock* target = block->getSuccessors()[0];
                br->setOperand(0, target);
                // 更新 CFG
                pred->removeSuccessor(block);
                pred->addSuccessor(target);
                target->addPredecessor(pred);
            } else {
                std::cerr << "[IRUtils] 无条件跳转指向要删除的块，但该块有 "
                          << block->getSuccessors().size() << " 个后继，无法自动重定向，断开该跳转: "
                          << pred->getName() << " -> " << block->getName() << std::endl;
                // 断开 pred 到 block 的跳转，直接将终结指令替换为 unreachable
                pred->removeInstructionSafe(terminator);
                sysy::IRBuilder builder(pred);
                builder.createUnreachableInst();
                pred->removeSuccessor(block);
            }
        }
    }

    // 2. 处理后继块中的 phi 节点
    std::vector<sysy::BasicBlock*> successors = block->getSuccessors(); // 复制一份

    for (auto* succ : successors) {
        if (!succ) continue;

        // 移除phi节点中来自该块的incoming值
        for (auto& instPtr : succ->getInstructions()) {
            if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                for (int i = phi->getNumIncomings() - 1; i >= 0; i--) {
                    if (phi->getIncomingBlock(i) == block) {
                        phi->removeIncoming(i);
                    }
                }
            }
        }

        // 更新后继块的前驱列表
        succ->removePredecessor(block);
    }

    // 3. 清理当前块中所有指令的use-def关系
    for (auto& instPtr : block->getInstructions()) {
        if (instPtr) {
            sysy::Instruction* inst = instPtr.get();
            // 清理所有使用关系
            inst->dropAllUses();
            // 清理所有操作数
            for (int i = inst->getNumOperands() - 1; i >= 0; --i) {
                inst->setOperand(i, nullptr);
            }
        }
    }

    // 4. 清理当前块的前驱后继关系
    block->getSuccessors().clear();
    block->getPredecessors().clear();

    // 5. 从函数中移除基本块
    block->getParent()->removeBasicBlock(block);

}

// 清理phi节点中来自指定前驱的incoming值（从SCCP移植）
void removePhiIncomingFrom(sysy::BasicBlock* block, sysy::BasicBlock* pred) {
    if (!block || !pred) return; // 防止空指针

    std::set<sysy::PhiInst*> phisToRemove; // 改为 set 判重
    for (auto& instPtr : block->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            // 检查phi节点是否还有来自pred的incoming值
            bool hasIncoming = false;
            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                if (phi->getIncomingBlock(i) == pred) {
                    hasIncoming = true;
                    break;
                }
            }

            if (hasIncoming) {
                // 检查是否是自引用的情况
                bool hasSelfReference = false;
                for (int i = 0; i < phi->getNumIncomings(); ++i) {
                    if (phi->getIncomingBlock(i) == pred && phi->getIncomingValue(i) == phi) {
                        hasSelfReference = true;
                        // 对于自引用的情况，直接移除操作数，不调用removeIncomingValue
                        phi->removeOperand(i * 2);     // 移除值
                        phi->removeOperand(i * 2);     // 移除基本块
                        break;
                    }
                }

                if (!hasSelfReference) {
                    // 移除来自不可达基本块的 phi 操作数
                    phi->removeIncomingValue(pred);
                }


                // 检查 phi 节点是否还有操作数
                if (phi->getNumIncomings() == 0) {
                    phisToRemove.insert(phi);
                } else if (phi->getNumIncomings() == 1) {
                    // 如果 phi 节点只有一个操作数，可以用该操作数替换整个 phi 节点
                    sysy::Value* singleValue = phi->getIncomingValue(0);
                    std::string singleName = getNameOrPtr(singleValue);
                    std::string phiName = getNameOrPtr(phi);


                    // 检查是否是自引用
                    if (singleValue == phi) {
                        phisToRemove.insert(phi);
                    } else {

                        // 检查是否会形成循环引用
                        bool hasCircularRef = false;
                        for (auto use : phi->getUses()) {
                            if (use->getUser() == singleValue) {
                                hasCircularRef = true;
                                break;
                            }
                        }

                        if (!hasCircularRef) {
                            // 替换所有使用
                            phi->replaceAllUsesWith(singleValue);
                            phisToRemove.insert(phi);
                        } else {
                            // 有循环引用，不删除phi节点，保持原状
                        }
                    }
                }
            }
        }
    }

    // 删除无用的 phi 节点
    for (auto* phi : phisToRemove) {
        if (phi && phi->getParent() == block) {
            block->removeInstructionSafe(phi);
        }
    }
}

// ========== 基本块移动相关函数实现 ==========

BasicBlockMoveResult moveBasicBlocks(const BasicBlockMoveRequest& request) {
    BasicBlockMoveResult result;

    // 1. 验证请求的有效性
    if (!canMoveBasicBlocks(request, result.errorMessage)) {
        result.success = false;
        return result;
    }

    try {
        std::cout << "[BasicBlockMover] 开始重构版本的基本块移动..." << std::endl;

        // 阶段1: 创建所有基本块的映射
        if (!createAllBlockMappings(request, result)) {
            return result;
        }

        // 阶段2: 创建所有指令的空壳映射（不设置操作数）
        if (!createAllInstructionShells(request, result)) {
            return result;
        }

        // 阶段3: 设置所有指令的操作数（此时所有映射都已建立）
        if (!setAllInstructionOperands(request, result)) {
            return result;
        }

        // 阶段4: 处理PHI节点的incoming关系
        if (!fixAllPhiIncomingRelations(request, result)) {
            return result;
        }

        // 阶段5: 处理终止指令的目标块引用
        if (!fixAllTerminatorTargets(request, result)) {
            return result;
        }

        // 阶段6: 清理源函数中的原始块
        removeMovedBlocksFromSource(request.blocksToMove, request.sourceFunc);

        result.success = true;
        std::cout << "[BasicBlockMover] 重构版本成功移动 " << request.blocksToMove.size()
                  << " 个基本块从 " << request.sourceFunc->getName()
                  << " 到 " << request.targetFunc->getName() << std::endl;

    } catch (const std::exception& e) {
        result.success = false;
        result.errorMessage = std::string("Exception during move: ") + e.what();
    }

    return result;
}

bool canMoveBasicBlocks(const BasicBlockMoveRequest& request, std::string& errorMsg) {
    // 基本有效性检查
    if (!request.sourceFunc || !request.targetFunc) {
        errorMsg = "Source or target function is null";
        return false;
    }

    if (request.blocksToMove.empty()) {
        errorMsg = "No blocks to move";
        return false;
    }

    // 检查所有要移动的基本块都属于源函数
    for (sysy::BasicBlock* block : request.blocksToMove) {
        if (!block) {
            errorMsg = "Null block in move request";
            return false;
        }

        if (block->getParent() != request.sourceFunc) {
            errorMsg = "Block " + block->getName() + " does not belong to source function";
            return false;
        }
    }

    // 检查插入位置是否有效
    if (request.insertAfter && request.insertAfter->getParent() != request.targetFunc) {
        errorMsg = "Insert position does not belong to target function";
        return false;
    }

    // 检查是否试图移动函数的入口块
    sysy::BasicBlock* entryBlock = request.sourceFunc->getEntryBlock();
    for (sysy::BasicBlock* block : request.blocksToMove) {
        if (block == entryBlock) {
            errorMsg = "Cannot move function entry block";
            return false;
        }
    }

    return true;
}

std::vector<sysy::BasicBlock*> cloneBasicBlocksToFunction(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    sysy::Function* targetFunc,
    sysy::BasicBlock* insertAfter,
    std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    std::map<sysy::Value*, sysy::Value*>& valueMap) {

    std::vector<sysy::BasicBlock*> clonedBlocks;

    // 第一阶段：创建空的基本块并建立映射
    for (sysy::BasicBlock* sourceBlock : sourceBlocks) {
        // 创建新的基本块
        std::string newName = sourceBlock->hasName() ?
            sourceBlock->getName() + "_moved" : "moved_block";
        sysy::BasicBlock* clonedBlock = new sysy::BasicBlock(newName);

        // 添加到目标函数
        if (insertAfter) {
            targetFunc->insertBasicBlockBefore(clonedBlock, insertAfter);
            insertAfter = clonedBlock; // 下一个块插入到当前克隆块之后
        } else {
            targetFunc->addBasicBlock(clonedBlock);
        }

        clonedBlocks.push_back(clonedBlock);
        blockMap[sourceBlock] = clonedBlock;

        std::cout << "[BasicBlockMover] 创建基本块: " << sourceBlock->getName()
                  << " -> " << clonedBlock->getName() << std::endl;
    }

    // 第二阶段：克隆基本块参数
    for (size_t i = 0; i < sourceBlocks.size(); ++i) {
        sysy::BasicBlock* sourceBlock = sourceBlocks[i];
        sysy::BasicBlock* clonedBlock = clonedBlocks[i];

        // 克隆基本块参数
        auto args = sourceBlock->getArguments();
        for (auto argIt = args.begin(); argIt != args.end(); ++argIt) {
            sysy::Argument* sourceArg = argIt->get();
            sysy::Argument* clonedArg = clonedBlock->createArgument(
                sourceArg->getType(),
                sourceArg->hasName() ? sourceArg->getName() + "_moved" : ""
            );
            valueMap[sourceArg] = clonedArg;
        }
    }

    // 第三阶段：克隆指令
    for (size_t i = 0; i < sourceBlocks.size(); ++i) {
        sysy::BasicBlock* sourceBlock = sourceBlocks[i];
        sysy::BasicBlock* clonedBlock = clonedBlocks[i];

        // 使用现有的cloneInstructionsAt函数克隆指令
        auto insertPos = clonedBlock->getInstructions().end();
        cloneInstructionsAt(sourceBlock, clonedBlock, insertPos, valueMap);

        std::cout << "[BasicBlockMover] 克隆指令完成: " << sourceBlock->getName()
                  << " (" << sourceBlock->getNumInstructions() << " 条指令)" << std::endl;
    }

    return clonedBlocks;
}

void updateControlFlowConnections(
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    const std::map<sysy::Value*, sysy::Value*>& valueMap) {

    std::cout << "[BasicBlockMover] 开始更新控制流连接..." << std::endl;

    for (sysy::BasicBlock* clonedBlock : clonedBlocks) {
        // 获取终止指令
        sysy::Instruction* terminator = clonedBlock->getTerminator();
        if (!terminator) {
            std::cout << "[BasicBlockMover] 警告: 基本块 " << clonedBlock->getName()
                      << " 没有终止指令" << std::endl;
            continue;
        }

        // 更新分支指令的目标
        if (terminator->getKind() == sysy::Value::kBr) {
            // 无条件分支
            sysy::UncondBrInst* brInst = dynamic_cast<sysy::UncondBrInst*>(terminator);
            if (brInst) {
                sysy::BasicBlock* targetBlock = brInst->getBlock();
                if (blockMap.count(targetBlock)) {
                    // 目标块也被移动了，更新引用
                    brInst->setOperand(0, blockMap.at(targetBlock));
                    std::cout << "[BasicBlockMover] 更新无条件分支目标: "
                              << targetBlock->getName() << " -> "
                              << blockMap.at(targetBlock)->getName() << std::endl;
                }
            }
        } else if (terminator->getKind() == sysy::Value::kCondBr) {
            // 条件分支
            sysy::CondBrInst* condBrInst = dynamic_cast<sysy::CondBrInst*>(terminator);
            if (condBrInst) {
                sysy::BasicBlock* thenBlock = condBrInst->getThenBlock();
                sysy::BasicBlock* elseBlock = condBrInst->getElseBlock();

                // 更新then分支目标
                if (blockMap.count(thenBlock)) {
                    condBrInst->setOperand(1, blockMap.at(thenBlock));
                    std::cout << "[BasicBlockMover] 更新条件分支then目标: "
                              << thenBlock->getName() << " -> "
                              << blockMap.at(thenBlock)->getName() << std::endl;
                }

                // 更新else分支目标
                if (blockMap.count(elseBlock)) {
                    condBrInst->setOperand(2, blockMap.at(elseBlock));
                    std::cout << "[BasicBlockMover] 更新条件分支else目标: "
                              << elseBlock->getName() << " -> "
                              << blockMap.at(elseBlock)->getName() << std::endl;
                }
            }
        }

        // 更新前驱后继关系
        clonedBlock->clearPredecessors();
        for (sysy::BasicBlock* otherBlock : clonedBlocks) {
            sysy::Instruction* otherTerminator = otherBlock->getTerminator();
            if (!otherTerminator) continue;

            // 检查otherBlock是否跳转到当前块
            if (otherTerminator->getKind() == sysy::Value::kBr) {
                sysy::UncondBrInst* brInst = dynamic_cast<sysy::UncondBrInst*>(otherTerminator);
                if (brInst && brInst->getBlock() == clonedBlock) {
                    clonedBlock->addPredecessor(otherBlock);
                    otherBlock->addSuccessor(clonedBlock);
                }
            } else if (otherTerminator->getKind() == sysy::Value::kCondBr) {
                sysy::CondBrInst* condBrInst = dynamic_cast<sysy::CondBrInst*>(otherTerminator);
                if (condBrInst) {
                    if (condBrInst->getThenBlock() == clonedBlock ||
                        condBrInst->getElseBlock() == clonedBlock) {
                        clonedBlock->addPredecessor(otherBlock);
                        otherBlock->addSuccessor(clonedBlock);
                    }
                }
            }
        }
    }

    std::cout << "[BasicBlockMover] 控制流连接更新完成" << std::endl;
}

void updatePhiNodesAfterMove(
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    const std::map<sysy::Value*, sysy::Value*>& valueMap) {

    std::cout << "[BasicBlockMover] 开始更新PHI节点..." << std::endl;

    for (sysy::BasicBlock* clonedBlock : clonedBlocks) {
        // 遍历基本块中的所有指令，查找PHI节点
        for (auto& instPtr : clonedBlock->getInstructions()) {
            sysy::PhiInst* phiInst = dynamic_cast<sysy::PhiInst*>(instPtr.get());
            if (!phiInst) continue;

            std::cout << "[BasicBlockMover] 处理PHI节点，incoming数量: "
                      << phiInst->getNumIncomings() << std::endl;

            // 更新PHI节点的incoming块引用
            for (int i = 0; i < phiInst->getNumIncomings(); ++i) {
                sysy::BasicBlock* incomingBlock = phiInst->getIncomingBlock(i);
                sysy::Value* incomingValue = phiInst->getIncomingValue(i);

                // 如果incoming块也被移动了，更新块引用
                if (blockMap.count(incomingBlock)) {
                    sysy::BasicBlock* newIncomingBlock = blockMap.at(incomingBlock);
                    phiInst->setOperand(2 * i + 1, newIncomingBlock);
                    std::cout << "[BasicBlockMover] 更新PHI incoming块: "
                              << incomingBlock->getName() << " -> "
                              << newIncomingBlock->getName() << std::endl;
                }

                // 如果incoming值也被重映射了，更新值引用
                if (valueMap.count(incomingValue)) {
                    sysy::Value* newIncomingValue = valueMap.at(incomingValue);
                    phiInst->setIncomingValue(i, newIncomingValue);
                    std::cout << "[BasicBlockMover] 更新PHI incoming值" << std::endl;
                }
            }
        }
    }

    std::cout << "[BasicBlockMover] PHI节点更新完成" << std::endl;
}

void removeMovedBlocksFromSource(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    sysy::Function* sourceFunc) {

    std::cout << "[BasicBlockMover] 开始从源函数移除基本块..." << std::endl;

    for (sysy::BasicBlock* block : sourceBlocks) {
        // 在删除前保存基本块名称
        std::string blockName = block->getName();

        // 清理与其他基本块的连接
        // 先复制前驱和后继列表，避免在迭代过程中修改
        auto predecessors = block->getPredecessors();
        auto successors = block->getSuccessors();

        for (sysy::BasicBlock* pred : predecessors) {
            pred->removeSuccessor(block);
        }
        for (sysy::BasicBlock* succ : successors) {
            succ->removePredecessor(block);
        }

        // 清理基本块自身的前驱和后继列表
        block->clearPredecessors();
        block->clearSuccessors();

        // 从函数中移除基本块
        sourceFunc->removeBasicBlock(block);

        std::cout << "[BasicBlockMover] 移除基本块: " << blockName << std::endl;
    }

    std::cout << "[BasicBlockMover] 源函数基本块移除完成" << std::endl;
}

void cloneTerminatorsAndFixPhiNodes(
    const std::vector<sysy::BasicBlock*>& sourceBlocks,
    const std::vector<sysy::BasicBlock*>& clonedBlocks,
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& blockMap,
    std::map<sysy::Value*, sysy::Value*>& valueMap) {

    std::cout << "[BasicBlockMover] 开始克隆终止指令和修复PHI节点..." << std::endl;

    for (size_t i = 0; i < sourceBlocks.size(); ++i) {
        sysy::BasicBlock* sourceBlock = sourceBlocks[i];
        sysy::BasicBlock* clonedBlock = clonedBlocks[i];

        sysy::IRBuilder builder(clonedBlock);

        // 1. 克隆终止指令
        sysy::Instruction* terminator = sourceBlock->getTerminator();
        if (terminator) {
            sysy::Instruction* newTerminator = nullptr;

            switch (terminator->getKind()) {
                case sysy::Value::kBr: {
                    auto* brInst = dynamic_cast<sysy::UncondBrInst*>(terminator);
                    if (brInst) {
                        sysy::BasicBlock* targetBlock = brInst->getBlock();
                        std::vector<sysy::Value*> args; // 空参数列表
                        newTerminator = builder.createUncondBrInst(targetBlock, args);
                    }
                    break;
                }
                case sysy::Value::kCondBr: {
                    auto* condBrInst = dynamic_cast<sysy::CondBrInst*>(terminator);
                    if (condBrInst) {
                        sysy::Value* condition = condBrInst->getCondition();
                        sysy::BasicBlock* thenBlock = condBrInst->getThenBlock();
                        sysy::BasicBlock* elseBlock = condBrInst->getElseBlock();

                        // 如果条件值在valueMap中有映射，使用映射后的值
                        sysy::Value* newCondition = valueMap.count(condition) ?
                                                   valueMap[condition] : condition;

                        std::vector<sysy::Value*> thenArgs, elseArgs; // 空参数列表
                        newTerminator = builder.createCondBrInst(newCondition, thenBlock, elseBlock, thenArgs, elseArgs);
                    }
                    break;
                }
                case sysy::Value::kReturn: {
                    auto* retInst = dynamic_cast<sysy::ReturnInst*>(terminator);
                    if (retInst) {
                        if (retInst->hasReturnValue()) {
                            sysy::Value* retValue = retInst->getReturnValue();
                            sysy::Value* newRetValue = valueMap.count(retValue) ?
                                                      valueMap[retValue] : retValue;
                            newTerminator = builder.createReturnInst(newRetValue);
                        } else {
                            newTerminator = builder.createReturnInst();
                        }
                    }
                    break;
                }
                case sysy::Value::kUnreachable: {
                    newTerminator = builder.createUnreachableInst();
                    break;
                }
                default:
                    std::cout << "[BasicBlockMover] 警告: 未知的终止指令类型: "
                              << terminator->getKind() << std::endl;
                    break;
            }

            if (newTerminator) {
                valueMap[terminator] = newTerminator;
                std::cout << "[BasicBlockMover] 克隆终止指令: " << sourceBlock->getName() << std::endl;
            }
        }

        // 2. 修复PHI节点的incoming关系
        for (auto& instPtr : clonedBlock->getInstructions()) {
            sysy::PhiInst* phiInst = dynamic_cast<sysy::PhiInst*>(instPtr.get());
            if (!phiInst) continue;

            // 查找对应的原始PHI节点
            sysy::PhiInst* originalPhi = nullptr;
            for (auto& originalInstPtr : sourceBlock->getInstructions()) {
                if (valueMap.count(originalInstPtr.get()) &&
                    valueMap[originalInstPtr.get()] == phiInst) {
                    originalPhi = dynamic_cast<sysy::PhiInst*>(originalInstPtr.get());
                    break;
                }
            }

            if (originalPhi) {
                std::cout << "[BasicBlockMover] 找到原始PHI节点，开始修复incoming关系..." << std::endl;
                // 复制原始PHI节点的incoming关系
                for (int j = 0; j < originalPhi->getNumIncomings(); ++j) {
                    sysy::Value* incomingValue = originalPhi->getIncomingValue(j);
                    sysy::BasicBlock* incomingBlock = originalPhi->getIncomingBlock(j);

                    // 如果incoming值在valueMap中有映射，使用映射后的值
                    sysy::Value* newIncomingValue = valueMap.count(incomingValue) ?
                                                   valueMap[incomingValue] : incomingValue;

                    // 如果incoming块在blockMap中有映射，使用映射后的块
                    sysy::BasicBlock* newIncomingBlock = blockMap.count(incomingBlock) ?
                                                        blockMap.at(incomingBlock) : incomingBlock;

                    // 修复：使用映射后的值和块
                    phiInst->addIncoming(newIncomingValue, newIncomingBlock);

                    std::cout << "[BasicBlockMover] 添加PHI incoming: value="
                              << (newIncomingValue->hasName() ? newIncomingValue->getName() : "unnamed")
                              << ", block=" << newIncomingBlock->getName() << std::endl;
                }

                std::cout << "[BasicBlockMover] 修复PHI节点完成，添加了 "
                          << originalPhi->getNumIncomings() << " 个incoming关系" << std::endl;
            }
        }
    }

    std::cout << "[BasicBlockMover] 终止指令克隆和PHI节点修复完成" << std::endl;
}

bool validateIRAfterMove(sysy::Function* sourceFunc, sysy::Function* targetFunc,
                        const BasicBlockMoveResult& result) {
    if (!result.success) {
        std::cout << "[BasicBlockMover] 验证跳过：移动失败" << std::endl;
        return false;
    }

    std::cout << "[BasicBlockMover] 开始验证IR正确性..." << std::endl;

    bool isValid = true;

    // 验证目标函数中的基本块
    for (const auto& pair : result.blockMap) {
        sysy::BasicBlock* clonedBlock = pair.second;

        // 检查基本块是否正确属于目标函数
        if (clonedBlock->getParent() != targetFunc) {
            std::cout << "[BasicBlockMover] 错误: 克隆的基本块 " << clonedBlock->getName()
                      << " 不属于目标函数" << std::endl;
            isValid = false;
        }

        // 检查基本块是否有终止指令
        sysy::Instruction* terminator = clonedBlock->getTerminator();
        if (!terminator || !terminator->isTerminator()) {
            std::cout << "[BasicBlockMover] 错误: 基本块 " << clonedBlock->getName()
                      << " 缺少有效的终止指令" << std::endl;
            isValid = false;
        }

        // 检查基本块中的指令是否都有有效的父块
        for (const auto& instPtr : clonedBlock->getInstructions()) {
            if (instPtr->getParent() != clonedBlock) {
                std::cout << "[BasicBlockMover] 错误: 指令的父块设置不正确" << std::endl;
                isValid = false;
            }
        }
    }

    // 验证值映射的正确性
    for (const auto& pair : result.valueMap) {
        sysy::Value* oldValue = pair.first;
        sysy::Value* newValue = pair.second;

        if (!newValue) {
            std::cout << "[BasicBlockMover] 错误: 值映射中存在空指针" << std::endl;
            isValid = false;
            continue;
        }

        // 检查类型是否匹配
        if (oldValue->getType() != newValue->getType()) {
            std::cout << "[BasicBlockMover] 错误: 值映射中类型不匹配" << std::endl;
            isValid = false;
        }
    }

    if (isValid) {
        std::cout << "[BasicBlockMover] ✅ IR验证通过" << std::endl;
    } else {
        std::cout << "[BasicBlockMover] ❌ IR验证失败" << std::endl;
    }

    return isValid;
}

void printMoveDetails(const BasicBlockMoveRequest& request,
                     const BasicBlockMoveResult& result) {
    std::cout << "\n========== 基本块移动详情 ==========" << std::endl;
    std::cout << "源函数: " << request.sourceFunc->getName() << std::endl;
    std::cout << "目标函数: " << request.targetFunc->getName() << std::endl;
    std::cout << "移动状态: " << (result.success ? "成功" : "失败") << std::endl;

    if (!result.success) {
        std::cout << "错误信息: " << result.errorMessage << std::endl;
        std::cout << "================================\n" << std::endl;
        return;
    }

    std::cout << "移动的基本块数量: " << request.blocksToMove.size() << std::endl;
    std::cout << "基本块映射:" << std::endl;
    for (const auto& pair : result.blockMap) {
        std::cout << "  " << pair.first->getName() << " -> " << pair.second->getName() << std::endl;
    }

    std::cout << "值映射数量: " << result.valueMap.size() << std::endl;
    std::cout << "================================\n" << std::endl;
}

// ========== 重构版本的基本块移动辅助函数 ==========

// 阶段1: 创建所有基本块的映射
bool createAllBlockMappings(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result) {
    std::cout << "[BasicBlockMover] 阶段1: 创建所有基本块映射..." << std::endl;

    // 调试：输出要移动的基本块列表
    std::cout << "[BasicBlockMover] 要移动的基本块列表:" << std::endl;
    for (sysy::BasicBlock* block : request.blocksToMove) {
        std::cout << "[BasicBlockMover]   - " << block->getName()
                  << " (地址:" << block << ", 指令数:" << block->getInstructions().size() << ")" << std::endl;
    }

    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        // 创建新的基本块
        std::string newName = sourceBlock->hasName() ?
            sourceBlock->getName() + "_moved" : "moved_block";
        sysy::BasicBlock* clonedBlock = new sysy::BasicBlock(newName);

        // 添加到目标函数
        request.targetFunc->addBasicBlock(clonedBlock);

        // 建立映射关系
        result.blockMap[sourceBlock] = clonedBlock;

        std::cout << "[BasicBlockMover] 创建基本块映射: " << sourceBlock->getName()
                  << " -> " << clonedBlock->getName() << std::endl;
    }

    // 克隆基本块参数
    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        sysy::BasicBlock* clonedBlock = result.blockMap[sourceBlock];

        // 克隆基本块参数
        auto args = sourceBlock->getArguments();
        for (auto argIt = args.begin(); argIt != args.end(); ++argIt) {
            sysy::Argument* sourceArg = argIt->get();
            sysy::Argument* clonedArg = clonedBlock->createArgument(
                sourceArg->getType(),
                sourceArg->hasName() ? sourceArg->getName() + "_moved" : ""
            );
            result.valueMap[sourceArg] = clonedArg;
        }
    }

    std::cout << "[BasicBlockMover] 阶段1完成，创建了 " << result.blockMap.size() << " 个基本块映射" << std::endl;
    return true;
}

// 阶段2: 创建所有指令的空壳映射（不设置操作数）
bool createAllInstructionShells(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result) {
    std::cout << "[BasicBlockMover] 阶段2: 创建所有指令空壳..." << std::endl;

    int instructionCount = 0;

    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        sysy::BasicBlock* targetBlock = result.blockMap[sourceBlock];
        sysy::IRBuilder builder(targetBlock);

        for (auto& inst : sourceBlock->getInstructions()) {
            if (inst->isTerminator()) {
                continue;  // 终止指令在阶段5单独处理
            }

            sysy::Instruction* newInst = createInstructionShell(inst.get(), builder);
            if (newInst) {
                result.valueMap[inst.get()] = newInst;
                instructionCount++;

                std::cout << "[BasicBlockMover] 创建指令空壳: "
                          << (inst->hasName() ? inst->getName() : "unnamed")
                          << " (类型:" << static_cast<int>(inst->getKind())
                          << ", 地址:" << inst.get() << ") -> "
                          << (newInst->hasName() ? newInst->getName() : "unnamed")
                          << " (地址:" << newInst << ")" << std::endl;
            }
        }
    }

    std::cout << "[BasicBlockMover] 阶段2完成，创建了 " << instructionCount << " 个指令空壳" << std::endl;

    // 调试：输出当前的值映射表
    std::cout << "[BasicBlockMover] === 当前值映射表 (阶段2后) ===" << std::endl;
    for (const auto& pair : result.valueMap) {
        std::cout << "[BasicBlockMover] 映射: "
                  << (pair.first->hasName() ? pair.first->getName() : "unnamed")
                  << " (类型:" << static_cast<int>(pair.first->getKind())
                  << ", 地址:" << pair.first << ") -> "
                  << (pair.second->hasName() ? pair.second->getName() : "unnamed")
                  << " (地址:" << pair.second << ")" << std::endl;
    }
    std::cout << "[BasicBlockMover] === 值映射表输出完成 ===" << std::endl;

    return true;
}

// 辅助函数：创建指令空壳（不设置操作数）
sysy::Instruction* createInstructionShell(sysy::Instruction* sourceInst, sysy::IRBuilder& builder) {
    sysy::Instruction* newInst = nullptr;

    // 创建临时占位符值，避免传递nullptr导致段错误
    static sysy::Value* placeholder = sysy::ConstantValue::get(0);

    switch (sourceInst->getKind()) {
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kMul:
        case sysy::Value::kDiv:
        case sysy::Value::kRem:
        case sysy::Value::kFAdd:
        case sysy::Value::kFSub:
        case sysy::Value::kFMul:
        case sysy::Value::kFDiv:
        case sysy::Value::kFRem:
        case sysy::Value::kICmpEQ:
        case sysy::Value::kICmpNE:
        case sysy::Value::kICmpLT:
        case sysy::Value::kICmpGT:
        case sysy::Value::kICmpLE:
        case sysy::Value::kICmpGE:
        case sysy::Value::kFCmpEQ:
        case sysy::Value::kFCmpNE:
        case sysy::Value::kFCmpLT:
        case sysy::Value::kFCmpGT:
        case sysy::Value::kFCmpLE:
        case sysy::Value::kFCmpGE: {
            // 创建二元运算指令空壳，使用占位符避免nullptr
            newInst = builder.createBinaryInst(sourceInst->getKind(), sourceInst->getType(), placeholder, placeholder);
            break;
        }
        case sysy::Value::kLoad: {
            // 对于LoadInst，需要创建一个类型正确的指针占位符
            sysy::LoadInst* originalLoad = static_cast<sysy::LoadInst*>(sourceInst);
            sysy::Value* originalPointer = originalLoad->getOperand(0);

            // 获取原始指针的类型
            sysy::Type* originalPointerType = originalPointer->getType();

            if (originalPointerType && originalPointerType->isPointer()) {
                // 使用安全的类型转换
                sysy::PointerType* ptrType = originalPointerType->as<sysy::PointerType>();
                if (ptrType && ptrType->getBaseType()) {
                    sysy::Type* baseType = ptrType->getBaseType();

                    // 创建一个临时的alloca指令作为指针占位符
                    sysy::AllocaInst* tempAlloca = builder.createAllocaInst(baseType, {}, "temp_ptr_placeholder");

                    // 现在可以安全地创建LoadInst
                    newInst = builder.createLoadInst(tempAlloca);

                    // 标记这个临时alloca，稍后需要清理
                    // 注意：这个临时alloca会在设置正确操作数时被替换
                } else {
                    // 如果类型转换失败，跳过创建
                    newInst = nullptr;
                }
            } else {
                // 如果无法获取正确的指针类型，跳过创建
                newInst = nullptr;
            }
            break;
        }
        case sysy::Value::kStore: {
            newInst = builder.createStoreInst(placeholder, placeholder);  // 值和指针稍后设置
            break;
        }
        case sysy::Value::kCall: {
            // 获取被调用函数
            sysy::Function* callee = static_cast<sysy::Function*>(sourceInst->getOperand(0));
            std::vector<sysy::Value*> emptyArgs;  // 参数稍后设置
            newInst = builder.createCallInst(callee, emptyArgs);
            break;
        }
        case sysy::Value::kPhi: {
            // 创建空的PHI节点，incoming关系稍后设置
            newInst = builder.createPhiInst(sourceInst->getType(), sourceInst->getName());
            break;
        }
        case sysy::Value::kNeg:
        case sysy::Value::kNot:
        case sysy::Value::kFNeg:
        case sysy::Value::kFtoI:
        case sysy::Value::kIToF:
        case sysy::Value::kZext: {
            // 一元运算指令，操作数稍后设置
            if (sourceInst->getKind() == sysy::Value::kNeg) {
                newInst = builder.createNegInst(placeholder);
            } else if (sourceInst->getKind() == sysy::Value::kNot) {
                newInst = builder.createNotInst(placeholder);
            } else if (sourceInst->getKind() == sysy::Value::kFNeg) {
                newInst = builder.createFNegInst(placeholder);
            } else if (sourceInst->getKind() == sysy::Value::kFtoI) {
                newInst = builder.createFtoIInst(placeholder);
            } else if (sourceInst->getKind() == sysy::Value::kIToF) {
                newInst = builder.createItoFInst(placeholder);
            } else if (sourceInst->getKind() == sysy::Value::kZext) {
                newInst = builder.createZextInst(placeholder, sourceInst->getType());
            }
            break;
        }
        case sysy::Value::kGetElementPtr: {
            // GEP指令，基指针和索引稍后设置
            std::vector<sysy::Value*> emptyIndices;
            newInst = builder.createGetElementPtrInst(sourceInst->getType(), placeholder, emptyIndices);
            break;
        }
        case sysy::Value::kAlloca: {
            // Alloca指令，维度稍后设置
            std::vector<sysy::Value*> emptyDims;
            newInst = builder.createAllocaInst(sourceInst->getType(), emptyDims);
            break;
        }
        default:
            std::cout << "[BasicBlockMover] 警告: 不支持的指令类型: "
                      << static_cast<int>(sourceInst->getKind()) << std::endl;
            break;
    }

    return newInst;
}

// 阶段3: 设置所有指令的操作数（此时所有映射都已建立）
bool setAllInstructionOperands(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result) {
    std::cout << "[BasicBlockMover] 阶段3: 设置所有指令操作数..." << std::endl;

    int operandCount = 0;

    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        for (auto& inst : sourceBlock->getInstructions()) {
            if (inst->isTerminator()) {
                continue;  // 终止指令在阶段5处理
            }

            sysy::Instruction* newInst = static_cast<sysy::Instruction*>(result.valueMap[inst.get()]);
            if (!newInst) {
                std::cout << "[BasicBlockMover] 错误: 找不到指令映射" << std::endl;
                continue;
            }

            // 设置操作数，现在所有映射都已建立
            if (!setInstructionOperands(inst.get(), newInst, result.valueMap)) {
                std::cout << "[BasicBlockMover] 警告: 设置指令操作数失败" << std::endl;
            } else {
                operandCount += inst->getNumOperands();
            }
        }
    }

    std::cout << "[BasicBlockMover] 阶段3完成，设置了 " << operandCount << " 个操作数" << std::endl;
    return true;
}

// 辅助函数：设置单个指令的操作数
bool setInstructionOperands(sysy::Instruction* sourceInst, sysy::Instruction* newInst,
                           const std::map<sysy::Value*, sysy::Value*>& valueMap) {

    switch (sourceInst->getKind()) {
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kMul:
        case sysy::Value::kDiv:
        case sysy::Value::kRem:
        case sysy::Value::kFAdd:
        case sysy::Value::kFSub:
        case sysy::Value::kFMul:
        case sysy::Value::kFDiv:
        case sysy::Value::kFRem:
        case sysy::Value::kICmpEQ:
        case sysy::Value::kICmpNE:
        case sysy::Value::kICmpLT:
        case sysy::Value::kICmpGT:
        case sysy::Value::kICmpLE:
        case sysy::Value::kICmpGE:
        case sysy::Value::kFCmpEQ:
        case sysy::Value::kFCmpNE:
        case sysy::Value::kFCmpLT:
        case sysy::Value::kFCmpGT:
        case sysy::Value::kFCmpLE:
        case sysy::Value::kFCmpGE: {
            // 二元运算指令
            sysy::Value* lhs = sourceInst->getOperand(0);
            sysy::Value* rhs = sourceInst->getOperand(1);
            sysy::Value* newLhs = valueMap.count(lhs) ? valueMap.at(lhs) : lhs;
            sysy::Value* newRhs = valueMap.count(rhs) ? valueMap.at(rhs) : rhs;
            newInst->setOperand(0, newLhs);
            newInst->setOperand(1, newRhs);
            break;
        }
        case sysy::Value::kLoad: {
            sysy::Value* ptr = sourceInst->getOperand(0);
            sysy::Value* newPtr = valueMap.count(ptr) ? valueMap.at(ptr) : ptr;
            newInst->setOperand(0, newPtr);
            break;
        }
        case sysy::Value::kStore: {
            sysy::Value* val = sourceInst->getOperand(0);
            sysy::Value* ptr = sourceInst->getOperand(1);
            sysy::Value* newVal = valueMap.count(val) ? valueMap.at(val) : val;
            sysy::Value* newPtr = valueMap.count(ptr) ? valueMap.at(ptr) : ptr;
            newInst->setOperand(0, newVal);
            newInst->setOperand(1, newPtr);
            break;
        }
        case sysy::Value::kCall: {
            // 函数调用指令，第一个操作数是函数，其余是参数
            for (size_t i = 1; i < sourceInst->getNumOperands(); ++i) {
                sysy::Value* arg = sourceInst->getOperand(i);
                sysy::Value* newArg = valueMap.count(arg) ? valueMap.at(arg) : arg;
                newInst->setOperand(i, newArg);
            }
            break;
        }
        case sysy::Value::kPhi: {
            // PHI节点的操作数在阶段4单独处理
            std::cout << "[BasicBlockMover] 跳过PHI节点操作数设置: "
                      << (sourceInst->hasName() ? sourceInst->getName() : "unnamed")
                      << " (地址:" << sourceInst << ")" << std::endl;
            break;
        }
        case sysy::Value::kNeg:
        case sysy::Value::kNot:
        case sysy::Value::kFNeg:
        case sysy::Value::kFtoI:
        case sysy::Value::kIToF:
        case sysy::Value::kZext: {
            // 一元运算指令
            sysy::Value* operand = sourceInst->getOperand(0);
            sysy::Value* newOperand = valueMap.count(operand) ? valueMap.at(operand) : operand;
            newInst->setOperand(0, newOperand);
            break;
        }
        case sysy::Value::kGetElementPtr: {
            // GEP指令
            for (size_t i = 0; i < sourceInst->getNumOperands(); ++i) {
                sysy::Value* operand = sourceInst->getOperand(i);
                sysy::Value* newOperand = valueMap.count(operand) ? valueMap.at(operand) : operand;
                newInst->setOperand(i, newOperand);
            }
            break;
        }
        case sysy::Value::kAlloca: {
            // Alloca指令
            for (size_t i = 0; i < sourceInst->getNumOperands(); ++i) {
                sysy::Value* dim = sourceInst->getOperand(i);
                sysy::Value* newDim = valueMap.count(dim) ? valueMap.at(dim) : dim;
                newInst->setOperand(i, newDim);
            }
            break;
        }
        default:
            return false;
    }

    return true;
}

// 阶段4: 处理PHI节点的incoming关系
bool fixAllPhiIncomingRelations(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result) {
    std::cout << "[BasicBlockMover] 阶段4: 处理PHI节点incoming关系..." << std::endl;

    // 调试：输出当前的值映射表
    std::cout << "[BasicBlockMover] === 当前值映射表 (阶段4开始) ===" << std::endl;
    for (const auto& pair : result.valueMap) {
        std::cout << "[BasicBlockMover] 映射: "
                  << (pair.first->hasName() ? pair.first->getName() : "unnamed")
                  << " (类型:" << static_cast<int>(pair.first->getKind())
                  << ", 地址:" << pair.first << ") -> "
                  << (pair.second->hasName() ? pair.second->getName() : "unnamed")
                  << " (地址:" << pair.second << ")" << std::endl;
    }
    std::cout << "[BasicBlockMover] === 值映射表输出完成 ===" << std::endl;

    int phiCount = 0;
    int incomingCount = 0;

    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        for (auto& inst : sourceBlock->getInstructions()) {
            if (inst->getKind() != sysy::Value::kPhi) continue;

            sysy::PhiInst* sourcePhi = static_cast<sysy::PhiInst*>(inst.get());
            sysy::PhiInst* targetPhi = static_cast<sysy::PhiInst*>(result.valueMap[sourcePhi]);

            if (!targetPhi) {
                std::cout << "[BasicBlockMover] 错误: 找不到PHI节点映射" << std::endl;
                continue;
            }

            phiCount++;

            // 添加所有incoming关系
            for (int i = 0; i < sourcePhi->getNumIncomings(); ++i) {
                sysy::Value* incomingValue = sourcePhi->getIncomingValue(i);
                sysy::BasicBlock* incomingBlock = sourcePhi->getIncomingBlock(i);

                std::cout << "[BasicBlockMover] 处理PHI incoming[" << i << "]: 原始value="
                          << (incomingValue->hasName() ? incomingValue->getName() : "unnamed")
                          << " (类型:" << static_cast<int>(incomingValue->getKind())
                          << ", 地址:" << incomingValue << ")"
                          << ", 原始block=" << incomingBlock->getName() << std::endl;

                // 映射值和块
                sysy::Value* newValue = nullptr;
                if (result.valueMap.count(incomingValue)) {
                    newValue = result.valueMap[incomingValue];
                    std::cout << "[BasicBlockMover]   -> 找到值映射: "
                              << (newValue->hasName() ? newValue->getName() : "unnamed") << std::endl;
                } else {
                    newValue = incomingValue;
                    std::cout << "[BasicBlockMover]   -> 未找到值映射，使用原值" << std::endl;

                    // 调试：分析这个值到底是什么
                    if (auto* inst = dynamic_cast<sysy::Instruction*>(incomingValue)) {
                        std::cout << "[BasicBlockMover]   -> 这是一个指令，所属基本块: "
                                  << (inst->getParent() ? inst->getParent()->getName() : "无") << std::endl;
                    } else if (auto* arg = dynamic_cast<sysy::Argument*>(incomingValue)) {
                        std::cout << "[BasicBlockMover]   -> 这是一个基本块参数，所属基本块: "
                                  << (arg->getParent() ? arg->getParent()->getName() : "无") << std::endl;
                    } else if (auto* constant = dynamic_cast<sysy::ConstantValue*>(incomingValue)) {
                        std::cout << "[BasicBlockMover]   -> 这是一个常量值" << std::endl;
                    } else {
                        std::cout << "[BasicBlockMover]   -> 这是其他类型的值" << std::endl;
                    }
                }

                sysy::BasicBlock* newBlock = result.blockMap.count(incomingBlock) ?
                                            result.blockMap[incomingBlock] : incomingBlock;

                targetPhi->addIncoming(newValue, newBlock);
                incomingCount++;

                std::cout << "[BasicBlockMover] 最终添加PHI incoming: value="
                          << (newValue->hasName() ? newValue->getName() : "unnamed")
                          << ", block=" << newBlock->getName() << std::endl;
            }
        }
    }

    std::cout << "[BasicBlockMover] 阶段4完成，处理了 " << phiCount << " 个PHI节点，"
              << incomingCount << " 个incoming关系" << std::endl;
    return true;
}

// 阶段5: 处理终止指令的目标块引用
bool fixAllTerminatorTargets(const BasicBlockMoveRequest& request, BasicBlockMoveResult& result) {
    std::cout << "[BasicBlockMover] 阶段5: 处理终止指令..." << std::endl;

    int terminatorCount = 0;

    for (sysy::BasicBlock* sourceBlock : request.blocksToMove) {
        sysy::BasicBlock* targetBlock = result.blockMap[sourceBlock];
        sysy::IRBuilder builder(targetBlock);

        sysy::Instruction* terminator = sourceBlock->getTerminator();
        if (!terminator) continue;

        sysy::Instruction* newTerminator = nullptr;

        switch (terminator->getKind()) {
            case sysy::Value::kBr: {
                auto* brInst = dynamic_cast<sysy::UncondBrInst*>(terminator);
                if (brInst) {
                    sysy::BasicBlock* targetBB = brInst->getBlock();
                    // 如果目标块也被移动了，使用映射后的块
                    sysy::BasicBlock* newTargetBB = result.blockMap.count(targetBB) ?
                                                   result.blockMap[targetBB] : targetBB;
                    std::vector<sysy::Value*> args; // 空参数列表
                    newTerminator = builder.createUncondBrInst(newTargetBB, args);
                }
                break;
            }
            case sysy::Value::kCondBr: {
                auto* condBrInst = dynamic_cast<sysy::CondBrInst*>(terminator);
                if (condBrInst) {
                    sysy::Value* condition = condBrInst->getCondition();
                    sysy::BasicBlock* thenBlock = condBrInst->getThenBlock();
                    sysy::BasicBlock* elseBlock = condBrInst->getElseBlock();

                    // 映射条件值
                    sysy::Value* newCondition = result.valueMap.count(condition) ?
                                               result.valueMap[condition] : condition;

                    // 映射目标块
                    sysy::BasicBlock* newThenBlock = result.blockMap.count(thenBlock) ?
                                                    result.blockMap[thenBlock] : thenBlock;
                    sysy::BasicBlock* newElseBlock = result.blockMap.count(elseBlock) ?
                                                    result.blockMap[elseBlock] : elseBlock;

                    std::vector<sysy::Value*> thenArgs, elseArgs; // 空参数列表
                    newTerminator = builder.createCondBrInst(newCondition, newThenBlock, newElseBlock, thenArgs, elseArgs);
                }
                break;
            }
            case sysy::Value::kReturn: {
                auto* retInst = dynamic_cast<sysy::ReturnInst*>(terminator);
                if (retInst) {
                    if (retInst->hasReturnValue()) {
                        sysy::Value* retValue = retInst->getReturnValue();
                        sysy::Value* newRetValue = result.valueMap.count(retValue) ?
                                                  result.valueMap[retValue] : retValue;
                        newTerminator = builder.createReturnInst(newRetValue);
                    } else {
                        newTerminator = builder.createReturnInst();
                    }
                }
                break;
            }
            default:
                std::cout << "[BasicBlockMover] 警告: 不支持的终止指令类型: "
                          << static_cast<int>(terminator->getKind()) << std::endl;
                break;
        }

        if (newTerminator) {
            result.valueMap[terminator] = newTerminator;
            terminatorCount++;
        }
    }

    std::cout << "[BasicBlockMover] 阶段5完成，处理了 " << terminatorCount << " 个终止指令" << std::endl;
    return true;
}

} // namespace IRpass
