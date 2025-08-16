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

// 前向声明
static sysy::Value* traceToConstantInitValue(sysy::Value* value);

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

// 归纳变量分析函数（借用LoopUnroll思路，不依赖latch概念）
InductionVariableInfo analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi) {
    InductionVariableInfo info;

    if (!loop || !phi || !loop->header) {
        return info;
    }

    info.phi = phi;
    std::cout << "[IRUtils] 分析PHI节点: " << phi->getName() << std::endl;

    // 步骤1：检查这个PHI是否在循环头的比较指令中使用
    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                // 检查PHI是否在比较指令中使用
                if (cmp->getOperand(0) == phi || cmp->getOperand(1) == phi) {
                    info.cmpInst = cmp;
                    std::cout << "[IRUtils]   PHI在比较指令中使用" << std::endl;

                    // 找到边界值（比较指令的另一个操作数）
                    for (int i = 0; i < cmp->getNumOperands(); ++i) {
                        if (cmp->getOperand(i) != phi) {
                            info.boundValue = cmp->getOperand(i);
                            std::cout << "[IRUtils]   找到边界值: " << info.boundValue->getName() << std::endl;
                            break;
                        }
                    }
                }
            }
        }
    }

    // 步骤2：分析PHI节点的incoming值，寻找初值和步长模式
    for (int i = 0; i < phi->getNumIncomings(); ++i) {
        sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
        sysy::Value* incomingValue = phi->getIncomingValue(i);

        std::cout << "[IRUtils]   incoming " << i << " 来自块: " << incomingBlock->getName() << std::endl;

        // 检查是否来自循环外（preheader）
        if (loop->blocks.find(incomingBlock) == loop->blocks.end()) {
            // 来自循环外的是初值
            info.initValue = incomingValue;
            std::cout << "[IRUtils]   找到初值来自循环外: " << incomingBlock->getName() << std::endl;
        } else {
            // 来自循环内的，分析是否是步长模式
            if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(incomingValue)) {
                info.stepInst = binOp;
                std::cout << "[IRUtils]   分析步长指令: " << binOp->getName() << std::endl;

                if (binOp->getKind() == sysy::Value::kAdd) {
                    // 检查是否是 phi + constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        std::cout << "[IRUtils]   找到步长常数（phi + const）" << std::endl;
                    } else if (binOp->getOperand(1) == phi && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(0);
                        std::cout << "[IRUtils]   找到步长常数（const + phi）" << std::endl;
                    }
                } else if (binOp->getKind() == sysy::Value::kSub) {
                    // 检查是否是 phi - constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        std::cout << "[IRUtils]   找到步长常数（phi - const）" << std::endl;
                    }
                }
            }
        }
    }

    // 验证归纳变量的有效性
    info.isValid = (info.phi != nullptr &&
                   info.initValue != nullptr &&
                   info.stepValue != nullptr &&
                   info.cmpInst != nullptr &&
                   info.boundValue != nullptr);

    // 添加调试信息
    if (!info.isValid) {
        std::cout << "[IRUtils] 归纳变量分析失败，PHI: " << (info.phi ? info.phi->getName() : "null") << std::endl;
        std::cout << "[IRUtils]   - initValue: " << (info.initValue ? info.initValue->getName() : "null") << std::endl;
        std::cout << "[IRUtils]   - stepValue: " << (info.stepValue ? info.stepValue->getName() : "null") << std::endl;
        std::cout << "[IRUtils]   - stepInst: " << (info.stepInst ? info.stepInst->getName() : "null") << std::endl;
        std::cout << "[IRUtils]   - cmpInst: " << (info.cmpInst ? info.cmpInst->getName() : "null") << std::endl;
        std::cout << "[IRUtils]   - boundValue: " << (info.boundValue ? info.boundValue->getName() : "null") << std::endl;
    }

    return info;
}

LoopInstructionInfo analyzeLoopInstructions(Loop* loop) {
    LoopInstructionInfo info;

    if (!loop || !loop->header) {
        return info;
    }

    // 分析循环头中的PHI节点
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 尝试分析为归纳变量
            InductionVariableInfo ivInfo = analyzeInductionVariable(loop, phi);
            if (ivInfo.isValid) {
                info.inductionVars.push_back(ivInfo);
            } else {
                info.otherPhis.push_back(phi);
            }
        }
    }

    // 收集循环体中的所有指令
    for (auto* block : loop->blocks) {
        if (block != loop->header) {  // 排除循环头
            for (auto& inst : block->getInstructions()) {
                info.bodyInsts.push_back(inst.get());
            }
        }
    }

    info.isValid = !info.inductionVars.empty();
    return info;
}

// 循环交换时的归纳变量处理函数
bool swapInductionVariables(const LoopInstructionInfo& outerInfo,
                           const LoopInstructionInfo& innerInfo,
                           sysy::BasicBlock* outerHeader,
                           sysy::BasicBlock* innerHeader) {

    if (!outerInfo.isValid || !innerInfo.isValid ||
        !outerHeader || !innerHeader) {
        return false;
    }

    std::cout << "[LoopInterchange] 开始交换归纳变量" << std::endl;
    std::cout << "[LoopInterchange] 外层循环归纳变量数量: " << outerInfo.inductionVars.size() << std::endl;
    std::cout << "[LoopInterchange] 内层循环归纳变量数量: " << innerInfo.inductionVars.size() << std::endl;

    // 创建值映射表，用于更新指令中的操作数
    std::map<sysy::Value*, sysy::Value*> valueMap;

    // 交换归纳变量的边界值
    for (const auto& outerIV : outerInfo.inductionVars) {
        for (const auto& innerIV : innerInfo.inductionVars) {
            // 交换比较指令中的边界值
            if (outerIV.cmpInst && innerIV.cmpInst) {
                // 找到比较指令中的边界值操作数位置
                for (int i = 0; i < outerIV.cmpInst->getNumOperands(); ++i) {
                    if (outerIV.cmpInst->getOperand(i) == outerIV.boundValue) {
                        // 暂存原边界值
                        sysy::Value* tempBound = outerIV.boundValue;

                        // 交换边界值
                        outerIV.cmpInst->setOperand(i, innerIV.boundValue);

                        // 在内层循环中找到对应位置并设置
                        for (int j = 0; j < innerIV.cmpInst->getNumOperands(); ++j) {
                            if (innerIV.cmpInst->getOperand(j) == innerIV.boundValue) {
                                innerIV.cmpInst->setOperand(j, tempBound);
                                break;
                            }
                        }
                        break;
                    }
                }
            }
        }
    }

    // 更新PHI节点的incoming关系
    // 这部分需要根据新的控制流结构来调整PHI节点的incoming blocks

    std::cout << "[LoopInterchange] 归纳变量交换完成" << std::endl;
    return true;
}

// 追溯到真正的初值（递归追溯PHI节点）
static sysy::Value* traceToConstantInitValue(sysy::Value* value) {
    if (!value) {
        return nullptr;
    }

    // 如果已经是常量，直接返回
    if (auto* constant = dynamic_cast<sysy::ConstantValue*>(value)) {
        return constant;
    }

    // 如果是PHI节点，需要递归追溯其初值
    if (auto* phi = dynamic_cast<sysy::PhiInst*>(value)) {
        // 查找来自循环外部的初值（通常是第一个incoming，来自preheader）
        for (int i = 0; i < phi->getNumIncomings(); ++i) {
            sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
            sysy::Value* incomingValue = phi->getIncomingValue(i);

            // 通常第一个incoming是来自循环外部的初值
            // 或者我们可以通过块名判断（entry, preheader等）
            if (incomingBlock && (incomingBlock->getName() == "entry" ||
                                 incomingBlock->getName().find("preheader") != std::string::npos ||
                                 i == 0)) {  // 简单策略：取第一个incoming作为初值
                return traceToConstantInitValue(incomingValue);  // 递归追溯
            }
        }

        // 如果没有找到明确的初值分支，返回第一个incoming
        if (phi->getNumIncomings() > 0) {
            return traceToConstantInitValue(phi->getIncomingValue(0));
        }
    }

    // 如果是指令，尝试追溯
    if (auto* inst = dynamic_cast<sysy::Instruction*>(value)) {
        // 对于简单的赋值或加载指令，继续追溯
        if (inst->getKind() == sysy::Value::kLoad) {
            // 这是一个load指令，我们需要找到对应的store
            // 但这比较复杂，暂时返回常量0作为默认值
            return sysy::ConstantValue::get(0);
        }

        // 对于其他指令，检查操作数是否有常量
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            auto* operand = inst->getOperand(i);
            if (auto* constant = dynamic_cast<sysy::ConstantValue*>(operand)) {
                return constant;
            }
        }
    }

    // 如果无法追溯到常量，返回常量0作为默认值
    return sysy::ConstantValue::get(0);
}

} // namespace IRpass
