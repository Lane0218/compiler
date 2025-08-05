#include "passes/IRUtils.h"
#include "Debug.h"
#include <iostream>
#include <string>
#include <unordered_set>
#include <sstream>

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
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[DEBUG] Removing instruction: " + std::to_string(reinterpret_cast<uintptr_t>(inst)) + instName);
    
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
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[DEBUG] Instruction successfully removed from block");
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
    
    // 从临时块中移除指令并设置父块为 nullptr
    tempBlock->getInstructions().pop_back();
    newInst->setParent(nullptr);
    
    return std::unique_ptr<sysy::Instruction>(newInst);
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

// 克隆指令到指定位置
void cloneInstructionsAt(sysy::BasicBlock* src, sysy::BasicBlock* dst,
                         std::list<std::unique_ptr<sysy::Instruction>>::iterator insertPos,
                         std::map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!src || !dst) return;

    // 创建一个临时的IRBuilder来创建指令
    sysy::IRBuilder builder(dst);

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
            default:
                continue;
        }
        if (newInst) {
            // 从基本块末尾移除刚创建的指令
            auto& instructions = dst->getInstructions();
            auto lastInst = std::move(instructions.back());
            instructions.pop_back();

            // 插入到指定位置
            instructions.insert(insertPos, std::move(lastInst));
            valueMap[inst.get()] = newInst;
        }
    }
}

// 安全删除基本块（从SCCP移植过来的成熟实现）
void removeBasicBlockSafe(sysy::BasicBlock* block) {
    if (!block) return;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 删除基本块: " + block->getName());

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
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 预清理: 从phi节点中移除要删除基本块的引用: " +
                                           getNameOrPtr(phi) + " -> " + block->getName());

                            // 检查是否是自引用的情况
                            sysy::Value* incomingValue = phi->getIncomingValue(i);
                            if (incomingValue == phi) {
                                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 检测到自引用phi节点，特殊处理: " + getNameOrPtr(phi));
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
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 预清理后phi节点变为空，删除: " + getNameOrPtr(phi));
                // 删除空的phi节点
                phi->dropAllUses();
                if (phi->getParent()) {
                    phi->getParent()->removeInstructionSafe(phi);
                }
            } else if (phi->getNumIncomings() == 1) {
                // 如果phi节点只有一个incoming，可以用该值替换整个phi节点
                sysy::Value* singleValue = phi->getIncomingValue(0);
                if (singleValue && singleValue != phi) {
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 预清理后phi节点只有一个incoming，替换: " +
                                    getNameOrPtr(phi) + " -> " + getNameOrPtr(singleValue));

                    // 检查是否会形成循环引用
                    bool hasCircularRef = false;
                    for (auto use : phi->getUses()) {
                        if (use->getUser() == singleValue) {
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 检测到循环引用，保持phi节点不变: " + getNameOrPtr(phi));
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
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 条件跳转的两个分支都指向要删除的块，转换为无条件跳转");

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
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 条件跳转的 then 分支指向要删除的块，转换为无条件跳转到 else 分支");

                pred->removeInstructionSafe(terminator);
                sysy::IRBuilder builder(pred);
                builder.createUncondBrInst(elseBlock,{});

                // 更新 CFG：pred 现在只跳转到 elseBlock
                pred->removeSuccessor(block); // 移除到 block 的连接

            } else if (elseBlock == block) {
                // else 分支指向要删除的块，转换为无条件跳转到 then 分支
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 条件跳转的 else 分支指向要删除的块，转换为无条件跳转到 then 分支");

                pred->removeInstructionSafe(terminator);
                sysy::IRBuilder builder(pred);
                builder.createUncondBrInst(thenBlock,{});

                // 更新 CFG：pred 现在只跳转到 thenBlock
                pred->removeSuccessor(block); // 移除到 block 的连接
            }

        } else if (auto* br = dynamic_cast<sysy::UncondBrInst*>(terminator)) {
            // 无条件跳转指向要删除的块
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 发现无条件跳转指向要删除的块: " +
                            pred->getName() + " -> " + block->getName());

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

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 成功删除基本块: " + block->getName());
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
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 检测到自引用phi节点，特殊处理: " + getNameOrPtr(phi));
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

                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 从 phi 节点移除不可达分支: " +
                                block->getName() + " -> " + pred->getName());

                // 检查 phi 节点是否还有操作数
                if (phi->getNumIncomings() == 0) {
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] phi 节点没有操作数了，标记删除: " + phi->getName());
                    phisToRemove.insert(phi);
                } else if (phi->getNumIncomings() == 1) {
                    // 如果 phi 节点只有一个操作数，可以用该操作数替换整个 phi 节点
                    sysy::Value* singleValue = phi->getIncomingValue(0);
                    std::string singleName = getNameOrPtr(singleValue);
                    std::string phiName = getNameOrPtr(phi);

                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] phi 节点" + phiName + "只有一个操作数，用 " + singleName + " 替换");
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 调试: phi指针=" + std::to_string(reinterpret_cast<uintptr_t>(phi)) + " singleValue指针=" + std::to_string(reinterpret_cast<uintptr_t>(singleValue)));

                    // 检查是否是自引用
                    if (singleValue == phi) {
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 检测到自引用，phi节点" + phiName + "引用自己，标记删除");
                        phisToRemove.insert(phi);
                    } else {
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 执行替换操作");

                        // 检查是否会形成循环引用
                        bool hasCircularRef = false;
                        for (auto use : phi->getUses()) {
                            if (use->getUser() == singleValue) {
                                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 检测到循环引用: phi -> singleValue -> phi，跳过替换和删除");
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
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[IRUtils] 保持循环引用的phi节点不变: " + phiName);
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

} // namespace IRpass
