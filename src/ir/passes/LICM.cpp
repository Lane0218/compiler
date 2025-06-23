#include "ir/passes/LICM.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include <set>
#include <vector>
#include <queue>
#include "ir/passes/LoopOptimization.h"

namespace IRpass {

// 判断inst是否为循环不变量
static bool isLoopInvariant(sysy::Instruction* inst, const std::set<sysy::BasicBlock*>& loopBlocks) {
    // 1. 只处理无副作用的普通指令（不处理store/call/branch等）
    if (inst->getKind() == sysy::Value::kStore ||
        inst->getKind() == sysy::Value::kCall ||
        inst->getKind() == sysy::Value::kAlloca ||
        inst->getKind() == sysy::Value::kLoad ||
        inst->getKind() == sysy::Value::kGetElementPtr ||
        inst->getKind() == sysy::Value::kPhi ||
        inst->isTerminator()) return false;
    
    // 2. 检查所有操作数是否都在循环外定义
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (!op) continue;
        
        // 如果是常量，则安全
        if (op->getKind() == sysy::Value::kConstant) {
            continue;
        }
        
        // 如果是全局变量，则安全
        if (op->getKind() == sysy::Value::kGlobal) {
            continue;
        }
        
        // 如果是参数，则安全
        if (op->getKind() == sysy::Value::kArgument) {
            continue;
        }
        
        // 如果是指令，检查其定义块是否在循环外
        if (auto* def = dynamic_cast<sysy::Instruction*>(op)) {
            // 特殊处理Phi指令：Phi指令本身在循环头，但它的incoming values可能来自循环外
            if (def->getKind() == sysy::Value::kPhi) {
                // 检查Phi指令的所有incoming values是否都来自循环外
                auto* phi = dynamic_cast<sysy::PhiInst*>(def);
                if (phi) {
                    bool allFromOutside = true;
                    for (int j = 0; j < phi->getNumIncomings(); ++j) {
                        auto* incomingValue = phi->getIncomingValue(j);
                        auto* incomingBlock = phi->getIncomingBlock(j);
                        
                        // 如果incoming block在循环外，且incoming value是循环不变量，则安全
                        if (loopBlocks.count(incomingBlock) == 0) {
                            // incoming block在循环外，检查value是否安全
                            if (incomingValue->getKind() == sysy::Value::kConstant ||
                                incomingValue->getKind() == sysy::Value::kGlobal ||
                                incomingValue->getKind() == sysy::Value::kArgument) {
                                continue; // 安全
                            }
                            // 如果incoming value是指令，需要递归检查
                            if (auto* incomingInst = dynamic_cast<sysy::Instruction*>(incomingValue)) {
                                if (loopBlocks.count(incomingInst->getParent()) == 0) {
                                    continue; // 在循环外定义，安全
                                }
                            }
                        }
                        allFromOutside = false;
                        break;
                    }
                    if (allFromOutside) {
                        continue; // Phi指令的所有incoming values都来自循环外
                    }
                }
            }
            
            // 普通指令：检查是否在循环内定义
            if (loopBlocks.count(def->getParent())) {
                return false; // 操作数在循环内定义，不是循环不变量
            }
        }
    }
    return true;
}

// 创建指令的副本
static sysy::Instruction* cloneInstruction(sysy::Instruction* inst, sysy::BasicBlock* targetBlock) {
    if (!inst || !targetBlock) return nullptr;
    
    sysy::IRBuilder builder(targetBlock, targetBlock->end());
    
    // 根据指令类型创建副本
    switch (inst->getKind()) {
        case sysy::Value::kAdd:
            return builder.createAddInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kSub:
            return builder.createSubInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kMul:
            return builder.createMulInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kDiv:
            return builder.createDivInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kRem:
            return builder.createRemInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpEQ:
            return builder.createICmpEQInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpNE:
            return builder.createICmpNEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpLT:
            return builder.createICmpLTInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpGT:
            return builder.createICmpGTInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpLE:
            return builder.createICmpLEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kICmpGE:
            return builder.createICmpGEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFAdd:
            return builder.createFAddInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFSub:
            return builder.createFSubInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFMul:
            return builder.createFMulInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFDiv:
            return builder.createFDivInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFRem:
            return builder.createBinaryInst(sysy::Value::kFRem, sysy::Type::getFloatType(), 
                                          inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpEQ:
            return builder.createFCmpEQInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpNE:
            return builder.createFCmpNEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpLT:
            return builder.createFCmpLTInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpGT:
            return builder.createFCmpGTInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpLE:
            return builder.createFCmpLEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kFCmpGE:
            return builder.createFCmpGEInst(inst->getOperand(0), inst->getOperand(1), inst->getName());
        case sysy::Value::kNeg:
            return builder.createNegInst(inst->getOperand(0), inst->getName());
        case sysy::Value::kNot:
            return builder.createNotInst(inst->getOperand(0), inst->getName());
        case sysy::Value::kFNeg:
            return builder.createFNegInst(inst->getOperand(0), inst->getName());
        case sysy::Value::kFtoI:
            return builder.createFtoIInst(inst->getOperand(0), inst->getName());
        case sysy::Value::kIToF:
            return builder.createItoFInst(inst->getOperand(0), inst->getName());
        case sysy::Value::kZext:
            return builder.createZextInst(inst->getOperand(0), inst->getType());
        default:
            return nullptr; // 不支持的类型
    }
}

// 外提循环不变量
void LICM(sysy::Function* function, const std::vector<IRpass::Loop>& loops) {
    for (const auto& loop : loops) {
        // 找到循环前驱块（preheader）
        sysy::BasicBlock* preheader = nullptr;
        for (auto* pred : loop.header->getPredecessors()) {
            if (!loop.blocks.count(pred)) {
                preheader = pred;
                break;
            }
        }
        if (!preheader) continue;
        
        // 使用迭代的方式处理循环不变量
        bool changed = true;
        std::set<sysy::Instruction*> movedInsts;
        
        while (changed) {
            changed = false;
            
            // 收集可外提指令
            std::vector<std::pair<sysy::BasicBlock*, sysy::Instruction*>> toMove;
            
            for (auto* block : loop.blocks) {
                auto& instList = block->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ) {
                    auto* inst = it->get();
                    
                    // 跳过已处理的指令
                    if (!inst || movedInsts.count(inst)) {
                        ++it;
                        continue;
                    }
                    
                    if (isLoopInvariant(inst, loop.blocks)) {
                        toMove.emplace_back(block, inst);
                        ++it;
                    } else {
                        ++it;
                    }
                }
            }
            
            if (toMove.empty()) break;
            
            // 外提到preheader末尾（终结符前）
            auto& preList = preheader->getInstructions();
            auto termIt = preList.end();
            
            // 找到终结符位置
            for (auto it = preList.begin(); it != preList.end(); ++it) {
                if ((*it)->isTerminator()) {
                    termIt = it;
                    break;
                }
            }
            
            // 插入所有外提的指令
            for (auto& [fromBlock, inst] : toMove) {
                // 创建指令的副本
                sysy::Instruction* newInst = cloneInstruction(inst, preheader);
                if (!newInst) continue;
                
                // 替换所有对原指令的引用
                inst->replaceAllUsesWith(newInst);
                
                // 标记为已移动
                movedInsts.insert(inst);
                
                // 从原位置删除指令（使用安全的方式）
                auto& fromList = fromBlock->getInstructions();
                for (auto it = fromList.begin(); it != fromList.end(); ++it) {
                    if (it->get() == inst) {
                        fromList.erase(it);
                        break;
                    }
                }
                
                changed = true;
            }
        }
    }
}

} // namespace IRpass
