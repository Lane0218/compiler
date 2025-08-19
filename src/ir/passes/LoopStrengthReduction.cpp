#include "passes/LoopOptimization.h"
#include "IR.h"
#include "IRBuilder.h"
#include <set>
#include <vector>
#include <map>
#include <iostream>

namespace IRpass {

// 判断是否为循环计数变量的PHI节点
static bool isInductionPhi(sysy::PhiInst* phi, const std::set<sysy::BasicBlock*>& loopBlocks, 
                          sysy::Value*& initVal, sysy::Value*& stepVal) {
    if (phi->getNumIncomings() != 2) {
        return false;
    }

    sysy::Value* loopVal = nullptr;
    for (int i = 0; i < 2; i++) {
        auto* block = phi->getIncomingBlock(i);
        auto* val = phi->getIncomingValue(i);
        
        if (loopBlocks.count(block)) {
            // 循环内值应该是 phi + step
            if (auto* addInst = dynamic_cast<sysy::Instruction*>(val)) {
                if (addInst->getKind() == sysy::Value::kAdd) {
                    if (addInst->getOperand(0) == phi) {
                        stepVal = addInst->getOperand(1);
                        loopVal = val;
                    } else if (addInst->getOperand(1) == phi) {
                        stepVal = addInst->getOperand(0);
                        loopVal = val;
                    }
                }
            }
        } else {
            // 循环外值是初始值
            initVal = val;
        }
    }
    
    return initVal && stepVal && loopVal;
}

// 判断是否可做强度削弱
static bool isStrengthReductionCandidate(
    sysy::Instruction* inst,
    sysy::Value* loopVar,
    int& constVal,
    sysy::Instruction*& loopVarAddInst
) {
    loopVarAddInst = nullptr;
    for (auto& instPtr : inst->getParent()->getInstructions()) {
        auto* candidate = instPtr.get();
        if (candidate->getKind() == sysy::Value::kAdd &&
            (candidate->getOperand(0) == loopVar || candidate->getOperand(1) == loopVar)) {
            loopVarAddInst = candidate;
            break;
        }
    }
    if (!loopVarAddInst) {
        return false;
    }
    
    // 只处理整数乘法
    if (inst->getKind() != sysy::Value::kMul || !inst->getType()->isI32()) {
        return false;
    }
   
    if (inst->getParent() != loopVarAddInst->getParent()) {
        return false;
    }
    auto* lhs = inst->getOperand(0);
    auto* rhs = inst->getOperand(1);
    
    // 只检查是否是纯循环变量，不处理派生值
    auto isLoopVar = [&](sysy::Value* val) -> bool {
        return val == loopVar;
    };
    
    // 一个是纯循环变量，一个是常量
    if (isLoopVar(lhs) && rhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(rhs)->getInt();
        return true;
    }
    if (isLoopVar(rhs) && lhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(lhs)->getInt();
        return true;
    }
    
    return false;
}

// 创建新指令
static sysy::Instruction* createAdd(sysy::BasicBlock* block, sysy::Value* lhs, sysy::Value* rhs) {
    sysy::IRBuilder builder(block);
    return builder.createAddInst(lhs, rhs);
}


sysy::PhiInst* getHeaderPhiIfInput(sysy::Instruction* mulInst, sysy::BasicBlock* header) {
    for (auto& instPtr : header->getInstructions()) {
        auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get());
        if (!phi) break; // PHI一般都在块最前面，遇到非PHI可直接break
        for (int i = 0; i < phi->getNumIncomings(); ++i) {
            if (phi->getIncomingValue(i) == mulInst) {
                return phi;
            }
        }
    }
    return nullptr;
}

void StrengthReduction(sysy::Function* function, const std::vector<IRpass::Loop>& loops) {
    for (size_t loopIdx = 0; loopIdx < loops.size(); ++loopIdx) {
        const auto& loop = loops[loopIdx];
        
        // 1. 识别循环变量（PHI节点）
        sysy::Value* loopVar = nullptr;
        sysy::Value* initVal = nullptr;
        sysy::Value* stepVal = nullptr;
        for (std::unique_ptr<sysy::Instruction>& instPtr : loop.header->getInstructions()) {
            if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                if (isInductionPhi(phi, loop.blocks, initVal, stepVal)) {
                    loopVar = phi;
                    break;
                }
            }
        }
        if (!loopVar) {
            continue;
        }
        // 2. 查找可优化的乘法指令
        std::map<int, std::vector<sysy::Instruction*>> constVal2MulInsts;
        for (sysy::BasicBlock* block : loop.blocks) {
            for (auto& instPtr : block->getInstructions()) {
                int constVal = 0;
                sysy::Instruction* loopVarAddInst = nullptr;
                if (isStrengthReductionCandidate(instPtr.get(), loopVar, constVal, loopVarAddInst)) {
                    constVal2MulInsts[constVal].push_back(instPtr.get());
                }
            }
        }
        
        // 找到preheader - 必须是循环头部的唯一外部前驱
        sysy::BasicBlock* preheader = nullptr;
        std::vector<sysy::BasicBlock*> externalPreds;

        // 收集所有外部前驱
        for (auto* pred : loop.header->getPredecessors()) {
            if (!loop.blocks.count(pred)) {
                externalPreds.push_back(pred);
            }
        }

        // 只有当存在唯一外部前驱时，才将其作为preheader
        if (externalPreds.size() == 1) {
            preheader = externalPreds[0];
        }
        if (!preheader) continue;
        for (auto& [constVal, mulInstList] : constVal2MulInsts) {
            if (mulInstList.empty()) continue;
            
            // 3.1 preheader: 创建 initMul
            auto& preInstList = preheader->getInstructions();
            auto preTermIt = preInstList.end();
            if (!preInstList.empty()) {
                --preTermIt;
            }
            sysy::IRBuilder preheaderBuilder(preheader, preTermIt);
            
            std::map<sysy::BasicBlock*, sysy::Value*> lastReductionValue;

            // 总是创建新的强度削弱PHI节点，不复用现有的
            sysy::Value* accumStart = nullptr;
            sysy::PhiInst* accumPhi = nullptr;

            // 计算初始值：(initVal - stepVal) * constVal
            auto* preInit = preheaderBuilder.createSubInst(initVal, stepVal);
            auto* initMul = preheaderBuilder.createMulInst(preInit, sysy::ConstantValue::get(constVal));
            accumPhi = new sysy::PhiInst(sysy::Type::getI32Type(), loop.header);
            loop.header->getInstructions().push_front(
                std::unique_ptr<sysy::Instruction>(static_cast<sysy::Instruction*>(accumPhi))
            );
            // 先加 preheader 的 incoming
            accumPhi->addIncoming(initMul, preheader);
            accumStart = accumPhi;
            // 3.3 计算步长
            int stepValue = 0;
            if (auto* stepConst = dynamic_cast<sysy::ConstantValue*>(stepVal)) {
                stepValue = stepConst->getInt() * constVal;
            }
            auto* stepValInst = sysy::ConstantValue::get(stepValue);
            // 4. 替换指令并创建加法
            std::set<sysy::Instruction*> toRemove;
            for (auto* mulInst : mulInstList) {
                auto* block = mulInst->getParent();
                if (!block) continue;
                auto& instList = block->getInstructions();
                auto it = instList.begin();
                for (; it != instList.end(); ++it) {
                    if (it->get() == mulInst) break;
                }
                sysy::IRBuilder builder(block, it); // 在 mulInst 位置插入
                auto* addInst = builder.createAddInst(accumStart, stepValInst);
                mulInst->replaceAllUsesWith(addInst);
                toRemove.insert(mulInst);
                lastReductionValue[block] = addInst;
            }
         
            // 2. 所有 addInst 创建完后，再加 latch 的 incoming
            for (auto* latch : loop.latches) {
                assert(lastReductionValue.count(latch));
                accumPhi->addIncoming(lastReductionValue[latch], latch);
            }
            // 7. 批量删除旧指令
            for (auto* inst : toRemove) {
                inst->getParent()->removeInstructionSafe(inst);
            }
            
        }
    }
}

} // namespace IRpass