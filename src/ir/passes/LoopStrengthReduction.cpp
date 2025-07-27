#include "ir/passes/LoopOptimization.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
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
    
    // 检查操作数是否是循环变量或其派生值
    auto isLoopVarOrDerivative = [&](sysy::Value* val) -> bool {
        if (val == loopVar) return true;
        
        // 检查是否是循环变量的派生值（加法指令）
        if (auto* addInst = dynamic_cast<sysy::Instruction*>(val)) {
            if (addInst->getKind() == sysy::Value::kAdd) {
                auto* op0 = addInst->getOperand(0);
                auto* op1 = addInst->getOperand(1);
                if ((op0 == loopVar && op1->getKind() == sysy::Value::kConstant) ||
                    (op1 == loopVar && op0->getKind() == sysy::Value::kConstant)) {
                    return true;
                }
            }
        }
        return false;
    };
    
    // 一个是循环变量或其派生值，一个是常量
    if (isLoopVarOrDerivative(lhs) && rhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(rhs)->getInt();
        return true;
    }
    if (isLoopVarOrDerivative(rhs) && lhs->getKind() == sysy::Value::kConstant) {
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
        
        // 找到preheader
        sysy::BasicBlock* preheader = nullptr;
        for (auto* pred : loop.header->getPredecessors()) {
            if (!loop.blocks.count(pred)) {
                preheader = pred;
                break;
            }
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

            sysy::PhiInst* headerPhi = nullptr;
            if (!mulInstList.empty()) {
                headerPhi = getHeaderPhiIfInput(mulInstList.front(), loop.header);
            }
            sysy::Value* accumStart = nullptr;
            sysy::PhiInst* accumPhi = nullptr; // 提前声明
            if (!headerPhi) {
                // 计算 (initVal - stepVal) * k
                auto* preInit = preheaderBuilder.createSubInst(initVal, stepVal);
                auto* initMul = preheaderBuilder.createMulInst(preInit, sysy::ConstantValue::get(constVal));
                accumPhi = new sysy::PhiInst(sysy::Type::getI32Type(), loop.header);
                loop.header->getInstructions().push_front(
                    std::unique_ptr<sysy::Instruction>(static_cast<sysy::Instruction*>(accumPhi))
                );
                // 先加 preheader 的 incoming
                accumPhi->addIncoming(initMul, preheader);
                accumStart = accumPhi;
            } else {
                // 复用已有PHI
                accumStart = headerPhi;
                lastReductionValue[loop.header] = headerPhi;
            }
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
            if (!headerPhi) {
                for (auto* latch : loop.latches) {
                    assert(lastReductionValue.count(latch));
                    accumPhi->addIncoming(lastReductionValue[latch], latch);
                }
            }
            // 7. 批量删除旧指令
            for (auto* inst : toRemove) {
                inst->getParent()->removeInstructionSafe(inst);
            }
            
        }
    }
}

} // namespace IRpass