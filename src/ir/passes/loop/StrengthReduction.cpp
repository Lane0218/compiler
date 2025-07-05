#include "ir/passes/loop/LoopOptimization.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include <set>
#include <vector>
#include <map>

namespace IRpass {

// 判断是否为循环计数变量的PHI节点
static bool isInductionPhi(sysy::PhiInst* phi, const std::set<sysy::BasicBlock*>& loopBlocks, 
                          sysy::Value*& initVal, sysy::Value*& stepVal) {
    if (phi->getNumIncomings() != 2) return false;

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
static bool isStrengthReductionCandidate(sysy::Instruction* inst, sysy::Value* loopVar, int& constVal) {
    // 只处理整数乘法
    if (inst->getKind() != sysy::Value::kMul || !inst->getType()->isI32()) return false;
    
    auto* lhs = inst->getOperand(0);
    auto* rhs = inst->getOperand(1);
    
    // 一个是循环变量，一个是常量
    if (lhs == loopVar && rhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(rhs)->getInt();
        return true;
    }
    if (rhs == loopVar && lhs->getKind() == sysy::Value::kConstant) {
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

void StrengthReduction(sysy::Function* function, const std::vector<IRpass::Loop>& loops) {
    for (const auto& loop : loops) {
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
        if (!loopVar) continue;

        // 2. 查找可优化的乘法指令
        std::map<sysy::Instruction*, int> mulInsts;  // 乘法指令 -> 常数
        for (sysy::BasicBlock* block : loop.blocks) {
            for (std::unique_ptr<sysy::Instruction>& instPtr : block->getInstructions()) {
                sysy::Instruction* inst = instPtr.get();
                int constVal = 0;
                if (isStrengthReductionCandidate(inst, loopVar, constVal)) {
                    mulInsts[inst] = constVal;
                }
            }
        }

        // 3. 替换乘法为加法
        for (auto& [mulInst, constVal] : mulInsts) {
            // 在循环前创建初始值: base = init * const
            sysy::BasicBlock* preheader = loop.header->getPredecessors()[0];
            sysy::IRBuilder builder(preheader);
            auto* initMul = builder.createMulInst(initVal, sysy::ConstantValue::get(constVal));
            preheader->getInstructions().insert(--preheader->end(), std::unique_ptr<sysy::Instruction>(initMul));

            // 在循环头创建PHI节点
            auto* newPhi = new sysy::PhiInst(sysy::Type::getI32Type(), loop.header);
            newPhi->addIncoming(initMul, preheader);
            loop.header->getInstructions().insert(loop.header->begin(), std::unique_ptr<sysy::Instruction>(newPhi));

            // 在循环体创建累加: next = curr + (step * const)
            auto* block = mulInst->getParent();
            auto insertPos = std::find_if(block->begin(), block->end(),
                [&](const std::unique_ptr<sysy::Instruction>& i) { return i.get() == mulInst; });
            sysy::IRBuilder builder2(block, insertPos); // 用mulInst位置作为插入点
            auto* stepMul = builder2.createMulInst(stepVal, sysy::ConstantValue::get(constVal));
            auto* addInst = builder2.createAddInst(newPhi, stepMul);
            block->getInstructions().insert(insertPos, std::unique_ptr<sysy::Instruction>(addInst));

            // 更新PHI的循环内值
            newPhi->addIncoming(addInst, block);

            // 替换原乘法使用
            mulInst->replaceAllUsesWith(newPhi);

            // 删除原乘法指令
            block->getInstructions().remove_if([&](const std::unique_ptr<sysy::Instruction>& i) { 
                return i.get() == mulInst; 
            });
        }
    }
}

} // namespace IRpass