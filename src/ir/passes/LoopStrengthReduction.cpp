#include "passes/LoopOptimization.h"
#include "IR.h"
#include "IRBuilder.h"
#include <set>
#include <vector>
#include <map>
#include <iostream>

namespace IRpass {

// 前向声明
static bool isPowerOfTwoModulo(sysy::Instruction* inst);
static bool isPowerOfTwoDivision(sysy::Instruction* inst);

// 检查是否是2的幂的模运算
static bool isPowerOfTwoModulo(sysy::Instruction* inst) {
    if (inst->getKind() != sysy::Value::kRem || inst->getNumOperands() != 2) {
        return false;
    }

    auto* divisor = inst->getOperand(1);
    if (auto* constVal = dynamic_cast<sysy::ConstantValue*>(divisor)) {
        int val = constVal->getInt();
        return val > 0 && (val & (val - 1)) == 0; // 检查是否是2的幂
    }
    return false;
}

// 检查是否是2的幂的除法
static bool isPowerOfTwoDivision(sysy::Instruction* inst) {
    if (inst->getKind() != sysy::Value::kDiv || inst->getNumOperands() != 2) {
        return false;
    }

    auto* divisor = inst->getOperand(1);
    if (auto* constVal = dynamic_cast<sysy::ConstantValue*>(divisor)) {
        int val = constVal->getInt();
        return val > 0 && (val & (val - 1)) == 0; // 检查是否是2的幂
    }
    return false;
}

// 判断指令是否适合强度削减
static bool isStrengthReductionTarget(sysy::Instruction* inst) {
    if (!inst->getType()->isI32()) return false;

    // 目前只处理乘法优化，其他优化等IR支持更多指令类型后再添加
    return inst->getKind() == sysy::Value::kMul;
}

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
    int& offset,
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
    
    // 处理多种可优化的运算
    if (!isStrengthReductionTarget(inst)) {
        return false;
    }
   
    if (inst->getParent() != loopVarAddInst->getParent()) {
        return false;
    }
    auto* lhs = inst->getOperand(0);
    auto* rhs = inst->getOperand(1);
    
    // 检查操作数是否是循环变量或其派生值，并返回偏移量
    auto getLoopVarOffset = [&](sysy::Value* val) -> std::pair<bool, int> {
        if (val == loopVar) return {true, 0};  // 纯循环变量，偏移为0

        // 检查是否是循环变量的派生值（加法指令）
        if (auto* addInst = dynamic_cast<sysy::Instruction*>(val)) {
            if (addInst->getKind() == sysy::Value::kAdd) {
                auto* op0 = addInst->getOperand(0);
                auto* op1 = addInst->getOperand(1);

                // 检查 loopVar + constant
                if (op0 == loopVar && op1->getKind() == sysy::Value::kConstant) {
                    int offset = static_cast<sysy::ConstantValue*>(op1)->getInt();
                    return {true, offset};
                }
                // 检查 constant + loopVar
                if (op1 == loopVar && op0->getKind() == sysy::Value::kConstant) {
                    int offset = static_cast<sysy::ConstantValue*>(op0)->getInt();
                    return {true, offset};
                }
            }
        }
        return {false, 0};
    };

    // 检查左操作数是否是循环变量或派生值，右操作数是常量
    auto [isLhsLoopVar, lhsOffset] = getLoopVarOffset(lhs);
    if (isLhsLoopVar && rhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(rhs)->getInt();
        offset = lhsOffset;
        // 过滤掉倍数为0的情况，因为 i*0 总是0，不需要强度削弱
        if (constVal == 0) return false;
        return true;
    }

    // 检查右操作数是否是循环变量或派生值，左操作数是常量
    auto [isRhsLoopVar, rhsOffset] = getLoopVarOffset(rhs);
    if (isRhsLoopVar && lhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(lhs)->getInt();
        offset = rhsOffset;
        // 过滤掉倍数为0的情况，因为 i*0 总是0，不需要强度削弱
        if (constVal == 0) return false;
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
        std::map<std::pair<int,int>, std::vector<sysy::Instruction*>> constValOffset2MulInsts;
        for (sysy::BasicBlock* block : loop.blocks) {
            for (auto& instPtr : block->getInstructions()) {
                int constVal = 0;
                int offset = 0;
                sysy::Instruction* loopVarAddInst = nullptr;
                if (isStrengthReductionCandidate(instPtr.get(), loopVar, constVal, offset, loopVarAddInst)) {
                    constValOffset2MulInsts[{constVal, offset}].push_back(instPtr.get());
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
        for (auto& [constValOffset, mulInstList] : constValOffset2MulInsts) {
            if (mulInstList.empty()) continue;

            int constVal = constValOffset.first;
            int offset = constValOffset.second;

            // 3.1 preheader: 创建初始值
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

            // 计算初始值：(initVal - stepVal + offset) * constVal
            // 第一步：计算 initVal - stepVal
            auto* preInit = preheaderBuilder.createSubInst(initVal, stepVal);

            // 第二步：如果有offset，处理 preInit + offset
            sysy::Value* baseValue = preInit;
            if (offset != 0) {
                if (offset > 0) {
                    baseValue = preheaderBuilder.createAddInst(preInit, sysy::ConstantValue::get(offset));
                } else {
                    baseValue = preheaderBuilder.createSubInst(preInit, sysy::ConstantValue::get(-offset));
                }
            }

            // 第三步：计算 baseValue * constVal
            auto* initMul = preheaderBuilder.createMulInst(baseValue, sysy::ConstantValue::get(constVal));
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

// 优化模运算 (x % 2 -> x & 1)
// 注意：当前IR不支持位运算指令，暂时跳过此优化
static bool optimizeModulo(sysy::Instruction* inst) {
    if (!isPowerOfTwoModulo(inst)) return false;

    // TODO: 当IR支持位运算指令时，实现 x % 2 -> x & 1 的优化
    std::cout << "[StrengthReduction] 发现可优化的模运算，但IR暂不支持位运算指令" << std::endl;
    return false;
}

// 优化除法运算 (x / 2 -> x >> 1)
// 注意：当前IR不支持移位指令，暂时跳过此优化
static bool optimizeDivision(sysy::Instruction* inst) {
    if (!isPowerOfTwoDivision(inst)) return false;

    // TODO: 当IR支持移位指令时，实现 x / 2 -> x >> 1 的优化
    std::cout << "[StrengthReduction] 发现可优化的除法运算，但IR暂不支持移位指令" << std::endl;
    return false;
}

} // namespace IRpass