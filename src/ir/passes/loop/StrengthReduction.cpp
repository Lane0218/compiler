#include "ir/passes/loop/LoopOptimization.h"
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
    std::cout << "      检查是否为循环变量PHI..." << std::endl;
    
    if (phi->getNumIncomings() != 2) {
        std::cout << "        入边数不是2，跳过" << std::endl;
        return false;
    }

    sysy::Value* loopVal = nullptr;
    for (int i = 0; i < 2; i++) {
        auto* block = phi->getIncomingBlock(i);
        auto* val = phi->getIncomingValue(i);
        std::cout << "        检查入边 " << i << ": 块=" << block->getName() 
                  << ", 值=" << val->getName() << std::endl;
        
        if (loopBlocks.count(block)) {
            std::cout << "          块在循环内" << std::endl;
            // 循环内值应该是 phi + step
            if (auto* addInst = dynamic_cast<sysy::Instruction*>(val)) {
                std::cout << "          值是指令: " << addInst->getName() << " (类型=" << addInst->getKind() << ")" << std::endl;
                if (addInst->getKind() == sysy::Value::kAdd) {
                    std::cout << "          是加法指令" << std::endl;
                    if (addInst->getOperand(0) == phi) {
                        stepVal = addInst->getOperand(1);
                        loopVal = val;
                        std::cout << "          左操作数是PHI，右操作数是步长: " << stepVal->getName() << std::endl;
                    } else if (addInst->getOperand(1) == phi) {
                        stepVal = addInst->getOperand(0);
                        loopVal = val;
                        std::cout << "          右操作数是PHI，左操作数是步长: " << stepVal->getName() << std::endl;
                    } else {
                        std::cout << "          操作数不匹配PHI" << std::endl;
                    }
                } else {
                    std::cout << "          不是加法指令" << std::endl;
                }
            } else {
                std::cout << "          值不是指令" << std::endl;
            }
        } else {
            std::cout << "          块在循环外，作为初始值" << std::endl;
            // 循环外值是初始值
            initVal = val;
        }
    }
    
    bool result = initVal && stepVal && loopVal;
    std::cout << "        结果: initVal=" << (initVal ? initVal->getName() : "null")
              << ", stepVal=" << (stepVal ? stepVal->getName() : "null")
              << ", loopVal=" << (loopVal ? loopVal->getName() : "null")
              << " -> " << (result ? "true" : "false") << std::endl;
    return result;
}

// 判断是否可做强度削弱
static bool isStrengthReductionCandidate(
    sysy::Instruction* inst,
    sysy::Value* loopVar,
    int& constVal,
    sysy::Instruction*& loopVarAddInst // 新增参数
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
        std::cout << "        没有找到循环变量加法，跳过" << std::endl;
        return false;
    }
    
    // 只处理整数乘法
    if (inst->getKind() != sysy::Value::kMul || !inst->getType()->isI32()) {
        std::cout << "        不是整数乘法指令，跳过" << std::endl;
        return false;
    }
   
    if (inst->getParent() != loopVarAddInst->getParent()) {
        std::cout << "        不在同一块，跳过" << std::endl;
        return false;
    }
    auto* lhs = inst->getOperand(0);
    auto* rhs = inst->getOperand(1);
    
    std::cout << "        左操作数: " << lhs->getName() << " (类型: " << lhs->getKind() << ")" << std::endl;
    std::cout << "        右操作数: " << rhs->getName() << " (类型: " << rhs->getKind() << ")" << std::endl;
    std::cout << "        循环变量: " << loopVar->getName() << std::endl;
    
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
                    std::cout << "        发现循环变量派生值: " << val->getName() << std::endl;
                    return true;
                }
            }
        }
        return false;
    };
    
    // 一个是循环变量或其派生值，一个是常量
    if (isLoopVarOrDerivative(lhs) && rhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(rhs)->getInt();
        std::cout << "        ✓ 匹配: 左操作数是循环变量或其派生值，右操作数是常量 " << constVal << std::endl;
        return true;
    }
    if (isLoopVarOrDerivative(rhs) && lhs->getKind() == sysy::Value::kConstant) {
        constVal = static_cast<sysy::ConstantValue*>(lhs)->getInt();
        std::cout << "        ✓ 匹配: 右操作数是循环变量或其派生值，左操作数是常量 " << constVal << std::endl;
        return true;
    }
    
    std::cout << "        ✗ 不匹配强度削弱条件" << std::endl;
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
                std::cout << "[getHeaderPhiIfInput] 命中循环头PHI: " << phi->getName() << std::endl;
                return phi;
            }
        }
    }
    std::cout << "[getHeaderPhiIfInput] 未找到循环头PHI" << std::endl;
    return nullptr;
}

void StrengthReduction(sysy::Function* function, const std::vector<IRpass::Loop>& loops) {
    std::cout << "[StrengthReduction] 开始强度削弱优化，函数: " << function->getName() << std::endl;
    std::cout << "[StrengthReduction] 发现 " << loops.size() << " 个循环" << std::endl;
    for (size_t loopIdx = 0; loopIdx < loops.size(); ++loopIdx) {
        const auto& loop = loops[loopIdx];
        std::cout << "\n[StrengthReduction] 处理循环 " << loopIdx + 1 << ":" << std::endl;
        std::cout << "  - 循环头块: " << loop.header->getName() << std::endl;
        std::cout << "  - 循环块数量: " << loop.blocks.size() << std::endl;
        // 1. 识别循环变量（PHI节点）
        sysy::Value* loopVar = nullptr;
        sysy::Value* initVal = nullptr;
        sysy::Value* stepVal = nullptr;
        std::cout << "  [步骤1] 查找循环变量..." << std::endl;
        for (std::unique_ptr<sysy::Instruction>& instPtr : loop.header->getInstructions()) {
            if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                if (isInductionPhi(phi, loop.blocks, initVal, stepVal)) {
                    loopVar = phi;
                    std::cout << "    ✓ 找到循环变量: " << phi->getName() << std::endl;
                    std::cout << "      初始值: " << (initVal ? initVal->getName() : "null") << std::endl;
                    std::cout << "      步长值: " << (stepVal ? stepVal->getName() : "null") << std::endl;
                    break;
                }
            }
        }
        if (!loopVar) {
            std::cout << "    ✗ 未找到循环变量，跳过此循环" << std::endl;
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
        std::cout << "    总共找到 " << constVal2MulInsts.size() << " 组可优化的乘法指令" << std::endl;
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
            std::cout << "  [步骤3] 优化常量 " << constVal << " 的乘法，共 " << mulInstList.size() << " 个" << std::endl;
            // 3.1 preheader: 创建 initMul
            //sysy::IRBuilder preheaderBuilder(preheader);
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
        std::cout << "  ✓ 循环 " << loopIdx + 1 << " 处理完成" << std::endl;
    }
    std::cout << "\n[StrengthReduction] 强度削弱优化完成" << std::endl;
}

} // namespace IRpass