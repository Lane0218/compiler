#include "LoopLICM.h"
#include "analysis/LoopAnalysis.h"
#include "IR.h"
#include "IRBuilder.h"
#include <set>
#include <vector>
#include <queue>

namespace IRpass {

// 评估指令的外提收益
static int getHoistBenefit(sysy::Instruction* inst) {
    switch (inst->getKind()) {
        // 高收益：复杂运算
        case sysy::Value::kDiv:
        case sysy::Value::kRem:
        case sysy::Value::kFDiv:
        case sysy::Value::kFRem:
            return 10; // 除法和取模运算很昂贵

        case sysy::Value::kMul:
        case sysy::Value::kFMul:
            return 5; // 乘法运算中等昂贵

        case sysy::Value::kFtoI:
        case sysy::Value::kIToF:
            return 3; // 类型转换有一定成本

        // 中等收益：简单算术
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kFAdd:
        case sysy::Value::kFSub:
            return 2;

        // 低收益：比较指令（执行很快，但在循环展开后收益更小）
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
        case sysy::Value::kFCmpGE:
            return 1; // 比较指令收益很小

        default:
            return 0; // 其他指令不外提
    }
}

// 评估指令的外提成本（寄存器压力）
static int getHoistCost(sysy::Instruction* inst) {
    // 基础成本：每个外提的指令都会占用一个寄存器
    int cost = 1;

    // 如果指令有多个使用者，成本降低（因为避免了重复计算）
    int useCount = 0;
    for (auto* use : inst->getUses()) {
        if (use && use->getUser()) useCount++;
    }

    if (useCount > 1) {
        cost = 1; // 多次使用，外提收益大
    } else if (useCount == 1) {
        cost = 2; // 只使用一次，外提收益小
    } else {
        cost = 10; // 没有使用者，不应该外提
    }

    return cost;
}

// 判断是否值得外提
static bool isProfitableToHoist(sysy::Instruction* inst, int loopDepth = 1) {
    int benefit = getHoistBenefit(inst) * loopDepth; // 循环嵌套越深，收益越大
    int cost = getHoistCost(inst);

    return benefit > cost;
}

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
    for (int i = 0; i < inst->getNumOperands(); ++i) {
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
static sysy::Instruction* cloneInstruction(sysy::Instruction* inst, sysy::BasicBlock* targetBlock, sysy::BasicBlock::iterator insertPos) {
    if (!inst || !targetBlock) return nullptr;
    
    sysy::IRBuilder builder(targetBlock, insertPos);
    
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

// 检查指令是否可以安全外提（所有操作数都在循环外定义）
static bool canSafelyHoist(sysy::Instruction* inst, const std::set<sysy::BasicBlock*>& loopBlocks) {
    for (int i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (!op) continue;

        // 如果操作数是指令，检查其定义位置
        if (auto* defInst = dynamic_cast<sysy::Instruction*>(op)) {
            sysy::BasicBlock* defBlock = defInst->getParent();

            // 如果操作数定义在当前循环内，则不能外提
            if (loopBlocks.count(defBlock)) {
                return false;
            }
        }
    }

    return true;
}

// 计算循环嵌套深度
static int getLoopDepth(const sysy::BasicBlock* block, const std::vector<IRpass::Loop>& loops) {
    int depth = 0;
    for (const auto& loop : loops) {
        if (loop.blocks.count(const_cast<sysy::BasicBlock*>(block))) {
            depth++;
        }
    }
    return depth;
}

// 外提循环不变量
void LICM(sysy::Function* function, const std::vector<IRpass::Loop>& loops) {
    // 按循环嵌套层次从内到外处理（深度优先）
    for (const auto& loop : loops) {
        int loopDepth = getLoopDepth(loop.header, loops);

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
        int hoistedCount = 0;
        const int MAX_HOIST_PER_LOOP = 20; // 限制每个循环最多外提的指令数

        while (changed && hoistedCount < MAX_HOIST_PER_LOOP) {
            changed = false;

            // 收集可外提指令，按收益排序
            std::vector<std::tuple<sysy::BasicBlock*, sysy::Instruction*, int>> candidates;

            for (auto* block : loop.blocks) {
                auto& instList = block->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ++it) {
                    auto* inst = it->get();

                    // 跳过已处理的指令
                    if (!inst || movedInsts.count(inst)) {
                        continue;
                    }

                    if (isLoopInvariant(inst, loop.blocks) && isProfitableToHoist(inst, loopDepth) && canSafelyHoist(inst, loop.blocks)) {
                        int benefit = getHoistBenefit(inst) * loopDepth;
                        candidates.emplace_back(block, inst, benefit);
                    }
                }
            }

            if (candidates.empty()) break;

            // 按收益排序，优先外提高收益指令
            std::sort(candidates.begin(), candidates.end(),
                     [](const auto& a, const auto& b) {
                         return std::get<2>(a) > std::get<2>(b);
                     });

            // 外提到preheader的终结符前
            auto& preList = preheader->getInstructions();
            auto termIt = preList.end();

            // 找到终结符位置
            for (auto it = preList.begin(); it != preList.end(); ++it) {
                if ((*it)->isTerminator()) {
                    termIt = it;
                    break;
                }
            }

            // 插入所有外提的指令到终结符前
            for (auto& [fromBlock, inst, benefit] : candidates) {
                if (hoistedCount >= MAX_HOIST_PER_LOOP) break;

                // 创建指令的副本并插入到正确位置
                sysy::Instruction* newInst = cloneInstruction(inst, preheader, termIt);
                if (!newInst) continue;

                // 替换所有对原指令的引用
                inst->replaceAllUsesWith(newInst);

                // 标记为已移动
                movedInsts.insert(inst);

                // 从原位置删除指令（使用安全的方式）
                fromBlock->removeInstructionSafe(inst);

                changed = true;
                hoistedCount++;
            }
        }
    }
}

} // namespace IRpass
