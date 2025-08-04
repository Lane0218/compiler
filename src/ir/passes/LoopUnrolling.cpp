#include "passes/LoopUnrolling.h"
#include "IR.h" // 假设包含IR相关定义
#include "analysis/LoopAnalysis.h"
#include "IRBuilder.h"
#include "passes/IRUtils.h"
#include "utils/Debug.h"
#include <vector>
#include <unordered_map>
#include <iostream>
#include <cmath>
#include <climits>
#include <set> // Added for std::set

namespace IRpass {

void runLoopUnroll(sysy::Function* function, IRPassInfoManager* passInfo) {
    if (!function || !passInfo) return;
    LoopUnrollContext ctx;
    ctx.run(function, passInfo);
}

void LoopUnrollContext::run(sysy::Function* func, IRPassInfoManager* tp) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 进入 LoopUnrollContext::run");
    // 假设LoopInfo已通过其他Pass计算
    LoopInfo* lpctx = tp ? tp->getLoopInfo(func) : nullptr;
    if (!lpctx) {
        return;
    }
    auto loops = lpctx->getLoops();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 获取到 loops 数量: " + std::to_string(loops.size()));
    // 从内到外处理循环（内层优先）
    for (auto* loop : loops) {
        runInnerToOuter(loop, func);
    }
}

void LoopUnrollContext::runInnerToOuter(Loop* loop, sysy::Function* func) {
    // 输出当前循环头块名
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理循环头块: " + loop->header->getName());
    // 输出子循环信息
    auto& subLoops = loop->getSubLoops();
    if (!subLoops.empty()) {
        std::string subLoopNames = "[LoopUnroll] 子循环: ";
        for (auto* subLoop : subLoops) {
            subLoopNames += subLoop->header->getName() + " ";
        }
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, subLoopNames);
    }
    // 先递归处理所有子循环
    for (auto* subLoop : subLoops) {
        runInnerToOuter(subLoop, func);
    }
    // 再处理当前循环
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 即将处理循环，头块: " + loop->header->getName());
    runOnLoop(loop, func);
}

bool LoopUnrollContext::shouldUnroll(Loop* loop) {
    // 实际实现中考虑循环规模、嵌套深度等启发式规则
    return true; // 简化：总是展开
}

bool LoopUnrollContext::isConstBound(Loop* loop) {
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    if (!header || !latch) return false;
    // 1. 检查条件分支的边界值
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) return false;
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();
    // 判断是否为比较指令
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) return false;
    // 2. 检查latch块中是否有常量步长的加法
    for (auto& instPtr : latch->getInstructions()) {
        auto* binOp = dynamic_cast<sysy::BinaryInst*>(instPtr.get());
        if (binOp && binOp->getKind() == sysy::Value::kAdd) {
            if (binOp->getOperand(0)->getKind() == sysy::Value::kConstant ||
                binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                return true;
            }
        }
    }
    return false;
}

void LoopUnrollContext::runOnLoop(Loop* loop, sysy::Function* func) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理循环，头块: " + loop->header->getName());
    if (!shouldUnroll(loop)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 跳过：不满足展开条件");
        return;
    }
    if (isConstBound(loop)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 常量边界循环，尝试完全/部分展开");
        constUnroll(loop, func);
    } /*else {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 动态边界循环，尝试部分展开");
        dynamicUnroll(loop, func);
    }*/
}

void LoopUnrollContext::constUnroll(Loop* loop, sysy::Function* func) {
    // 1. 获取循环结构信息
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    sysy::BasicBlock* preheader = nullptr;
    for (auto* pred : header->getPredecessors()) {
        if (loop->blocks.count(pred) == 0) {
            preheader = pred;
            break;
        }
    }

    // 调试输出
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] header: " +
                    (header ? header->getName() : "nullptr") + " (" + std::to_string(reinterpret_cast<uintptr_t>(header)) + ")");
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] latch: " +
                    (latch ? latch->getName() : "nullptr") + " (" + std::to_string(reinterpret_cast<uintptr_t>(latch)) + ")");
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] preheader: " +
                    (preheader ? preheader->getName() : "nullptr") + " (" + std::to_string(reinterpret_cast<uintptr_t>(preheader)) + ")");

    sysy::BasicBlock* exit = loop->exits.empty() ? nullptr : *loop->exits.begin();

    // 2. 获取归纳变量、初值、步长、终值、比较类型
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) return;
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) return;
    sysy::PhiInst* iv = nullptr;
    for (auto& instPtr : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            iv = phi;
            break;
        }
    }
    if (!iv) return;
    auto* init = dynamic_cast<sysy::ConstantValue*>(iv->getIncomingValue(0));
    sysy::ConstantValue* step = nullptr;
    for (auto& instPtr : latch->getInstructions()) {
        if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(instPtr.get())) {
            if (binOp->getKind() == sysy::Value::kAdd) {
                if (binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                    step = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
                    break;
                }
            }
        }
    }
    if (!init || !step) return;
    int stride = step->getInt();
    int unrollFactor = getBestUnrollFactor(loop);
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 展开因子: " + std::to_string(unrollFactor));

    
    // 3. 新建主循环头
    std::string newHeaderName = header->getName() + ".unrolled";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 创建新基本块: " + newHeaderName);
    sysy::BasicBlock* newHeader = func->addBasicBlock(newHeaderName);

    // 4. 新归纳变量
    IRBuilder builder(newHeader);
    sysy::PhiInst* newIV = builder.createPhiInst(init->getType());
    newIV->addIncoming(init, preheader);

    // 5. 步长增量
    sysy::ConstantValue* strideIncrement = sysy::ConstantValue::get(stride * unrollFactor);
    sysy::Value* nextIV = builder.createBinaryInst(
        sysy::Instruction::kAdd, newIV->getType(), newIV, strideIncrement
    );

    // 6. 新循环条件 - 暂时不创建，等unrolledBody创建后再处理
    sysy::ConstantValue* endConst = nullptr;
    if (cmp->getOperand(0) == iv && cmp->getOperand(1)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(1));
    } else if (cmp->getOperand(1) == iv && cmp->getOperand(0)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(0));
    }
    if (!endConst) return;

    // 8. 重定向preheader到新循环
    auto* preTerm = preheader->getTerminator();
    for (int i = 0; i < preTerm->getNumOperands(); ++i) {
        if (preTerm->getOperand(i) == header) {
            preTerm->setOperand(i, newHeader);
        }
    }

    std::string blockNames = "[LoopUnroll][Debug] loop->getBlocks() 内容: ";
    for (auto* bb : loop->getBlocks()) {
        blockNames += bb->getName() + " ";
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, blockNames);
    
    // 9. 创建展开后的循环体
    std::string unrolledBodyName = latch->getName() + ".unrolled_body";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 创建新基本块: " + unrolledBodyName);
    sysy::BasicBlock* unrolledBody = func->addBasicBlock(unrolledBodyName);
    
    // 10. 设置newHeader跳转到unrolledBody
    builder.createUncondBrInst(unrolledBody, {});
    IRBuilder bodyBuilder(unrolledBody);

    // 创建展开后的归纳变量
    sysy::PhiInst* unrolledIV = bodyBuilder.createPhiInst(iv->getType());
    unrolledIV->addIncoming(newIV, newHeader);

    // 在每个展开体中创建多个迭代
    std::vector<sysy::BasicBlock*> bodyBlocks;
    for (sysy::BasicBlock* bb : loop->getBlocks()) {
        if (bb != header) {
            bodyBlocks.push_back(bb);
        }
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 循环体基本块数量: " + std::to_string(bodyBlocks.size()));
    std::string bodyBlockNames = "[LoopUnroll][Debug] 循环体基本块列表: ";
    for (auto* bb : bodyBlocks) {
        bodyBlockNames += bb->getName() + " ";
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, bodyBlockNames);
    
    // 为每个展开迭代创建指令
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== 开始循环展开，展开因子: " + std::to_string(unrollFactor) + " =====");
    
    // 为每个迭代创建独立的 valueMap
    std::vector<std::map<sysy::Value*, sysy::Value*>> iterationValueMaps(unrollFactor);
    
    for (int i = 0; i < unrollFactor; i++) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== 展开第 " + std::to_string(i) + " 次 =====");
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] unrolledIV = " + std::to_string(reinterpret_cast<uintptr_t>(unrolledIV)) + ", stride = " + std::to_string(stride));
        
        // 为当前迭代创建归纳变量值
        sysy::Value* iterIV = bodyBuilder.createBinaryInst(
            sysy::Instruction::kAdd, iv->getType(),
            unrolledIV, 
            sysy::ConstantValue::get(i * stride)
        );
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] iterIV = " + std::to_string(reinterpret_cast<uintptr_t>(iterIV)) + " (i = " + std::to_string(i) + ", iv = " + std::to_string(reinterpret_cast<uintptr_t>(unrolledIV)) + ", offset = " + std::to_string(i * stride) + ")");
        
        // 为当前迭代创建值映射
        std::map<sysy::Value*, sysy::Value*>& valueMap = iterationValueMaps[i];
        valueMap[iv] = iterIV;
        
        // 克隆循环体中的每个基本块
        for (sysy::BasicBlock* origBB : bodyBlocks) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 克隆基本块: " + origBB->getName() + " (迭代 " + std::to_string(i) + ")");
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 该基本块指令数量: " + std::to_string(origBB->getInstructions().size()));
            
            std::vector<std::pair<sysy::Instruction*, sysy::Instruction*>> tempPairs;
            
            // 第一阶段：克隆指令
            int instCount = 0;
            for (auto& instPtr : origBB->getInstructions()) {
                if (dynamic_cast<sysy::PhiInst*>(instPtr.get()) || instPtr->isTerminator()) {
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 跳过指令: " + std::to_string(reinterpret_cast<uintptr_t>(instPtr.get())) + " (类型: " + std::to_string(instPtr->getKind()) + ")");
                    continue;
                }
                
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 处理指令 " + std::to_string(instCount) + ": " + std::to_string(reinterpret_cast<uintptr_t>(instPtr.get())) + " (类型: " + std::to_string(instPtr->getKind()) + ")");
                std::unique_ptr<sysy::Instruction> newInst = IRpass::cloneInstruction(instPtr.get());
                if (!newInst) {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 警告：克隆指令失败，跳过");
                    continue;
                }
                sysy::Instruction* newInstRaw = newInst.get();
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 克隆指令: " + std::to_string(reinterpret_cast<uintptr_t>(instPtr.get())) + " -> " + std::to_string(reinterpret_cast<uintptr_t>(newInstRaw)) + " (迭代 " + std::to_string(i) + ", 指令 " + std::to_string(instCount) + ")");
                
                // 先插入指令到unrolledBody，然后再存储指针
                unrolledBody->getInstructions().push_back(std::move(newInst));
                // 设置指令的父块
                newInstRaw->setParent(unrolledBody);
                
                // 现在可以安全地存储指针，因为指令已经在unrolledBody中了
                tempPairs.emplace_back(instPtr.get(), newInstRaw);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 插入指令到unrolledBody: " + std::to_string(reinterpret_cast<uintptr_t>(newInstRaw)));
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] unrolledBody指令数量: " + std::to_string(unrolledBody->getInstructions().size()));
                instCount++;
            }
            
            // 第二阶段：替换操作数
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 开始替换操作数，tempPairs大小: " + std::to_string(tempPairs.size()));
            for (auto& [orig, cloned] : tempPairs) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 替换操作数: " + std::to_string(reinterpret_cast<uintptr_t>(orig)) + " -> " + std::to_string(reinterpret_cast<uintptr_t>(cloned)));
                for (int j = 0; j < cloned->getNumOperands(); ++j) {
                    sysy::Value* operand = cloned->getOperand(j);
                    if (valueMap.count(operand)) {
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug]    替换操作数 " + std::to_string(j) + ": " + std::to_string(reinterpret_cast<uintptr_t>(operand)) + " -> " + std::to_string(reinterpret_cast<uintptr_t>(valueMap[operand])) + " (迭代 " + std::to_string(i) + ")");
                        cloned->setOperand(j, valueMap[operand]);
                    }
                }
                valueMap[orig] = cloned;
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug]    valueMap[" + std::to_string(reinterpret_cast<uintptr_t>(orig)) + "] = " + std::to_string(reinterpret_cast<uintptr_t>(cloned)) + " (迭代 " + std::to_string(i) + ")");
            }
        }
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== 循环展开完成 =====");
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] unrolledBody最终指令数量: " + std::to_string(unrolledBody->getInstructions().size()));
    
    // 输出unrolledBody中的所有指令
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== unrolledBody指令列表 =====");
    int instIndex = 0;
    for (auto& instPtr : unrolledBody->getInstructions()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 指令 " + std::to_string(instIndex) + ": " + std::to_string(reinterpret_cast<uintptr_t>(instPtr.get())) + " (类型: " + std::to_string(instPtr->getKind()) + ")");
        instIndex++;
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== unrolledBody指令列表结束 =====");

    // 11. 更新归纳变量
    sysy::Value* unrolledNextIV = bodyBuilder.createBinaryInst(
        sysy::Instruction::kAdd, iv->getType(),
        unrolledIV, 
        sysy::ConstantValue::get(stride * unrollFactor)
    );
    unrolledIV->addIncoming(unrolledNextIV, unrolledBody);

    // 12. 创建条件检查
    sysy::Value* condition = bodyBuilder.createBinaryInst(
        cmp->getKind(),
        cmp->getType(),
        unrolledNextIV,
        endConst
    );

    // 13. 创建条件分支
    bodyBuilder.createCondBrInst(
        condition, 
        newHeader,     // 继续循环，跳回到newHeader
        exit,          // 退出循环
        {}, 
        {}
    );

    // 14. 为newIV添加来自unrolledBody的incoming edge
    newIV->addIncoming(unrolledNextIV, unrolledBody);

    // 15. 不需要单独的latch块，直接在body中处理跳转

    // 16. epilogue loop
    int tripCount = estimateTripCount(loop);
    int remain = tripCount % unrollFactor;
    if (remain > 0) {
        // 创建 epilogue 入口块
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 创建新基本块: epilogue.entry");
        sysy::BasicBlock* epilogueEntry = func->addBasicBlock("epilogue.entry");

        // 重定向主循环出口到 epilogue 入口
        // 修改unrolledBody的跳转，从exit改为epilogueEntry
        auto* bodyTerm = unrolledBody->getTerminator();
        for (int i = 0; i < bodyTerm->getNumOperands(); ++i) {
            if (bodyTerm->getOperand(i) == exit) {
                bodyTerm->setOperand(i, epilogueEntry);
            }
        }

        IRBuilder epiBuilder(epilogueEntry);

        // 假设 tripCount 是常量
        int start = init->getInt();
        int startVal = start + unrollFactor * (tripCount / unrollFactor) * stride;
        // 这里假设 startVal = start + unrollFactor * (tripCount / unrollFactor) * stride;
        // 你可以在主循环展开时记录最后一次IV的值

        std::vector<sysy::BasicBlock*> epilogueBodies;
        for (int i = 0; i < remain; ++i) {
            int currentIV = startVal + i * stride;
            sysy::ConstantValue* constIV = sysy::ConstantValue::get(currentIV);

            // 创建 epilogue 体块
            std::string blockName = "epilogue.body." + std::to_string(i);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 创建新基本块: " + blockName);
            sysy::BasicBlock* epilogueBody = func->addBasicBlock(blockName);
            epilogueBodies.push_back(epilogueBody);

            // 克隆循环体并替换IV
            std::map<sysy::Value*, sysy::Value*> epiValueMap;
            epiValueMap[iv] = constIV;
            // 使用独立的IRBuilder来避免影响unrolledBody
            IRBuilder epiBodyBuilder(epilogueBody);
            for (sysy::BasicBlock* bb : loop->getBlocks()) {
                if (bb == header || bb == latch) continue;
                // 手动克隆指令，避免使用cloneInstructions函数
                std::vector<std::pair<sysy::Instruction*, sysy::Instruction*>> epiTempPairs;
                for (auto& instPtr : bb->getInstructions()) {
                    if (dynamic_cast<sysy::PhiInst*>(instPtr.get()) || instPtr->isTerminator()) continue;
                    std::unique_ptr<sysy::Instruction> newInst = IRpass::cloneInstruction(instPtr.get());
                    if (newInst) {
                        sysy::Instruction* newInstRaw = newInst.get();
                        
                        // 先插入指令到epilogueBody，然后再存储指针
                        epilogueBody->getInstructions().push_back(std::move(newInst));
                        // 设置指令的父块
                        newInstRaw->setParent(epilogueBody);
                        
                        // 现在可以安全地存储指针，因为指令已经在epilogueBody中了
                        epiTempPairs.emplace_back(instPtr.get(), newInstRaw);
                    }
                }
                // 替换操作数
                for (auto& [orig, cloned] : epiTempPairs) {
                    for (int j = 0; j < cloned->getNumOperands(); ++j) {
                        sysy::Value* operand = cloned->getOperand(j);
                        if (epiValueMap.count(operand)) {
                            cloned->setOperand(j, epiValueMap[operand]);
                        }
                    }
                    epiValueMap[orig] = cloned;
                }
            }

            // 连接控制流
            if (i == 0) {
                epiBuilder.createUncondBrInst(epilogueBody, {});
            } else {
                auto* prevBody = epilogueBodies[i-1];
                prevBody->getTerminator()->setOperand(0, epilogueBody);
            }

            // 设置当前块终结指令
            if (i == remain - 1) {
                epiBodyBuilder.createUncondBrInst(exit, {});
            } else {
                // 下一块在下次循环中连接
            }
        }
        // 如果 tripCount 不是常量，可以用小型尾循环（如你伪代码 else 分支）
        // 这里只实现常量完全展开的情况
    }
    
    // 检查epilogue执行后unrolledBody是否被影响
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] ===== epilogue执行后unrolledBody指令数量: " + std::to_string(unrolledBody->getInstructions().size()) + " =====");
 
    // 17. 删除原循环块
    std::vector<sysy::BasicBlock*> toDelete;
    for (sysy::BasicBlock* bb : loop->getBlocks()) {
        if (bb != preheader && bb != exit) {
            toDelete.push_back(bb);
        }
    }

    // 断开所有前驱和后继
    for (sysy::BasicBlock* bb : toDelete) {
        // 断开前驱
        for (auto* pred : bb->getPredecessors()) {
            auto* term = pred->getTerminator();
            for (int i = 0; i < term->getNumOperands(); ++i) {
                if (term->getOperand(i) == bb) {
                    term->setOperand(i, exit); // 或者指向新的入口/出口
                }
            }
        }
        // 断开后继
        for (auto* succ : bb->getSuccessors()) {
            succ->removePredecessor(bb);
        }
        // 清空自身前驱和后继
        bb->getPredecessors().clear();
        bb->getSuccessors().clear();
    }

    // 删除
    for (sysy::BasicBlock* bb : toDelete) {
        func->removeBasicBlock(bb);
    }
}

void LoopUnrollContext::dynamicUnroll(Loop* loop, sysy::Function* func) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 动态边界循环展开，头块: " + loop->header->getName());
    // 简化版：部分展开（例如4次）
    BasicBlock* header = loop->header;
    BasicBlock* preheader = nullptr;
    for (auto* pred : header->getPredecessors()) {
        if (loop->blocks.count(pred) == 0) {
            preheader = pred;
            break;
        }
    }
    BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    BasicBlock* exit = loop->exits.empty() ? nullptr : *loop->exits.begin();
    // 创建展开后的控制流
    BasicBlock* unrolledBody = new BasicBlock();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll][Debug] 创建新基本块: dynamic_unrolled_body");
    func->addBasicBlock(unrolledBody);
    // 克隆循环体到新基本块
    std::map<sysy::Value*, sysy::Value*> valueMap;
    for (auto& instPtr : header->getInstructions()) {
        if (!dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            // 用工具函数克隆单条指令
            IRBuilder builder(unrolledBody);
            auto newInst = IRpass::cloneInstruction(instPtr.get());
        }
    }
    // 重写控制流
    auto* preTerm = preheader->getTerminator();
    if (preTerm->getKind() == sysy::Value::kBr) {
        preTerm->setOperand(0, unrolledBody);
    } else if (preTerm->getKind() == sysy::Value::kCondBr) {
        if (preTerm->getOperand(1) == header) preTerm->setOperand(1, unrolledBody);
        if (preTerm->getOperand(2) == header) preTerm->setOperand(2, unrolledBody);
    }
    // 更新latch分支
    auto* latchTerm = latch->getTerminator();
    if (latchTerm->getKind() == sysy::Value::kBr) {
        latchTerm->setOperand(0, header);
    } else if (latchTerm->getKind() == sysy::Value::kCondBr) {
        if (latchTerm->getOperand(1) == unrolledBody) latchTerm->setOperand(1, header);
        if (latchTerm->getOperand(2) == unrolledBody) latchTerm->setOperand(2, header);
    }
    // 添加条件检查
    auto* unrolledTerm = unrolledBody->getTerminator();
    if (unrolledTerm->getKind() == sysy::Value::kBr) {
        unrolledTerm->setOperand(0, header);
    } else if (unrolledTerm->getKind() == sysy::Value::kCondBr) {
        if (unrolledTerm->getOperand(1) == unrolledBody) unrolledTerm->setOperand(1, header);
        if (unrolledTerm->getOperand(2) == unrolledBody) unrolledTerm->setOperand(2, header);
    }
}

int LoopUnrollContext::getBestUnrollFactor(Loop* loop) {
    // 1. 计算循环体指令数量
    int loopSize = 0;
    for (auto* bb : loop->getBlocks()) {
        loopSize += bb->getInstructions().size();
    }
    
    // 2. 估算循环迭代次数（静态或启发式）
    int tripCount = estimateTripCount(loop);
    
    // 3. 基于ARM优化的启发式规则
    int factor = 1;
    
    // 小循环体且迭代次数少：完全展开 (ARM友好)
    if (loopSize <= 15) {  // 降低阈值
        if (tripCount > 0 && tripCount <= 12) { // 提高完全展开上限
            factor = tripCount;
        } else {
            factor = tripCount > 0 ? std::min(4, tripCount) : 4; // 保守部分展开
        }
    }
    // 中等循环体：部分展开 (降低寄存器压力)
    else if (loopSize <= 50) {  // 显著降低阈值
        factor = tripCount > 0 ? std::min(4, tripCount) : 4; // 最大4次
    }
    // 大循环体：极保守展开 (避免缓存污染)
    else {
        factor = tripCount > 0 ? std::min(2, tripCount) : 2; // 最大2次
    }
    // 保证返回值为2的幂（1,2,4,8...）
    if (factor < 1) return 1;
    int pow2 = 1;
    while (pow2 * 2 <= factor) pow2 *= 2;
    return pow2;
}

// Minimal stub for trip count estimation
int LoopUnrollContext::estimateTripCount(Loop* loop) {
    // 只处理简单归纳变量循环：i = init; i < end; i += step
    if (!loop || !loop->header) return -1;
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    if (!header || !latch) return -1;
    // 1. 找到条件分支
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) return -1;
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();
    // 2. 判断是否为比较指令
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) return -1;
    // 3. 找到PHI归纳变量
    sysy::PhiInst* iv = nullptr;
    for (auto& instPtr : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            iv = phi;
            break;
        }
    }
    if (!iv) return -1;
    // 4. 获取初值
    auto* init = dynamic_cast<sysy::ConstantValue*>(iv->getIncomingValue(0));
    if (!init) return -1;
    int64_t start = init->getInt();
    // 5. 获取终值
    sysy::ConstantValue* endConst = nullptr;
    if (cmp->getOperand(0) == iv && cmp->getOperand(1)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(1));
    } else if (cmp->getOperand(1) == iv && cmp->getOperand(0)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(0));
    }
    if (!endConst) return -1;
    int64_t end = endConst->getInt();
    // 6. 获取步长
    sysy::ConstantValue* stepConst = nullptr;
    for (auto& instPtr : latch->getInstructions()) {
        if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(instPtr.get())) {
            if (binOp->getKind() == sysy::Value::kAdd) {
                if (binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                    stepConst = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
                    break;
                }
            }
        }
    }
    if (!stepConst) return -1;
    int64_t step = stepConst->getInt();
    if (step == 0) return -1;
    // 7. 根据比较类型计算trip count
    int64_t tripCount = -1;
    switch (cmp->getKind()) {
        case sysy::Value::kICmpLT:
            tripCount = (end - start + step - 1) / step;
            break;
        case sysy::Value::kICmpLE:
            tripCount = (end - start + step) / step;
            break;
        case sysy::Value::kICmpGT:
            tripCount = (start - end + step - 1) / step;
            break;
        case sysy::Value::kICmpGE:
            tripCount = (start - end + step) / step;
            break;
        default:
            return -1;
    }
    if (tripCount <= 0) return -1;
    return static_cast<int>(tripCount);
}






} // namespace IRpass 

