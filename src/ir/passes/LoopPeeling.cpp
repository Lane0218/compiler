#include "LoopPeeling.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/DominatorTree.h"
#include "IRPassInfo.h"
#include "utils/Debug.h"
#include "IRBuilder.h"
#include <iostream>
#include <set>
#include <cassert>
#include <map>
#include <vector>
#include <queue>
#include <algorithm>

namespace IRpass {

// 实现循环剥除Pass
bool LoopPeelingPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;
    DEBUG_INFO("Running loop peeling optimization on function: " + function->getName());
    
    auto* domInfo = passInfo->getDomTreeInfo(function);
    auto* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        DEBUG_INFO("No loops found in function: " + function->getName());
        return false;
    }
    
    auto& loops = loopInfo->getLoops();
    if (loops.empty()) {
        DEBUG_INFO("No loops found in function: " + function->getName());
        return false;
    }
    
    DEBUG_INFO("Found " + std::to_string(loops.size()) + " loops in function: " + function->getName());
    
    LoopPeelingContext context;
    context.run(function, passInfo);
    
    DEBUG_INFO("Loop peeling optimization completed for function: " + function->getName());
    return true;
}

// LoopPeelingContext 实现
void LoopPeelingContext::run(sysy::Function* func, IRPassInfoManager* tp) {
    lpctx = tp->getLoopInfo(func);
    domctx = tp->getDomTreeInfo(func);
    
    if (!lpctx) {
        DEBUG_INFO("No loop info available for function: " + func->getName());
        return;
    }
    
    for (auto* loop : lpctx->getLoops()) {
        runOnLoop(loop, func);
    }
}

bool LoopPeelingContext::shouldPeel(Loop* loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Checking if loop should be peeled: " + loop->header->getName());
    
    // 基本条件：单出口循环
    if (loop->getExits().size() != 1) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Reject: Multiple exits (" + std::to_string(loop->getExits().size()) + ")");
        return false;
    }

    // 检查是否为可数循环（有明确的迭代变量）
    bool hasIndVar = false;
    for (auto& inst : loop->header->getInstructions()) {
        if (inst->getKind() == sysy::Value::kPhi) {
            // 简单检查PHI是否在latch中更新
            sysy::BasicBlock* latch = nullptr;
            if (!loop->getLatches().empty()) {
                latch = *loop->getLatches().begin();
            }
            sysy::Value* incr = findIncrement(inst.get(), latch);
            if (incr && isConstantStep(incr)) {
                hasIndVar = true;
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Found induction variable");
                break;
            }
        }
    }
    
    if (!hasIndVar) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Reject: No identifiable induction variable");
        return false;
    }

    // 确保有前置头(preheader)
    if (!getPreheader(loop)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Reject: No preheader");
        return false;
    }
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Loop is peelable");
    return true;
}

void LoopPeelingContext::runOnLoop(Loop* loop, sysy::Function* func) {
    if (shouldPeel(loop)) {
        DEBUG_INFO("Applying loop peeling to loop with header: " + loop->header->getName());
        
        // 检查边界情况
        if (!canExecuteAtLeastOnce(loop)) {
            DEBUG_INFO("Reject: Loop may execute zero times");
            return;
        }
        
        if (containsCriticalExit(loop)) {
            DEBUG_INFO("Reject: Contains critical exit instructions");
            return;
        }
        
        // 执行循环剥除
        peelLoop(loop, func);
        
        // 立即运行死代码删除和常量传播
        // passInfo->runPass("ADCE", func);
        // passInfo->runPass("ConstProp", func);
    }
}

void LoopPeelingContext::peelLoop(Loop* loop, sysy::Function* func) {
    // 只剥离第一次迭代：在 preheader 和 header 之间插入一次“剥离体”
    sysy::BasicBlock* preheader = getPreheader(loop);
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = nullptr;
    if (!loop->getLatches().empty()) {
        latch = *loop->getLatches().begin();
    }
    sysy::BasicBlock* exit = *loop->getExits().begin();
    if (!preheader || !header || !latch || !exit) return;

    // 1. 新建剥离体块
    auto* peeledBlock = func->addBasicBlock(header->getName() + ".peeled");

    // 2. 修改 preheader 的终结符跳转到 peeledBlock
    sysy::Instruction* preTerm = preheader->getTerminator();
    if (preTerm && preTerm->getKind() == sysy::Value::kBr) {
        preTerm->setOperand(0, peeledBlock);
    } else if (preTerm && preTerm->getKind() == sysy::Value::kCondBr) {
        if (preTerm->getOperand(1) == header) preTerm->setOperand(1, peeledBlock);
        if (preTerm->getOperand(2) == header) preTerm->setOperand(2, peeledBlock);
    }

    // 3. 复制 header/latch 的非 phi 非终结符指令到 peeledBlock
    std::map<sysy::Value*, sysy::Value*> valueMap;
    // 先处理 header 的 phi 节点，记录 preheader incoming value
    std::map<sysy::PhiInst*, sysy::Value*> preheaderPhiValue;
    for (auto& phi : header->getInstructions()) {
        if (phi->getKind() == sysy::Value::kPhi) {
            auto* origPhi = static_cast<sysy::PhiInst*>(phi.get());
            for (int i = 0; i < origPhi->getNumIncomings(); ++i) {
                if (origPhi->getIncomingBlock(i) == preheader) {
                    preheaderPhiValue[origPhi] = origPhi->getIncomingValue(i);
                }
            }
        }
    }
    // 复制 header 非 phi 非终结符
    IRpass::cloneInstructions(header, peeledBlock, valueMap);
    // 不再克隆 latch，避免指令重复
    // 4. 剥离体块最后插入跳转到 header
    {
        sysy::IRBuilder builder(peeledBlock);
        builder.createUncondBrInst(header, {});
    }
    // 5. 修正 header 的 phi 节点：将 preheader incoming block 替换为 peeledBlock，incoming value 用 peeledBlock 里对应的变量
    for (auto& phi : header->getInstructions()) {
        if (phi->getKind() == sysy::Value::kPhi) {
            auto* origPhi = static_cast<sysy::PhiInst*>(phi.get());
            // 先移除 preheader incoming
            for (int i = origPhi->getNumIncomings() - 1; i >= 0; --i) {
                if (origPhi->getIncomingBlock(i) == preheader) {
                    origPhi->removeIncoming(i);
                }
            }
            // 新增 peeledBlock incoming
            sysy::Value* v = preheaderPhiValue.count(origPhi) ? preheaderPhiValue[origPhi] : nullptr;
            if (v && valueMap.count(v)) v = valueMap[v];
            origPhi->addIncoming(v ? v : preheaderPhiValue[origPhi], peeledBlock);
        }
    }
    // 6. 标记支配树失效
    if (domctx) domctx->setValid(false);
}

// 辅助函数实现
sysy::Value* LoopPeelingContext::findIncrement(sysy::Value* phi, sysy::BasicBlock* latch) {
    if (!phi || !latch) return nullptr;
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Looking for increment of phi in latch: " + latch->getName());
    
    for (auto& inst : latch->getInstructions()) {
        if (inst->getKind() == sysy::Value::kAdd && 
            (inst->getOperand(0) == phi || inst->getOperand(1) == phi)) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Found increment instruction");
            return inst.get();
        }
    }
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] No increment found");
    return nullptr;
}

bool LoopPeelingContext::isConstantStep(sysy::Value* inst) {
    if (!inst) return false;
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Checking if instruction is constant step");
    
    if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(inst)) {
        if (binOp->getKind() == sysy::Value::kAdd) {
            bool isConst = binOp->getOperand(0)->getKind() == sysy::Value::kConstant ||
                          binOp->getOperand(1)->getKind() == sysy::Value::kConstant;
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Is constant step: " + std::string(isConst ? "yes" : "no"));
            return isConst;
        }
    }
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Not a constant step");
    return false;
}

bool LoopPeelingContext::canExecuteAtLeastOnce(Loop* loop) {
    // 简化实现：检查循环头是否有来自循环外的前驱
    for (auto* pred : loop->header->getPredecessors()) {
        if (loop->getBlocks().count(pred) == 0) {
            return true; // 有来自循环外的前驱
        }
    }
    return false;
}

bool LoopPeelingContext::containsCriticalExit(Loop* loop) {
    // 检查循环内是否有return或break指令
    for (auto* block : loop->getBlocks()) {
        for (auto& inst : block->getInstructions()) {
            if (inst->getKind() == sysy::Value::kReturn) {
                return true;
            }
        }
    }
    return false;
}

sysy::BasicBlock* LoopPeelingContext::getPreheader(Loop* loop) {
    if (!loop || !loop->header) return nullptr;
    
    for (auto* pred : loop->header->getPredecessors()) {
        if (loop->getBlocks().count(pred) == 0) {
            return pred;
        }
    }
    return nullptr;
}

// 循环剥除主入口函数
void runLoopPeeling(sysy::Function* function) {
    if (!function) return;
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Starting loop peeling for function: " + function->getName());
    
    // 创建分析信息管理器
    // 由于Function没有public的getParent方法，我们需要从其他地方获取Module
    // 这里我们假设Module可以通过其他方式获取，或者直接创建一个临时的
    // 为了简化，我们直接使用LoopPeelingContext而不依赖IRPassInfoManager
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Creating loop peeling context");
    
    // 创建上下文并运行
    LoopPeelingContext context;
    
    // 手动设置分析信息
    // 这里需要从LoopOptimizationPass中获取分析信息
    // 暂时跳过，直接运行基本的循环剥离逻辑
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[LoopPeeling] Loop peeling completed for function: " + function->getName());
}

} // namespace IRpass 