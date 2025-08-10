#include "ir/passes/Parallelization/LoopSimplify.h"
#include "Debug.h"
#include <iostream>
#include <queue>
#include <algorithm>

namespace IRpass {

bool LoopSimplifyPass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

bool LoopSimplifyPass::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopSimplify] Processing function: " << function->getName() << std::endl;
    
    // 检测所有循环
    auto loops = detectLoops(function);
    if (loops.empty()) {
        std::cout << "[LoopSimplify] No loops found in function" << std::endl;
        return false;
    }
    
    std::cout << "[LoopSimplify] Found " << loops.size() << " loops" << std::endl;
    
    bool changed = false;
    
    // 分析循环嵌套关系
    analyzeLoopNesting(loops);
    
    // 对每个循环进行规范化
    for (auto& loop : loops) {
        std::cout << "[LoopSimplify] Simplifying loop with header: " 
                  << loop.header->getName() << std::endl;
        
        // 确保preheader
        if (ensurePreheader(loop, function)) {
            changed = true;
        }
        
        // 确保单一backedge
        if (ensureSingleBackedge(loop, function)) {
            changed = true;
        }
        
        // 确保专用出口
        if (ensureDedicatedExits(loop, function)) {
            changed = true;
        }
        
        // 检测归纳变量
        if (detectInductionVariable(loop)) {
            std::cout << "[LoopSimplify] Found induction variable in loop" << std::endl;
        }
        
        // 分析循环边界
        if (analyzeLoopBounds(loop)) {
            std::cout << "[LoopSimplify] Analyzed loop bounds" << std::endl;
        }
    }
    
    return changed;
}

std::vector<ParallelLoopInfo> LoopSimplifyPass::detectLoops(sysy::Function* function) {
    std::vector<ParallelLoopInfo> loops;
    std::set<sysy::BasicBlock*> visited;
    std::set<sysy::BasicBlock*> inStack;
    
    // 使用DFS检测循环
    std::function<void(sysy::BasicBlock*)> dfs = [&](sysy::BasicBlock* bb) {
        if (visited.count(bb)) return;
        
        visited.insert(bb);
        inStack.insert(bb);
        
        // 检查所有后继
        for (auto& inst : bb->getInstructions()) {
            if (auto* brInst = dynamic_cast<sysy::BranchInst*>(inst.get())) {
                auto target = brInst->getTarget();
                if (inStack.count(target)) {
                    // 发现回边，创建循环
                    ParallelLoopInfo loop;
                    loop.header = target;
                    loop.latch = bb;
                    
                    // 收集循环体中的基本块
                    std::queue<sysy::BasicBlock*> worklist;
                    worklist.push(bb);
                    loop.blocks.insert(target);
                    
                    while (!worklist.empty()) {
                        auto current = worklist.front();
                        worklist.pop();
                        
                        if (loop.blocks.count(current)) continue;
                        loop.blocks.insert(current);
                        
                        // 添加前驱到工作列表
                        for (auto pred : current->getPredecessors()) {
                            if (!loop.blocks.count(pred) && pred != target) {
                                worklist.push(pred);
                            }
                        }
                    }
                    
                    loops.push_back(loop);
                }
                
                if (!visited.count(target)) {
                    dfs(target);
                }
            } else if (auto* condBr = dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
                auto trueTarget = condBr->getTrueTarget();
                auto falseTarget = condBr->getFalseTarget();
                
                // 检查回边
                if (inStack.count(trueTarget)) {
                    ParallelLoopInfo loop;
                    loop.header = trueTarget;
                    loop.latch = bb;
                    // ... 类似的循环体收集逻辑
                    loops.push_back(loop);
                }

                if (inStack.count(falseTarget)) {
                    ParallelLoopInfo loop;
                    loop.header = falseTarget;
                    loop.latch = bb;
                    // ... 类似的循环体收集逻辑
                    loops.push_back(loop);
                }
                
                if (!visited.count(trueTarget)) dfs(trueTarget);
                if (!visited.count(falseTarget)) dfs(falseTarget);
            }
        }
        
        inStack.erase(bb);
    };
    
    // 从入口块开始DFS
    if (!function->getBasicBlocks().empty()) {
        dfs(&function->getBasicBlocks().front());
    }
    
    return loops;
}

bool LoopSimplifyPass::ensurePreheader(ParallelLoopInfo& loop, sysy::Function* function) {
    // 检查是否已经有唯一的preheader
    auto predecessors = loop.header->getPredecessors();
    std::vector<sysy::BasicBlock*> externalPreds;
    
    for (auto pred : predecessors) {
        if (loop.blocks.find(pred) == loop.blocks.end()) {
            externalPreds.push_back(pred);
        }
    }
    
    if (externalPreds.size() <= 1) {
        if (!externalPreds.empty()) {
            loop.preheader = externalPreds[0];
        }
        return false; // 已经满足条件
    }
    
    // 创建新的preheader
    std::string preheaderName = loop.header->getName() + ".preheader";
    loop.preheader = createNewBasicBlock(preheaderName, function);
    
    // 重定向所有外部前驱到新的preheader
    for (auto pred : externalPreds) {
        redirectBranches(pred, loop.header, loop.preheader);
    }
    
    // 从preheader跳转到原循环头
    loop.preheader->addInstruction(
        std::make_unique<sysy::BranchInst>(loop.header));
    
    std::cout << "[LoopSimplify] Created preheader: " << preheaderName << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureSingleBackedge(ParallelLoopInfo& loop, sysy::Function* function) {
    // 收集所有回边
    std::vector<sysy::BasicBlock*> backEdges;
    
    for (auto pred : loop.header->getPredecessors()) {
        if (loop.blocks.count(pred)) {
            backEdges.push_back(pred);
        }
    }
    
    if (backEdges.size() <= 1) {
        if (!backEdges.empty()) {
            loop.latch = backEdges[0];
        }
        return false; // 已经满足条件
    }
    
    // 创建新的latch块
    std::string latchName = loop.header->getName() + ".latch";
    loop.latch = createNewBasicBlock(latchName, function);
    
    // 重定向所有回边到新的latch
    for (auto backEdge : backEdges) {
        redirectBranches(backEdge, loop.header, loop.latch);
    }
    
    // 从latch跳转回循环头
    loop.latch->addInstruction(
        std::make_unique<sysy::BranchInst>(loop.header));
    
    std::cout << "[LoopSimplify] Created single latch: " << latchName << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureDedicatedExits(ParallelLoopInfo& loop, sysy::Function* function) {
    // 找到所有出口边
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> exitEdges;
    
    for (auto bb : loop.blocks) {
        for (auto& inst : bb->getInstructions()) {
            std::vector<sysy::BasicBlock*> targets;
            
            if (auto* brInst = dynamic_cast<sysy::BranchInst*>(inst.get())) {
                targets.push_back(brInst->getTarget());
            } else if (auto* condBr = dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
                targets.push_back(condBr->getTrueTarget());
                targets.push_back(condBr->getFalseTarget());
            }
            
            for (auto target : targets) {
                if (loop.blocks.find(target) == loop.blocks.end()) {
                    // 这是一个出口边
                    exitEdges[target].push_back(bb);
                }
            }
        }
    }
    
    bool changed = false;
    
    // 为每个有多个前驱的出口块创建专用出口
    for (auto& [exitBlock, preds] : exitEdges) {
        if (preds.size() > 1) {
            std::string exitName = exitBlock->getName() + ".loopexit";
            auto dedicatedExit = createNewBasicBlock(exitName, function);
            
            // 重定向所有出口边到专用出口
            for (auto pred : preds) {
                redirectBranches(pred, exitBlock, dedicatedExit);
            }
            
            // 从专用出口跳转到原出口
            dedicatedExit->addInstruction(
                std::make_unique<sysy::BranchInst>(exitBlock));
            
            loop.exits.push_back(dedicatedExit);
            changed = true;
            
            std::cout << "[LoopSimplify] Created dedicated exit: " << exitName << std::endl;
        } else {
            loop.exits.push_back(exitBlock);
        }
    }
    
    return changed;
}

// 其他辅助函数的实现...
sysy::BasicBlock* LoopSimplifyPass::createNewBasicBlock(const std::string& name, sysy::Function* function) {
    auto bb = sysy::BasicBlock::create(name);
    function->addBasicBlock(bb);
    return bb.get();
}

void LoopSimplifyPass::analyzeLoopNesting(std::vector<ParallelLoopInfo>& loops) {
    // 分析循环嵌套层次
    for (size_t i = 0; i < loops.size(); ++i) {
        for (size_t j = 0; j < loops.size(); ++j) {
            if (i != j && isNestedLoop(loops[i], loops[j])) {
                loops[i].nestingLevel = std::max(loops[i].nestingLevel, 
                                                loops[j].nestingLevel + 1);
            }
        }
    }
}

bool LoopSimplifyPass::isNestedLoop(const ParallelLoopInfo& inner, const ParallelLoopInfo& outer) {
    return outer.blocks.count(inner.header) > 0;
}

bool LoopSimplifyPass::detectInductionVariable(ParallelLoopInfo& loop) {
    // 完整的归纳变量检测实现
    for (auto& inst : loop.header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 检查PHI节点是否符合归纳变量模式
            if (isInductionVariablePattern(phi, loop)) {
                loop.inductionVar = phi;

                // 分析归纳变量的初始值、步长等
                analyzeInductionVariableProperties(phi, loop);

                std::cout << "[LoopSimplify] Found induction variable: "
                          << phi->getName() << std::endl;
                return true;
            }
        }
    }
    return false;
}

bool LoopSimplifyPass::isInductionVariablePattern(sysy::PhiInst* phi, const ParallelLoopInfo& loop) {
    // 检查PHI节点是否有两个输入：一个来自preheader，一个来自latch
    if (phi->getNumIncomings() != 2) return false;

    sysy::Value* initValue = nullptr;
    sysy::Value* updateValue = nullptr;

    for (unsigned i = 0; i < phi->getNumIncomings(); ++i) {
        auto incomingBlock = phi->getIncomingBlock(i);
        auto incomingValue = phi->getIncomingValue(i);

        if (loop.blocks.find(incomingBlock) == loop.blocks.end()) {
            // 来自循环外部（preheader）
            initValue = incomingValue;
        } else {
            // 来自循环内部（latch）
            updateValue = incomingValue;
        }
    }

    if (!initValue || !updateValue) return false;

    // 检查更新值是否是基于PHI的算术运算
    if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(updateValue)) {
        if (binOp->getOperand(0) == phi || binOp->getOperand(1) == phi) {
            // 这是一个基本的归纳变量模式
            return true;
        }
    }

    return false;
}

void LoopSimplifyPass::analyzeInductionVariableProperties(sysy::PhiInst* phi, ParallelLoopInfo& loop) {
    // 分析归纳变量的属性
    for (unsigned i = 0; i < phi->getNumIncomings(); ++i) {
        auto incomingBlock = phi->getIncomingBlock(i);
        auto incomingValue = phi->getIncomingValue(i);

        if (loop.blocks.find(incomingBlock) == loop.blocks.end()) {
            // 初始值
            loop.startValue = incomingValue;
        } else {
            // 更新表达式
            if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(incomingValue)) {
                if (binOp->getOpcode() == sysy::BinaryInst::Add) {
                    // 找到步长
                    if (binOp->getOperand(0) == phi) {
                        loop.stepValue = binOp->getOperand(1);
                    } else if (binOp->getOperand(1) == phi) {
                        loop.stepValue = binOp->getOperand(0);
                    }
                }
            }
        }
    }
}

bool LoopSimplifyPass::analyzeLoopBounds(ParallelLoopInfo& loop) {
    // 完整的循环边界分析
    if (!loop.inductionVar) return false;

    // 查找循环的退出条件
    for (auto bb : loop.blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (auto* condBr = dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
                auto condition = condBr->getCondition();

                // 检查条件是否涉及归纳变量
                if (isLoopExitCondition(condition, loop)) {
                    extractLoopBounds(condition, loop);
                    return true;
                }
            }
        }
    }

    return false;
}

bool LoopSimplifyPass::isLoopExitCondition(sysy::Value* condition, const ParallelLoopInfo& loop) {
    // 检查条件是否是循环退出条件
    if (auto* cmpInst = dynamic_cast<sysy::ICmpInst*>(condition)) {
        auto lhs = cmpInst->getOperand(0);
        auto rhs = cmpInst->getOperand(1);

        // 检查是否有一个操作数是归纳变量
        return (lhs == loop.inductionVar || rhs == loop.inductionVar);
    }

    return false;
}

void LoopSimplifyPass::extractLoopBounds(sysy::Value* condition, ParallelLoopInfo& loop) {
    if (auto* cmpInst = dynamic_cast<sysy::ICmpInst*>(condition)) {
        auto lhs = cmpInst->getOperand(0);
        auto rhs = cmpInst->getOperand(1);

        if (lhs == loop.inductionVar) {
            loop.endValue = rhs;
        } else if (rhs == loop.inductionVar) {
            loop.endValue = lhs;
        }

        // 记录比较操作类型
        loop.exitCondition = cmpInst->getPredicate();

        std::cout << "[LoopSimplify] Extracted loop bounds for induction variable" << std::endl;
    }
}

void LoopSimplifyPass::redirectBranches(sysy::BasicBlock* from, sysy::BasicBlock* oldTarget, 
                                       sysy::BasicBlock* newTarget) {
    // 修改分支指令的目标
    for (auto& inst : from->getInstructions()) {
        if (auto* brInst = dynamic_cast<sysy::BranchInst*>(inst.get())) {
            if (brInst->getTarget() == oldTarget) {
                brInst->setTarget(newTarget);
            }
        } else if (auto* condBr = dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
            if (condBr->getTrueTarget() == oldTarget) {
                condBr->setTrueTarget(newTarget);
            }
            if (condBr->getFalseTarget() == oldTarget) {
                condBr->setFalseTarget(newTarget);
            }
        }
    }
}

} // namespace IRpass
