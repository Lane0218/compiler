#include "ir/passes/Parallelization/LoopSimplify.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>

namespace IRpass {

bool LoopSimplifyPass::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopSimplify] Processing function: " << function->getName() << std::endl;
    
    if (!initializeAnalysis(function)) {
        return false;
    }
    
    return simplifyAllLoops(function);
}

bool LoopSimplifyPass::initializeAnalysis(sysy::Function* function) {
    LoopAnalysis analyzer;
    loopInfo_ = analyzer.build(function);
    return loopInfo_ != nullptr;
}

bool LoopSimplifyPass::simplifyAllLoops(sysy::Function* function) {
    auto loops = loopInfo_->getLoops();
    if (loops.empty()) {
        std::cout << "[LoopSimplify] No loops found" << std::endl;
        return false;
    }
    
    std::cout << "[LoopSimplify] Found " << loops.size() << " loops" << std::endl;
    
    bool changed = false;
    
    // 从内层到外层处理循环
    std::sort(loops.begin(), loops.end(), [](Loop* a, Loop* b) {
        return a->getLoopDepth() > b->getLoopDepth();
    });
    
    for (auto* loop : loops) {
        std::cout << "[LoopSimplify] Simplifying loop: " 
                  << loop->getHeader()->getName() << std::endl;
        
        if (ensurePreheader(loop, function)) changed = true;
        if (ensureSingleLatch(loop, function)) changed = true;
        if (ensureDedicatedExits(loop, function)) changed = true;
    }
    
    return changed;
}

bool LoopSimplifyPass::ensurePreheader(Loop* loop, sysy::Function* function) {
    auto header = loop->getHeader();
    std::vector<sysy::BasicBlock*> externalPreds;
    
    // 收集外部前驱
    for (auto pred : header->getPredecessors()) {
        if (!loop->contains(pred)) {
            externalPreds.push_back(pred);
        }
    }
    
    if (externalPreds.size() <= 1) {
        return false; // 已经满足条件
    }
    
    // 创建preheader
    std::string name = header->getName() + ".preheader";
    auto preheader = createNewBasicBlock(name, function);
    
    // 重定向外部前驱
    for (auto pred : externalPreds) {
        redirectBranches(pred, header, preheader);
        updatePhiNodes(pred, preheader, header);
    }
    
    // preheader跳转到header
    preheader->addInstruction(std::make_unique<sysy::BranchInst>(header));
    
    std::cout << "[LoopSimplify] Created preheader: " << name << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureSingleLatch(Loop* loop, sysy::Function* function) {
    auto header = loop->getHeader();
    std::vector<sysy::BasicBlock*> latches;
    
    // 收集所有latch
    for (auto pred : header->getPredecessors()) {
        if (loop->contains(pred)) {
            latches.push_back(pred);
        }
    }
    
    if (latches.size() <= 1) {
        return false; // 已经满足条件
    }
    
    // 创建统一latch
    std::string name = header->getName() + ".latch";
    auto unifiedLatch = createNewBasicBlock(name, function);
    
    // 重定向所有回边
    for (auto latch : latches) {
        redirectBranches(latch, header, unifiedLatch);
        updatePhiNodes(latch, unifiedLatch, header);
    }
    
    // 统一latch跳转到header
    unifiedLatch->addInstruction(std::make_unique<sysy::BranchInst>(header));
    
    std::cout << "[LoopSimplify] Created unified latch: " << name << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureDedicatedExits(Loop* loop, sysy::Function* function) {
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> exitMap;
    
    // 收集所有出口边
    for (auto* bb : loop->getBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            std::vector<sysy::BasicBlock*> targets;
            
            if (auto* br = dynamic_cast<sysy::BranchInst*>(inst.get())) {
                targets.push_back(br->getTarget());
            } else if (auto* condBr = dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
                targets.push_back(condBr->getTrueTarget());
                targets.push_back(condBr->getFalseTarget());
            }
            
            for (auto target : targets) {
                if (!loop->contains(target)) {
                    exitMap[target].push_back(bb);
                }
            }
        }
    }
    
    bool changed = false;
    
    // 为需要的出口创建专用块
    for (auto& [exitBlock, exitingBlocks] : exitMap) {
        if (exitingBlocks.size() > 1) {
            std::string name = exitBlock->getName() + ".loopexit";
            auto dedicatedExit = createNewBasicBlock(name, function);
            
            // 重定向exiting blocks
            for (auto exitingBlock : exitingBlocks) {
                redirectBranches(exitingBlock, exitBlock, dedicatedExit);
                updatePhiNodes(exitingBlock, dedicatedExit, exitBlock);
            }
            
            // 专用出口跳转到原出口
            dedicatedExit->addInstruction(std::make_unique<sysy::BranchInst>(exitBlock));
            
            changed = true;
            std::cout << "[LoopSimplify] Created dedicated exit: " << name << std::endl;
        }
    }
    
    return changed;
}

sysy::BasicBlock* LoopSimplifyPass::createNewBasicBlock(const std::string& name, sysy::Function* function) {
    auto bb = sysy::BasicBlock::create(name);
    function->addBasicBlock(bb);
    return bb.get();
}

void LoopSimplifyPass::redirectBranches(sysy::BasicBlock* from, sysy::BasicBlock* oldTarget, 
                                       sysy::BasicBlock* newTarget) {
    for (auto& inst : from->getInstructions()) {
        if (auto* br = dynamic_cast<sysy::BranchInst*>(inst.get())) {
            if (br->getTarget() == oldTarget) {
                br->setTarget(newTarget);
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

void LoopSimplifyPass::updatePhiNodes(sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred, 
                                     sysy::BasicBlock* target) {
    for (auto& inst : target->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            for (unsigned i = 0; i < phi->getNumIncomings(); ++i) {
                if (phi->getIncomingBlock(i) == oldPred) {
                    phi->setIncomingBlock(i, newPred);
                }
            }
        }
    }
}

} // namespace IRpass