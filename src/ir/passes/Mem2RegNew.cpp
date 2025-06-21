#include "ir/passes/Mem2RegNew.h"
#include <iostream>
#include <stack>
#include <cassert>
using namespace sysy;
using namespace IRpass;

void Mem2RegNewPass::removeInstruction(Instruction* inst) {
    if (!inst) return;
    if (auto block = inst->getParent()) {
        for (auto it = block->getInstructions().begin(); it != block->getInstructions().end(); ++it) {
            if (it->get() == inst) {
                block->getInstructions().erase(it);
                return;
            }
        }
    }
}

void Mem2RegNewPass::collectCandidates(Function* func, std::vector<AllocaInst*>& candidates) {
    candidates.clear();
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto alloca = dynamic_cast<AllocaInst*>(inst.get())) {
                if (isAllocaPromotable(alloca)) {
                    candidates.push_back(alloca);
                }
            }
        }
    }
}

bool Mem2RegNewPass::isAllocaPromotable(AllocaInst* alloca) {
    if (!alloca) return false;
    Type* baseType = alloca->getType()->as<PointerType>()->getBaseType();
    if (baseType->isArray()) return false;
    for (auto use : alloca->getUses()) {
        if (!use) continue;
        auto user = use->getUser();
        if (!user) continue;
        if (!dynamic_cast<LoadInst*>(user) && !dynamic_cast<StoreInst*>(user)) {
            return false;
        }
    }
    return true;
}

void Mem2RegNewPass::insertPhiNodes(AllocaInst* alloca, Function* func, DominatorTree& domTree) {
    // 1. 找到所有对 alloca 进行 store 的基本块
    std::set<BasicBlock*> blocksWithStores;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto store = dynamic_cast<StoreInst*>(inst.get())) {
                if (store->getPointer() == alloca) {
                    blocksWithStores.insert(bb.get());
                    break;
                }
            }
        }
    }
    // 2. 迭代支配边界 worklist 算法
    std::queue<BasicBlock*> worklist;
    for (auto block : blocksWithStores) worklist.push(block);
    std::set<BasicBlock*> hasPhi;
    while (!worklist.empty()) {
        BasicBlock* current = worklist.front(); worklist.pop();
        auto it = domTree.getDominanceFrontier().find(current);
        if (it == domTree.getDominanceFrontier().end()) continue;
        for (auto frontierBlock : it->second) {
            if (hasPhi.find(frontierBlock) == hasPhi.end()) {
                auto phi = new PhiInst(alloca->getType()->as<PointerType>()->getBaseType(), frontierBlock);
                phi->setAlloca(alloca);
                frontierBlock->getInstructions().push_front(std::unique_ptr<Instruction>(phi));
                hasPhi.insert(frontierBlock);
                if (blocksWithStores.find(frontierBlock) == blocksWithStores.end()) {
                    worklist.push(frontierBlock);
                }
            }
        }
    }
}

void Mem2RegNewPass::renameVariables(Function* function,
    std::vector<AllocaInst*>& candidates,
    std::map<AllocaInst*, std::set<Instruction*>>& deadInsts,
    DominatorTree& domTree) {
    // 值栈
    std::map<AllocaInst*, std::stack<Value*>> currentValues;
    for (auto alloca : candidates) {
        currentValues[alloca].push(nullptr); // 用nullptr表示undef
    }
    // 支配树DFS顺序
    std::vector<BasicBlock*> blocks;
    domTree.getDominanceOrderDFS(blocks);
    for (auto block : blocks) {
        // 处理phi
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                auto alloca = phi->getAlloca();
                if (currentValues.count(alloca)) {
                    currentValues[alloca].push(phi);
                }
            } else {
                break;
            }
        }
        // 处理load/store
        for (auto& inst : block->getInstructions()) {
            if (auto load = dynamic_cast<LoadInst*>(inst.get())) {
                auto alloca = dynamic_cast<AllocaInst*>(load->getPointer());
                if (!alloca || !currentValues.count(alloca) || currentValues[alloca].empty()) continue;
                Value* newValue = currentValues[alloca].top();
                std::vector<Use*> usesToReplace;
                for (auto use : load->getUses()) {
                    if (use && use->getUser()) usesToReplace.push_back(use);
                }
                for (auto use : usesToReplace) {
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        userInst->replaceOperand(use->getIndex(), newValue);
                    }
                }
                deadInsts[alloca].insert(load);
            } else if (auto store = dynamic_cast<StoreInst*>(inst.get())) {
                auto alloca = dynamic_cast<AllocaInst*>(store->getPointer());
                if (!alloca || !currentValues.count(alloca)) continue;
                Value* storeValue = store->getValue();
                currentValues[alloca].push(storeValue);
                deadInsts[alloca].insert(store);
            }
        }
        // 处理phi输入
        for (auto succ : block->getSuccessors()) {
            for (auto& inst : succ->getInstructions()) {
                if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                    auto alloca = phi->getAlloca();
                    if (!alloca || !currentValues.count(alloca)) continue;
                    Value* incomingValue = currentValues[alloca].empty() ? nullptr : currentValues[alloca].top();
                    phi->addIncoming(incomingValue, block);
                } else {
                    break;
                }
            }
        }
        // 恢复栈
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                auto alloca = phi->getAlloca();
                if (currentValues.count(alloca)) {
                    currentValues[alloca].pop();
                }
            }
        }
        for (auto& inst : block->getInstructions()) {
            if (auto store = dynamic_cast<StoreInst*>(inst.get())) {
                auto alloca = dynamic_cast<AllocaInst*>(store->getPointer());
                if (currentValues.count(alloca)) {
                    currentValues[alloca].pop();
                }
            }
        }
    }
}

void Mem2RegNewPass::removeUnusedAlloca(Function* func) {
    for (auto& bb : func->getBasicBlocks()) {
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto alloca = dynamic_cast<AllocaInst*>(it->get())) {
                if (alloca->getUses().empty()) {
                    it = instList.erase(it);
                    continue;
                }
            }
            ++it;
        }
    }
}

bool Mem2RegNewPass::runOnFunction(Function* function) {
    DominatorTree domTree(function);
    domTree.build();
    std::vector<AllocaInst*> candidates;
    collectCandidates(function, candidates);
    std::map<AllocaInst*, std::set<Instruction*>> deadInsts;
    for (auto alloca : candidates) {
        insertPhiNodes(alloca, function, domTree);
    }
    renameVariables(function, candidates, deadInsts, domTree);
    // 删除所有dead指令
    for (auto& [alloca, insts] : deadInsts) {
        for (auto inst : insts) {
            removeInstruction(inst);
        }
    }
    removeUnusedAlloca(function);
    return true;
} 
