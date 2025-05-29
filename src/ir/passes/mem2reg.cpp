#include "mem2reg.h"
#include <algorithm>

namespace pass {

using namespace std;

void DominatorTree::computeDominance() {
    BasicBlock* entry = function->getEntryBlock();
    
    // Initialize
    for (auto& block : function->getBasicBlocks()) {
        doms[block].clear();
        if (block == entry) {
            doms[block].insert(block);
        } else {
            for (auto& b : function->getBasicBlocks()) {
                doms[block].insert(b);
            }
        }
    }
    
    // Iterative algorithm
    bool changed = true;
    while (changed) {
        changed = false;
        
        for (auto& block : function->getBasicBlocks()) {
            if (block == entry) continue;
            
            set<BasicBlock*> newDoms;
            bool firstPred = true;
            
            for (auto pred : block->getPredecessors()) {
                if (firstPred) {
                    newDoms = doms[pred];
                    firstPred = false;
                } else {
                    set<BasicBlock*> intersection;
                    set_intersection(
                        newDoms.begin(), newDoms.end(),
                        doms[pred].begin(), doms[pred].end(),
                        inserter(intersection, intersection.begin())
                    );
                    newDoms = move(intersection);
                }
            }
            
            newDoms.insert(block);
            if (newDoms != doms[block]) {
                doms[block] = newDoms;
                changed = true;
            }
        }
    }
    
    // Build immediate dominators
    for (auto& block : function->getBasicBlocks()) {
        if (block == entry) {
            idom[block] = nullptr;
            continue;
        }
        
        set<BasicBlock*> temp = doms[block];
        temp.erase(block);
        
        for (auto d : temp) {
            bool isIDom = true;
            for (auto d2 : temp) {
                if (d == d2) continue;
                if (doms[d].count(d2)) {
                    isIDom = false;
                    break;
                }
            }
            if (isIDom) {
                idom[block] = d;
                break;
            }
        }
    }
}

void DominatorTree::computeDominanceFrontier() {
    for (auto& block : function->getBasicBlocks()) {
        if (block->getPredecessors().size() < 2) continue;
        
        for (auto pred : block->getPredecessors()) {
            BasicBlock* runner = pred;
            while (runner != idom[block] && runner) {
                dominanceFrontier[runner].insert(block);
                runner = idom[runner];
            }
        }
    }
}

void DominatorTree::build() {
    computeDominance();
    computeDominanceFrontier();
}

bool DominatorTree::dominates(BasicBlock* a, BasicBlock* b) {
    return doms[b].count(a);
}

void Mem2Reg::collectCandidates() {
    BasicBlock* entry = function->getEntryBlock();
    
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<AllocaInst*>(inst.get())) {
            // Only promote scalar variables
            Type* baseType = alloca->getType()->as<PointerType>()->getBaseType();
            if (!baseType->isArray()) {
                candidates.push_back(alloca);
            }
        }
    }
}

void Mem2Reg::insertPhiNodes(AllocaInst* alloca) {
    set<BasicBlock*> worklist;
    set<BasicBlock*> phiBlocks;
    
    // Find all blocks with stores
    for (auto use : alloca->getUses()) {
        if (auto store = dynamic_cast<StoreInst*>(use->getUser())) {
            if (store->getPointer() == alloca) {
                worklist.insert(store->getParent());
            }
        }
    }
    
    // Insert phi nodes in dominance frontier
    while (!worklist.empty()) {
        BasicBlock* block = *worklist.begin();
        worklist.erase(worklist.begin());
        
        for (auto frontier : domTree.getDominanceFrontier()[block]) {
            if (phiBlocks.insert(frontier).second) {
                // Create phi instruction
                auto phi = new Instruction(Value::kPhi, 
                    alloca->getType()->as<PointerType>()->getBaseType(),
                    frontier,
                    "phi." + alloca->getName());
                
                // Insert at the beginning of the block
                frontier->getInstructions().push_front(unique_ptr<Instruction>(phi));
                worklist.insert(frontier);
            }
        }
    }
}

void Mem2Reg::renameVariables(BasicBlock* block, AllocaInst* alloca, 
                             map<AllocaInst*, VariableState>& states) {
    VariableState& state = states[alloca];
    
    // Process phi instructions first
    for (auto& inst : block->getInstructions()) {
        if (auto phi = dynamic_cast<Instruction*>(inst.get())) {
            if (phi->getKind() == Value::kPhi) {
                state.stack.push(phi);
            }
        } else {
            break; // Only phis at the beginning
        }
    }
    
    // Rename instructions in this block
    for (auto& inst : block->getInstructions()) {
        // Handle store instructions
        if (auto store = dynamic_cast<StoreInst*>(inst.get())) {
            if (store->getPointer() == alloca) {
                state.stack.push(store->getValue());
                state.deadInstructions.insert(store);
            }
        }
        // Handle load instructions
        else if (auto load = dynamic_cast<LoadInst*>(inst.get())) {
            if (load->getPointer() == alloca) {
                if (!state.stack.empty()) {
                    load->replaceAllUsesWith(state.stack.top());
                    state.deadInstructions.insert(load);
                }
            }
        }
    }
    
    // Rename phi instructions in successors
    for (auto succ : block->getSuccessors()) {
        for (auto& inst : succ->getInstructions()) {
            if (auto phi = dynamic_cast<Instruction*>(inst.get())) {
                if (phi->getKind() == Value::kPhi) {
                    // Find the incoming value for this predecessor
                    Value* incoming = state.stack.empty() ? nullptr : state.stack.top();
                    // Add operand to phi (block, value)
                    phi->addOperand(block);
                    phi->addOperand(incoming);
                } else {
                    break; // Only phis at the beginning
                }
            }
        }
    }
    
    // Recursive call for children in dominator tree
    for (auto& child : function->getBasicBlocks()) {
        if (domTree.dominates(block, child) && block != child) {
            renameVariables(child, alloca, states);
        }
    }
    
    // Pop stack for stores in this block
    for (auto& inst : block->getInstructions()) {
        if (auto store = dynamic_cast<StoreInst*>(inst.get())) {
            if (store->getPointer() == alloca && !state.stack.empty()) {
                state.stack.pop();
            }
        }
    }
}

void Mem2Reg::removeDeadInstructions(AllocaInst* alloca, 
                                    const set<Instruction*>& deadInstructions) {
    // Remove dead instructions from all blocks
    for (auto& block : function->getBasicBlocks()) {
        auto& instList = block->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ) {
            if (deadInstructions.count(it->get())) {
                it = instList.erase(it);
            } else {
                ++it;
            }
        }
    }
    
    // Remove the alloca itself
    auto& entryInsts = function->getEntryBlock()->getInstructions();
    entryInsts.remove_if([alloca](auto& ptr) {
        return ptr.get() == alloca;
    });
}

bool Mem2Reg::run() {
    // Build dominator tree
    domTree.build();
    
    // Collect candidate allocas
    collectCandidates();
    if (candidates.empty()) {
        return false;
    }
    
    // Process each candidate
    for (auto alloca : candidates) {
        // Insert phi nodes
        insertPhiNodes(alloca);
        
        // Prepare for renaming
        map<AllocaInst*, VariableState> states;
        
        // Initialize with undef values
        Value* undef = nullptr;
        Type* baseType = alloca->getType()->as<PointerType>()->getBaseType();
        if (baseType->isI32()) {
            undef = ConstantValue::get(0);
        } else if (baseType->isFloat()) {
            undef = ConstantValue::get(0.0f);
        } else if (baseType->isI1()) {
            undef = ConstantValue::get(false);
        }
        
        states[alloca].stack.push(undef);
        
        // Perform variable renaming
        renameVariables(function->getEntryBlock(), alloca, states);
        
        // Remove dead instructions
        removeDeadInstructions(alloca, states[alloca].deadInstructions);
    }
    
    return true;
}

} 