#include "ir/passes/mem2reg.h"
#include <algorithm>

namespace pass {

using namespace std;

void DominatorTree::computeDominance() {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    // Initialize
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        doms[block].clear();
        if (block == entry) {
            doms[block].insert(block);
        } else {
            for (auto& b_ptr : function->getBasicBlocks()) {
                doms[block].insert(b_ptr.get());
            }
        }
    }
    
    // Iterative algorithm
    bool changed = true;
    while (changed) {
        changed = false;
        
        for (auto& block_ptr : function->getBasicBlocks()) {
            sysy::BasicBlock* block = block_ptr.get();
            if (block == entry) continue;
            
            set<sysy::BasicBlock*> newDoms;
            bool firstPred = true;
            
            for (auto pred : block->getPredecessors()) {
                if (firstPred) {
                    newDoms = doms[pred];
                    firstPred = false;
                } else {
                    set<sysy::BasicBlock*> intersection;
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
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block == entry) {
            idom[block] = nullptr;
            continue;
        }
        
        set<sysy::BasicBlock*> temp = doms[block];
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
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block->getPredecessors().size() < 2) continue;
        
        for (auto pred : block->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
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

bool DominatorTree::dominates(sysy::BasicBlock* a, sysy::BasicBlock* b) {
    return doms[b].count(a);
}

const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& DominatorTree::getDominanceFrontier() const {
    return dominanceFrontier;
}

void DominatorTree::setFunction(sysy::Function* func) {
    function = func;
}

class PhiInst : public sysy::Instruction {
public:
    PhiInst(sysy::Type* type, sysy::BasicBlock* parent, const std::string& name = "")
        : sysy::Instruction(sysy::Value::kPhi, type, parent, name) {}
    
    void addIncoming(sysy::Value* value, sysy::BasicBlock* block) {
        addOperand(value);
        addOperand(block);
    }
    
    int getNumIncomings() const {
        return getNumOperands() / 2;
    }
    
    sysy::Value* getIncomingValue(int i) const {
        return getOperand(2 * i);
    }
    
    sysy::BasicBlock* getIncomingBlock(int i) const {
        return dynamic_cast<sysy::BasicBlock*>(getOperand(2 * i + 1));
    }
    
    void print(std::ostream& os) const override {
        os << getName() << " = phi " << *getType() << " ";
        for (int i = 0; i < getNumIncomings(); i++) {
            if (i != 0) os << ", ";
            os << "[ ";
            getIncomingValue(i)->print(os);
            os << ", ";
            os << getIncomingBlock(i)->getName();
            os << " ]";
        }
    }
};

void Mem2Reg::collectCandidates() {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            // Only promote scalar variables
            sysy::Type* baseType = alloca->getType()->as<sysy::PointerType>()->getBaseType();
            if (!baseType->isArray()) {
                candidates.push_back(alloca);
            }
        }
    }
}

void Mem2Reg::insertPhiNodes(sysy::AllocaInst* alloca) {
    set<sysy::BasicBlock*> worklist;
    set<sysy::BasicBlock*> phiBlocks;
    
    // Find all blocks with stores
    for (auto use : alloca->getUses()) {
        if (auto store = dynamic_cast<sysy::StoreInst*>(use->getUser())) {
            if (store->getPointer() == alloca) {
                worklist.insert(store->getParent());
            }
        }
    }
    
    // Insert phi nodes in dominance frontier
    while (!worklist.empty()) {
        sysy::BasicBlock* block = *worklist.begin();
        worklist.erase(worklist.begin());
        
        auto frontiers = domTree.getDominanceFrontier().find(block);
        if (frontiers != domTree.getDominanceFrontier().end()) {
            for (auto frontier : frontiers->second) {
                if (phiBlocks.insert(frontier).second) {
                    // Create phi instruction
                    auto phi = new PhiInst(
                        alloca->getType()->as<sysy::PointerType>()->getBaseType(),
                        frontier,
                        "phi." + alloca->getName());
                    
                    // Insert at the beginning of the block
                    frontier->getInstructions().push_front(unique_ptr<sysy::Instruction>(phi));
                    worklist.insert(frontier);
                }
            }
        }
    }
}

void Mem2Reg::renameVariables(sysy::BasicBlock* block, sysy::AllocaInst* alloca, 
                             map<sysy::AllocaInst*, VariableState>& states) {
    VariableState& state = states[alloca];
    
    // Process phi instructions first
    for (auto& inst : block->getInstructions()) {
        if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
            if (phi->getKind() == sysy::Value::kPhi) {
                state.stack.push(phi);
            }
        } else {
            break; // Only phis at the beginning
        }
    }
    
    // Rename instructions in this block
    for (auto& inst : block->getInstructions()) {
        // Handle store instructions
        if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
            if (store->getPointer() == alloca) {
                state.stack.push(store->getValue());
                state.deadInstructions.insert(store);
            }
        }
        // Handle load instructions
        else if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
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
            if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                if (phi->getKind() == sysy::Value::kPhi) {
                    // Find the incoming value for this predecessor
                    sysy::Value* incoming = state.stack.empty() ? nullptr : state.stack.top();
                    // Add operand to phi (value, block)
                    phi->addIncoming(incoming, block);
                } else {
                    break; // Only phis at the beginning
                }
            }
        }
    }
    
    // Recursive call for children in dominator tree
    for (auto& child_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* child = child_ptr.get();
        if (domTree.dominates(block, child) && block != child) {
            renameVariables(child, alloca, states);
        }
    }
    
    // Pop stack for stores in this block
    for (auto& inst : block->getInstructions()) {
        if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
            if (store->getPointer() == alloca && !state.stack.empty()) {
                state.stack.pop();
            }
        }
    }
}

void Mem2Reg::removeDeadInstructions(sysy::AllocaInst* alloca, 
                                    const set<sysy::Instruction*>& deadInstructions) {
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

bool Mem2Reg::run(sysy::Function& func) {
    // Build dominator tree
    this->function = &func;
    domTree.setFunction(&func);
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
        map<sysy::AllocaInst*, VariableState> states;
        
        // Initialize with undef values
        sysy::Value* undef = nullptr;
        sysy::Type* baseType = alloca->getType()->as<sysy::PointerType>()->getBaseType();
        if (baseType->isI32()) {
            undef = sysy::ConstantValue::get(0);
        } else if (baseType->isFloat()) {
            undef = sysy::ConstantValue::get(0.0f);
        } else if (baseType->isI1()) {
            undef = sysy::ConstantValue::get(false);
        }
        
        states[alloca].stack.push(undef);
        
        // Perform variable renaming
        renameVariables(function->getEntryBlock(), alloca, states);
        
        // Remove dead instructions
        removeDeadInstructions(alloca, states[alloca].deadInstructions);
    }
    return true;
}
}  // namespace pass