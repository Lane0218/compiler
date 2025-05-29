// Mem2Reg.h
#pragma once

#include "ir.h"
#include <vector>
#include <map>
#include <set>
#include <stack>
#include <queue>

#include "IRPass.h"
/*class Mem2RegPass : public IRPass {
public:
  void run(Function& func) override;  // 核心优化逻辑
};*/

namespace pass {

class DominatorTree {
private:
    Function* function;
    std::map<BasicBlock*, std::set<BasicBlock*>> doms;
    std::map<BasicBlock*, BasicBlock*> idom;
    std::map<BasicBlock*, std::set<BasicBlock*>> dominanceFrontier;

    void computeDominance();
    void computeDominanceFrontier();
    
public:
    DominatorTree(Function* func) : function(func) {}
    
    void build();
    bool dominates(BasicBlock* a, BasicBlock* b);
    const std::map<BasicBlock*, std::set<BasicBlock*>>& getDominanceFrontier() const {
        return dominanceFrontier;
    }
};

class Mem2Reg : public IRPass{
private:
    Function* function;
    DominatorTree domTree;
    std::vector<AllocaInst*> candidates;
    
    // For SSA construction
    struct VariableState {
        std::stack<Value*> stack;
        std::set<Instruction*> deadInstructions;
    };
    
    void collectCandidates();
    void insertPhiNodes(AllocaInst* alloca);
    void renameVariables(BasicBlock* block, AllocaInst* alloca, 
                         std::map<AllocaInst*, VariableState>& states);
    void removeDeadInstructions(AllocaInst* alloca, 
                                const std::set<Instruction*>& deadInstructions);
    
public:
    Mem2Reg(Function* func) : function(func), domTree(func) {}
    
    //bool run();
      void run(Function& func) override {
      Mem2Reg mem2reg(&func);
      mem2reg.run();
    }
};

} 

