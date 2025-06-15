// Mem2Reg.h
#ifndef MEM2REG_H
#define MEM2REG_H

#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include <vector>
#include <map>
#include <set>
#include <stack>
#include <queue>

#include "ir/IRPass.h"
#include "ir/IRPassManager.h"
/*class Mem2RegPass : public IRPass {
public:
  void run(Function& func) override;  // 核心优化逻辑
};*/

namespace pass {

class DominatorTree {
private:
    sysy::Function* function;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> doms;
    std::map<sysy::BasicBlock*, sysy::BasicBlock*> idom;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> dominanceFrontier;
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> children; // 添加
public:
    const std::vector<sysy::BasicBlock*>& getChildren(sysy::BasicBlock* block) const;
    //const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& getDominanceFrontier() const;

    void computeDominance();
    void computeDominanceFrontier();
    
    
public:
    void setFunction(sysy::Function* func);  // 添加声明
    DominatorTree(sysy::Function* func) : function(func) {}
    
    void build();
    bool dominates(sysy::BasicBlock* a, sysy::BasicBlock* b);
    const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& getDominanceFrontier() const ;
};



class Mem2RegPass : public pass::FunctionPass {
private:
    struct VariableState {
        std::stack<sysy::Value*> stack;
        std::set<sysy::Instruction*> deadInstructions;
    };
    
    bool isAllocaPromotable(sysy::AllocaInst* alloca);
    std::set<sysy::BasicBlock*> computeLiveInBlocks(sysy::AllocaInst* alloca);
    void collectCandidates(sysy::Function* func, 
                           std::vector<sysy::AllocaInst*>& candidates);
    void insertPhiNodes(sysy::AllocaInst* alloca, 
                       sysy::Function* func,
                       DominatorTree& domTree);
    void renameVariables(sysy::BasicBlock* block, 
                         sysy::AllocaInst* alloca, 
                         std::map<sysy::AllocaInst*, VariableState>& states,
                         sysy::Function* func,
                         DominatorTree& domTree);
    void removeDeadInstructions(sysy::AllocaInst* alloca, 
                                const std::set<sysy::Instruction*>& deadInstructions,
                                sysy::Function* func);
    sysy::PhiInst* createPhiNode(sysy::BasicBlock* block, sysy::AllocaInst* alloca);
    
public:
    Mem2RegPass() : pass::FunctionPass("Mem2Reg") {}  // 无参构造函数

    bool runOnFunction(sysy::Function *function) override;
    sysy::Value* getUndefValue(sysy::Type* type);
};


} 


#endif