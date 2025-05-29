// Mem2Reg.h
#ifndef MEM2REG_H
#define MEM2REG_H

#include "ir/IR.h"
#include <vector>
#include <map>
#include <set>
#include <stack>
#include <queue>

#include "ir/IRPass.h"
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

class Mem2Reg : public IR::FunctionPass{
private:
    sysy::Function* function;
    DominatorTree domTree;
    std::vector<sysy::AllocaInst*> candidates;
    
    // For SSA construction
    struct VariableState {
        std::stack<sysy::Value*> stack;
        std::set<sysy::Instruction*> deadInstructions;
    };
    
    void collectCandidates();
    void insertPhiNodes(sysy::AllocaInst* alloca);
    void renameVariables(sysy::BasicBlock* block, sysy::AllocaInst* alloca, 
                         std::map<sysy::AllocaInst*, VariableState>& states);
    void removeDeadInstructions(sysy::AllocaInst* alloca, 
                                const std::set<sysy::Instruction*>& deadInstructions);
    
public:
    // 正确写法（显式初始化基类）
    Mem2Reg(sysy::Function* func) 
        : IR::FunctionPass("Mem2Reg"),  // 调用基类构造函数
        function(func), 
        domTree(func) {}
    
    //bool run();
      bool run(sysy::Function& func);/*{
      Mem2Reg mem2reg(&func);
      mem2reg.run();
    }*/
};

} 


#endif