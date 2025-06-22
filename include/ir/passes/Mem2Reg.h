// Mem2Reg.h
#ifndef MEM2REG_H
#define MEM2REG_H

#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/DominatorTree.h"
#include <vector>
#include <map>
#include <set>
#include <stack>
#include <queue>
#include <unordered_map>

#include "ir/IRPass.h"
#include "ir/IRPassManager.h"
/*class Mem2RegPass : public IRPass {
public:
  void run(Function& func) override;  // 核心优化逻辑
};*/

namespace IR {

class Mem2RegPass : public IRpass::FunctionPass {
private:
    struct VariableState {
        std::stack<sysy::Value*> stack;
        std::set<sysy::Instruction*> deadInstructions;
    };
    
    // 新增：安全的指令删除方法
    void removeInstruction(sysy::Instruction* inst);
    
    // 新增循环检测相关方法
    bool isLoopHeader(sysy::BasicBlock* block, IRpass::DominatorTree& domTree);
    bool isLoopLatch(sysy::BasicBlock* block, IRpass::DominatorTree& domTree);
    bool isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header, IRpass::DominatorTree& domTree);
    std::set<sysy::BasicBlock*> getLoopBlocks(sysy::BasicBlock* header, IRpass::DominatorTree& domTree);
    
    // 新增变量值追踪相关方法
    void trackVariableValues(sysy::Function* func,
                           std::map<sysy::AllocaInst*, sysy::Value*>& currentValue,
                           std::vector<sysy::Instruction*>& toRemove);
    void removeDeadInstructions(sysy::Function* func,
                              const std::vector<sysy::Instruction*>& toRemove);
    void removeUnusedAlloca(sysy::Function* func);
    
    bool isAllocaPromotable(sysy::AllocaInst* alloca);
    std::set<sysy::BasicBlock*> computeLiveInBlocks(sysy::AllocaInst* alloca);
    void collectCandidates(sysy::Function* func, 
                           std::vector<sysy::AllocaInst*>& candidates);
    void insertPhiNodes(sysy::AllocaInst* alloca, 
                       sysy::Function* func,
                       IRpass::DominatorTree& domTree);
    void renameVariables(sysy::Function* function,
                        std::vector<sysy::AllocaInst*>& candidates,
                        std::map<sysy::AllocaInst*, VariableState>& states,
                        IRpass::DominatorTree& domTree);
    void replaceAllUses(sysy::LoadInst* load, sysy::Value* newValue);
    bool hasSingleStore(sysy::AllocaInst* alloca);
    bool optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, IRpass::DominatorTree& domTree);
    sysy::Value* getUndefValue(sysy::Type* type);

    // 缓存支配树实例
    std::unique_ptr<IRpass::DominatorTree> domTree;
    
    // 循环信息缓存
    std::set<sysy::BasicBlock*> loopInfoCache;
    
    // 支配边界缓存
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> cachedDF;
    
    // 变量状态管理
    std::map<sysy::AllocaInst*, VariableState> states;
    
    
    // 预计算的store指令映射
    std::map<sysy::AllocaInst*, std::vector<sysy::StoreInst*>> stores;
    
    // 辅助函数声明
    void computeLoopInfo(sysy::Function* func);
    void removeDeadInstructions();
    
    // 新增：用于批量处理Phi节点的数据结构
    std::map<sysy::BasicBlock*, std::vector<sysy::AllocaInst*>> phiInsertionMap;

    // 辅助方法
    void processPendingPhiNodes();

    void renameVariablesInBlock(
        sysy::BasicBlock* block,
        std::map<sysy::AllocaInst*, std::stack<sysy::Value*>>& currentValues,
        std::map<sysy::AllocaInst*, VariableState>& states,
        IRpass::DominatorTree& domTree,
        std::map<sysy::BasicBlock*, std::map<sysy::AllocaInst*, size_t>>& stackDepths
    );

    std::map<sysy::BasicBlock*, std::set<sysy::AllocaInst*>> loopModifiedVars;

    bool isLoopExitBlock(sysy::BasicBlock* block, IRpass::DominatorTree& domTree);
    std::vector<sysy::BasicBlock*> getLoopHeadersForExit(sysy::BasicBlock* exitBlock, IRpass::DominatorTree& domTree);
    sysy::Value* findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca, IRpass::DominatorTree& domTree);

    // 新增：删除多余的全局变量load指令
    void removeRedundantGlobalLoads(sysy::Function* function);

    void renameVariablesDFS(
        sysy::BasicBlock* block,
        std::map<sysy::AllocaInst*, std::stack<sysy::Value*>> valueStack,
        std::vector<sysy::AllocaInst*>& candidates,
        std::map<sysy::AllocaInst*, VariableState>& states,
        IRpass::DominatorTree& domTree);

public:
    Mem2RegPass() : IRpass::FunctionPass("Mem2Reg") {}
    bool runOnFunction(sysy::Function *function) override;
    const char* getPassName() const { return "Mem2Reg"; }
};


} 


#endif