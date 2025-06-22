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
#include <unordered_map>

#include "ir/IRPass.h"
#include "ir/IRPassManager.h"
/*class Mem2RegPass : public IRPass {
public:
  void run(Function& func) override;  // 核心优化逻辑
};*/

namespace IR {

class DominatorTree {
public:
    std::map<sysy::BasicBlock*, sysy::BasicBlock*> idom;
    sysy::BasicBlock* intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2);
private:
    sysy::Function* function;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> doms;
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> children;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> dominanceFrontier;
    
    // 位向量支持
    std::vector<bool> dominanceBitVector;
    std::unordered_map<sysy::BasicBlock*, size_t> blockIndexMap;
    size_t numBlocks;

    // 私有方法
    void computeDominance();
    void computeDominanceFrontier();
    void computeReversePostOrder(sysy::BasicBlock* entry, std::vector<sysy::BasicBlock*>& order);
    
    // 位向量操作方法
    void initializeBitVectors();
    void convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, std::vector<bool>& bitVector);
    void convertBitVectorToSet(const std::vector<bool>& bitVector, std::set<sysy::BasicBlock*>& domSet);
    void intersectBitVectors(std::vector<bool>& result, const std::vector<bool>& v1, const std::vector<bool>& v2);

public:
    explicit DominatorTree(sysy::Function* f) : function(f) {}
    
    // 获取当前分析的函数
    sysy::Function* getFunction() const { return function; }
    
    void build();
    bool dominates(sysy::BasicBlock* a, sysy::BasicBlock* b);
    void getDominanceOrder(std::vector<sysy::BasicBlock*>& order);
    const std::vector<sysy::BasicBlock*>& getChildren(sysy::BasicBlock* block) const;
    const std::set<sysy::BasicBlock*>& getDominators(sysy::BasicBlock* block) const;
    const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& getDominanceFrontier() const;
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& getIdom() const { return idom; }
    void getDominanceOrderDFS(std::vector<sysy::BasicBlock*>& order);
};



class Mem2RegPass : public IRpass::FunctionPass {
private:
    struct VariableState {
        std::stack<sysy::Value*> stack;
        std::set<sysy::Instruction*> deadInstructions;
    };
    
    // 新增：安全的指令删除方法
    void removeInstruction(sysy::Instruction* inst);
    
    // 新增循环检测相关方法
    bool isLoopHeader(sysy::BasicBlock* block, DominatorTree& domTree);
    bool isLoopLatch(sysy::BasicBlock* block, DominatorTree& domTree);
    bool isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header, DominatorTree& domTree);
    std::set<sysy::BasicBlock*> getLoopBlocks(sysy::BasicBlock* header, DominatorTree& domTree);
    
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
                       DominatorTree& domTree);
    void renameVariables(sysy::Function* function,
                        std::vector<sysy::AllocaInst*>& candidates,
                        std::map<sysy::AllocaInst*, VariableState>& states,
                        DominatorTree& domTree);
    void replaceAllUses(sysy::LoadInst* load, sysy::Value* newValue);
    bool hasSingleStore(sysy::AllocaInst* alloca);
    bool optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, DominatorTree& domTree);
    sysy::Value* getUndefValue(sysy::Type* type);

    // 缓存支配树实例
    std::unique_ptr<DominatorTree> domTree;
    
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
        DominatorTree& domTree,
        std::map<sysy::BasicBlock*, std::map<sysy::AllocaInst*, size_t>>& stackDepths
    );

    std::map<sysy::BasicBlock*, std::set<sysy::AllocaInst*>> loopModifiedVars;

    bool isLoopExitBlock(sysy::BasicBlock* block, DominatorTree& domTree);
    std::vector<sysy::BasicBlock*> getLoopHeadersForExit(sysy::BasicBlock* exitBlock, DominatorTree& domTree);
    sysy::Value* findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca, DominatorTree& domTree);

    // 新增：删除多余的全局变量load指令
    void removeRedundantGlobalLoads(sysy::Function* function);

    void renameVariablesDFS(
        sysy::BasicBlock* block,
        std::map<sysy::AllocaInst*, std::stack<sysy::Value*>> valueStack,
        std::vector<sysy::AllocaInst*>& candidates,
        std::map<sysy::AllocaInst*, VariableState>& states,
        DominatorTree& domTree);

public:
    Mem2RegPass() : IRpass::FunctionPass("Mem2Reg") {}
    bool runOnFunction(sysy::Function *function) override;
    const char* getPassName() const { return "Mem2Reg"; }
};


} 


#endif