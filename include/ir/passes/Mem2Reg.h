#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "analysis/DominatorTree.h"
#include "IRPassInfo.h"
#include <vector>
#include <map>
#include <stack>
#include <unordered_set>
#include <unordered_map>
#include <memory>

namespace sysy {
    class AllocaInst;
    class LoadInst;
    class StoreInst;
    class PhiInst;
    class Instruction;
    class Function;
    class BasicBlock;
    class Value;
    class Type;
}

namespace IRpass {

// 变量状态结构体，用于跟踪mem2reg过程中的状态
struct VariableState {
    std::unordered_set<sysy::Instruction*> deadInstructions; // 需要删除的指令
    std::vector<sysy::PhiInst*> phiNodes; // 插入的Phi节点
};

// Mem2Reg Pass类 - 将内存访问转换为寄存器访问
class Mem2RegPass : public FunctionPass {
private:
    // 安全的指令删除辅助方法
    void removeInstruction(sysy::Instruction* inst);
    
    // 变量重命名（SSA转换的核心）
    void renameVariables(sysy::Function* function,
                        std::vector<sysy::AllocaInst*>& candidates,
                        std::map<sysy::AllocaInst*, VariableState>& states,
                        IRpass::DomTreeInfo* domTreeInfo);
    
    // 删除未使用的alloca指令
    void removeUnusedAlloca(sysy::Function* func);
    
    // 检查alloca是否只有单一store
    bool hasSingleStore(sysy::AllocaInst* alloca);
    
    // 优化单一store的alloca
    bool optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, IRpass::DomTreeInfo* domTreeInfo, IRpass::LoopInfo* loopInfo);
    
    // 获取未定义值
    sysy::Value* getUndefValue(sysy::Type* type);
    
    // 收集可提升的alloca候选
    void collectCandidates(sysy::Function* func, std::vector<sysy::AllocaInst*>& candidates);
    
    // 插入Phi节点
    void insertPhiNodes(sysy::AllocaInst* alloca, sysy::Function* function, IRpass::DomTreeInfo* domTreeInfo);
    
    // 检查alloca是否可提升
    bool isAllocaPromotable(sysy::AllocaInst* alloca);
    
    // 删除死亡指令
    void removeDeadInstructions(sysy::Function* func, const std::vector<sysy::Instruction*>& toRemove);
    void getDFSDomOrder(
        sysy::BasicBlock* entry,
        IRpass::DomTreeInfo* domTreeInfo,
        std::vector<sysy::BasicBlock*>& dfsOrder
    );

    // 数组访问优化
    bool optimizeArrayAccess(sysy::Function* function);
    bool optimizeGEPInstructions(sysy::Function* function);
    bool optimizeLoadInstructions(sysy::Function* function);
    std::string getGEPKey(sysy::GetElementPtrInst* gep);
    std::string getLoadKey(sysy::LoadInst* load);
    bool optimizeAndReplaceGEPInstructions(sysy::Function* function);

    // 性能优化：预收集的store信息缓存
    std::unordered_map<sysy::AllocaInst*, std::unordered_set<sysy::BasicBlock*>> currentAllocaStoreMap;

public:
    Mem2RegPass() : FunctionPass("Mem2Reg") {}

    bool runOnTarget(sysy::Function* function) override;
};

} // namespace IRpass
