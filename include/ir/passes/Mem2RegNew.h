#pragma once

#include "ir/IR.h"
#include "ir/IRPass.h"
#include "ir/analysis/DominatorTree.h"
#include <map>
#include <set>
#include <vector>
#include <queue>

namespace sysy {
class AllocaInst;
class Function;
class BasicBlock;
class Instruction;
class Value;
class Type;
}

namespace IRpass {

class Mem2RegNewPass : public IRpass::FunctionPass {
public:
    Mem2RegNewPass() : IRpass::FunctionPass("Mem2RegNew") {}
    bool runOnFunction(sysy::Function* function) override;

private:
    void removeInstruction(sysy::Instruction* inst);
    void collectCandidates(sysy::Function* func, std::vector<sysy::AllocaInst*>& candidates);
    bool isAllocaPromotable(sysy::AllocaInst* alloca);

    void insertPhiNodes(sysy::AllocaInst* alloca, sysy::Function* func, DominatorTree& domTree);
    void renameVariables(sysy::Function* function,
                         std::vector<sysy::AllocaInst*>& candidates,
                         std::map<sysy::AllocaInst*, std::set<sysy::Instruction*>>& deadInsts,
                         DominatorTree& domTree);

    void removeUnusedAlloca(sysy::Function* func);
};

} // namespace pass 