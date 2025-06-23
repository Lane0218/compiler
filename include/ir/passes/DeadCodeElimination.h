// 死代码消除

#ifndef IR_DEADCODEELIMINATION_H
#define IR_DEADCODEELIMINATION_H

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include <set>
#include <vector>

namespace IRpass {

class DeadCodeElimination : public IRpass::FunctionPass {
private:
    int instructionsRemoved;
    int variablesRemoved;
    
    // 检查指令是否有副作用（不能删除）
    bool hasSideEffects(sysy::Instruction* inst);
    
    // 检查指令的结果是否被使用
    bool isValueUsed(sysy::Instruction* inst);
    
    // 删除死代码
    void removeDeadCode(sysy::Function* function);

    // 执行激进死代码删除 (ADCE)
    void performADCE(sysy::Function* function);

public:
    DeadCodeElimination() : IRpass::FunctionPass("DeadCodeElimination"), 
                           instructionsRemoved(0), variablesRemoved(0) {}
    
    bool runOnFunction(sysy::Function* function) override;
    
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace IR

#endif // IR_DEADCODEELIMINATION_H
