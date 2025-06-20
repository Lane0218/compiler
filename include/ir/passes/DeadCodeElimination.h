// 死代码消除

#ifndef IR_DEADCODEELIMINATION_H
#define IR_DEADCODEELIMINATION_H

#include "ir/IRPass.h"
#include "ir/IR.h"
#include "analysis/IRLivenessAnalysis.h"
#include <set>
#include <vector>

namespace pass {

class DeadCodeElimination : public FunctionPass {
private:
    int instructionsRemoved;
    int variablesRemoved;
    
    // 使用IR活跃性分析的结果
    std::unique_ptr<sysy::IRLivenessAnalysis> livenessAnalysis;
    
    // 检查指令是否有副作用（不能删除）
    bool hasSideEffects(sysy::Instruction* inst);
    
    // 检查指令的结果是否被使用（基于活跃性分析）
    bool isValueUsed(sysy::Instruction* inst);
    
    // 删除死代码
    void removeDeadCode(sysy::Function* function);

public:
    DeadCodeElimination() : FunctionPass("DeadCodeElimination"), 
                           instructionsRemoved(0), variablesRemoved(0) {}
    
    bool runOnFunction(sysy::Function* function) override;
    
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace pass

#endif // IR_DEADCODEELIMINATION_H
