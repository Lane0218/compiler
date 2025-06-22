// 循环优化
#pragma once
#include "ir/IR.h"
#include "ir/IRPass.h"
#include <set>
#include <vector>


namespace IRpass {

class LoopOptimizationPass : public FunctionPass {
public:
    LoopOptimizationPass() : FunctionPass("LoopOptimization") {}
    
    bool runOnFunction(sysy::Function* function) override;
    const char* getPassName() const;
};

} // namespace IRpass
