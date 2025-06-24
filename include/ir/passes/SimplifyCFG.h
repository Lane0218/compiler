#pragma once
#include "ir/IR.h"
#include "ir/IRPassManager.h"


namespace IRpass {
// 简化控制流图：恒定条件分支折叠、无用块删除
class SimplifyCFG : public FunctionPass {
public:
    SimplifyCFG() : FunctionPass("SimplifyCFG") {}
    // 返回是否有变化
    bool runOnTarget(sysy::Function* func) override;
    bool runonfunction(sysy::Function* func);
};
}
