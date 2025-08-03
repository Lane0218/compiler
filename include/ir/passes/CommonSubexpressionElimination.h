// 公共子表达式消除
#pragma once

#include "IR.h"
#include "IRPassManager.h"  
#include <unordered_map>
#include <string>

namespace IRpass
{

// 公共子表达式消除（CSE）Pass类
class CSE : public FunctionPass {
public:
    CSE() : FunctionPass("CSE") {}

    bool runOnTarget(sysy::Function* function) override;

private:
    bool isCSECandidate(sysy::Instruction* inst);

    std::string getExprKey(sysy::Instruction* inst);

    void reset();

    void clearLoadCache();

    // 哈希表：表达式字符串 -> 指令
    std::unordered_map<std::string, sysy::Instruction*> exprTable;
};

} // namespace IRpass
