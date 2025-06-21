// 公共子表达式消除
#pragma once

#include "ir/IR.h"
#include <unordered_map>
#include <string>

namespace IRpass
{

// 公共子表达式消除（CSE）Pass类
class CSE {
public:
    CSE() = default;

    bool runOnFunction(sysy::Function* function);

private:
    bool isCSECandidate(sysy::Instruction* inst);

    std::string getExprKey(sysy::Instruction* inst);

    void reset();

    // 哈希表：表达式字符串 -> 指令
    std::unordered_map<std::string, sysy::Instruction*> exprTable;
};

} // namespace IRpass
