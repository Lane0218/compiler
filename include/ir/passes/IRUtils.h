#pragma once
#include "IR.h"
#include <vector>
#include <ostream>

using namespace sysy;
namespace IRpass 
{
// 通用IR指令删除工具函数
void removeInstruction(sysy::Instruction* inst);
void printCFG(sysy::Function* func, std::ostream& os);
// 新增：统一重命名SSA变量和基本块
void renameSSA(sysy::Function* func);
// 新增：批量安全删除指令
void removeDeadInstructions(sysy::Function* func, const std::vector<sysy::Instruction*>& toRemove);
void cloneInstructions(sysy::BasicBlock* src, sysy::BasicBlock* dst, std::map<sysy::Value*, sysy::Value*>& valueMap);
}
