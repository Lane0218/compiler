#pragma once
#include "IR.h"
#include "IRBuilder.h"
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
// 新增：安全删除基本块（处理CFG连接、phi节点等）
void removeBasicBlockSafe(sysy::BasicBlock* block);
// 新增：清理phi节点中来自指定前驱的incoming值
void removePhiIncomingFrom(sysy::BasicBlock* block, sysy::BasicBlock* pred);
// 克隆单条指令（无虚clone，需类型分发）
std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* inst);
void cloneInstructions(sysy::BasicBlock* src, sysy::BasicBlock* dst, std::map<sysy::Value*, sysy::Value*>& valueMap);
// 克隆指令到指定位置
void cloneInstructionsAt(sysy::BasicBlock* src, sysy::BasicBlock* dst,
                         std::list<std::unique_ptr<sysy::Instruction>>::iterator insertPos,
                         std::map<sysy::Value*, sysy::Value*>& valueMap);

}
