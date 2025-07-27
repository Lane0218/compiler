#include "IRBuilder.h"
void removeDeadInstructions(sysy::Function* func, const std::vector<sysy::Instruction*>& toRemove);
// 克隆单条指令（无虚clone，需类型分发）
std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* inst);
void cloneInstructions(sysy::BasicBlock* src, sysy::BasicBlock* dst, std::map<sysy::Value*, sysy::Value*>& valueMap); 