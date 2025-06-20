#pragma once
#include "ir/IR.h"

namespace IRpass 
{
// 通用IR指令删除工具函数
void removeInstruction(sysy::Instruction* inst);
}
