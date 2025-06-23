#pragma once

#include "ir/IRPassManager.h"  
#include "utils/Debug.h"
#include <iostream>

namespace IRpass
{

// 循环不变量外提 (LICM - Loop Invariant Code Motion)
void LICM(sysy::Function* function, const std::vector<Loop>& loops);

} // namespace IRpass
