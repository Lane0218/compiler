#pragma once

#include "ir/passes/LoopOptimization.h"
#include "ir/analysis/LoopAnalysis.h"
#include "utils/Debug.h"
#include <iostream>

namespace IRpass
{

// 循环不变量外提 (LICM - Loop Invariant Code Motion)
void LICM(sysy::Function* function, const std::vector<LoopAnalysis::Loop>& loops);

} // namespace IRpass
