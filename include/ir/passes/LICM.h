#pragma once
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include <vector>

namespace IRpass {
    void LICM(sysy::Function* function, const std::vector<IRpass::LoopAnalysis::Loop>& loops);
} 