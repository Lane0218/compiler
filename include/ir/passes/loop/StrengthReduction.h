#pragma once

#include "ir/IRPassManager.h"
#include "utils/Debug.h"
#include <iostream>

namespace IRpass
{

class Loop;

// 强度削弱 (Strength Reduction)
void StrengthReduction(sysy::Function* function, const std::vector<IRpass::Loop>& loops);

} // namespace IRpass 