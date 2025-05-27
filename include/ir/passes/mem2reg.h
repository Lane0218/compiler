// Mem2Reg.h
#pragma once
#include "IRPass.h"
class Mem2RegPass : public IRPass {
public:
  void run(Function& func) override;  // 核心优化逻辑
};