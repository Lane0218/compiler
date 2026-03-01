#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "passes/IRUtils.h"
#include <vector>
#include <memory>

namespace IRpass {

// 前向声明
class Loop;
class ParallelizabilityInfo;
class IRPassInfoManager;

// 循环组件结构（增强版，包含归纳变量信息）
struct LoopComponents {
    sysy::BasicBlock* header = nullptr;      // 循环头
    sysy::BasicBlock* latch = nullptr;       // 锁存块
    sysy::BasicBlock* exit = nullptr;        // 出口块
    sysy::BasicBlock* body = nullptr;        // 循环体
    sysy::Value* inductionVar = nullptr;     // 归纳变量（保持兼容性）
    sysy::Value* bound = nullptr;            // 循环边界（保持兼容性）
    std::vector<IRpass::InductionVariableInfo> inductionVars;  // 归纳变量信息
    bool isValid = false;                    // 是否有效
};

// 循环体提取信息结构（按照参考实现）
struct LoopBodyInfo {
    sysy::Function* extractedFunction = nullptr;  // 提取的循环体函数
    sysy::Instruction* callInst = nullptr;        // 调用指令
    sysy::BasicBlock* callBlock = nullptr;        // 调用所在的基本块
    bool isValid = false;                         // 是否有效

    void print(std::ostream& os) const {
        os << "LoopBodyInfo:\n";
        os << "  extractedFunction: " << (extractedFunction ? extractedFunction->getName() : "null") << "\n";
        os << "  callInst: " << (callInst ? callInst->getName() : "null") << "\n";
        os << "  callBlock: " << (callBlock ? callBlock->getName() : "null") << "\n";
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 循环交换优化 (Loop Interchange)
bool runLoopInterchange(sysy::Function* function, const std::vector<Loop*>& loops, IRPassInfoManager* passInfo);

} // namespace IRpass
