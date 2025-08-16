#pragma once
#include "IR.h"
#include "IRBuilder.h"
#include "IRPassInfo.h"
#include <vector>
#include <ostream>
#include <map>

using namespace sysy;

namespace IRpass
{

// 归纳变量信息结构
struct InductionVariableInfo {
    sysy::PhiInst* phi = nullptr;           // 归纳变量的PHI节点
    sysy::Value* initValue = nullptr;       // 初始值
    sysy::Value* stepValue = nullptr;       // 步长值
    sysy::Instruction* stepInst = nullptr;  // 步长计算指令
    sysy::Value* boundValue = nullptr;      // 边界值
    sysy::Instruction* cmpInst = nullptr;   // 比较指令
    bool isValid = false;                   // 是否有效

    void print(std::ostream& os) const {
        os << "InductionVariableInfo:\n";
        os << "  phi: " << (phi ? phi->getName() : "null") << "\n";
        os << "  initValue: " << (initValue ? initValue->getName() : "null") << "\n";
        os << "  stepValue: " << (stepValue ? stepValue->getName() : "null") << "\n";
        os << "  stepInst: " << (stepInst ? stepInst->getName() : "null") << "\n";
        os << "  boundValue: " << (boundValue ? boundValue->getName() : "null") << "\n";
        os << "  cmpInst: " << (cmpInst ? cmpInst->getName() : "null") << "\n";
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 循环相关指令信息结构
struct LoopInstructionInfo {
    std::vector<InductionVariableInfo> inductionVars;  // 归纳变量列表
    std::vector<sysy::PhiInst*> otherPhis;            // 其他PHI节点
    std::vector<sysy::Instruction*> bodyInsts;        // 循环体指令
    bool isValid = false;                             // 是否有效

    void print(std::ostream& os) const {
        os << "LoopInstructionInfo:\n";
        os << "  inductionVars: " << inductionVars.size() << " variables\n";
        for (size_t i = 0; i < inductionVars.size(); ++i) {
            os << "  [" << i << "] ";
            inductionVars[i].print(os);
        }
        os << "  otherPhis: " << otherPhis.size() << " phi nodes\n";
        os << "  bodyInsts: " << bodyInsts.size() << " instructions\n";
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};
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
// 克隆指令到指定位置
void cloneInstructionsAt(sysy::BasicBlock* src, sysy::BasicBlock* dst,
                         std::list<std::unique_ptr<sysy::Instruction>>::iterator insertPos,
                         std::map<sysy::Value*, sysy::Value*>& valueMap);

// 归纳变量分析函数
InductionVariableInfo analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi);
LoopInstructionInfo analyzeLoopInstructions(Loop* loop);

// 循环交换时的归纳变量处理函数
bool swapInductionVariables(const LoopInstructionInfo& outerInfo,
                           const LoopInstructionInfo& innerInfo,
                           sysy::BasicBlock* outerHeader,
                           sysy::BasicBlock* innerHeader);

}
