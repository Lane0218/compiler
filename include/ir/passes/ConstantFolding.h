// 常量折叠

#pragma once

#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/IRPass.h"
#include "ir/IRPassManager.h"

#include <unordered_map>
#include <map>
#include <vector>

namespace IRpass {

class ConstantPropagation : public FunctionPass {
private:
    // 用于存储已知的常量值（变量 -> 常量）
    std::unordered_map<sysy::Value*, sysy::Value*> constantMap;
    
    // 用于存储每个基本块的传入值
    std::map<sysy::BasicBlock*, std::vector<sysy::Value*>> incomingVals;
    
    // 当前处理的 alloca 指令
    sysy::AllocaInst* currentAlloca;
    
    // 当前处理的基本块
    sysy::BasicBlock* block;

    // 判断一个值是否是常量（包括常量值和已知的常量变量）
    bool isConstantValue(sysy::Value* value);

    // 尝试折叠二元运算指令（如 add, sub, mul 等）
    sysy::Value* foldBinaryInst(sysy::BinaryInst* inst);

    // 尝试折叠一元运算指令（如 neg, not 等）
    sysy::Value* foldUnaryInst(sysy::UnaryInst* inst);

    // 尝试折叠比较指令（如 icmp, fcmp）
    sysy::Value* foldCmpInst(sysy::Instruction* inst);

    // 尝试折叠转换指令（如 ftoi, itof）
    sysy::Value* foldCastInst(sysy::Instruction* inst);

    // 尝试折叠 phi 指令
    sysy::Value* foldPhiInst(sysy::PhiInst* inst);

    // 替换指令为常量值
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);

    // 传播常量到指令的操作数
    bool propagateConstants(sysy::Instruction* inst);

public:
    ConstantPropagation() : IRpass::FunctionPass("ConstantPropagation"), currentAlloca(nullptr), block(nullptr) {}

    // 在函数上运行常量传播优化
    bool runOnFunction(sysy::Function* function) override;
};

} // namespace IR
