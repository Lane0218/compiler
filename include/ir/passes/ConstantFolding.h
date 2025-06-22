#pragma once

#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/IRPass.h"
#include "ir/IRPassManager.h"
#include "ir/passes/IRUtils.h"
#include <unordered_map>
#include <vector>
#include <map>
#include <unordered_set>
#include <memory>
/*
集成常量传播和折叠
新增了 getConstantValue() 方法，统一处理常量值的获取
在一次遍历中同时进行常量传播（store/load）和常量折叠（算术运算）
*/
namespace IRpass {

// 前向声明
class SCCPAnalysis;

class ConstantFolding : public FunctionPass {
private:
    // 用于存储已知的常量值（变量/指令 -> 常量）
    std::unordered_map<sysy::Value*, sysy::Value*> constantMap;
    
    // 用于延迟执行的替换操作（指令 -> 常量）
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;
    
    // SCCP 分析器（用于稀疏条件常量传播）
    std::unique_ptr<SCCPAnalysis> sccpAnalysis;
    
    // 判断一个值是否是常量（包括常量值和已知的常量变量）
    bool isConstantValue(sysy::Value* value);
    
    // 获取值对应的常量（如果存在）
    sysy::Value* getConstantValue(sysy::Value* value);

    sysy::Value* InstCombine(sysy::BinaryInst* inst);
    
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
    
    // 处理 store 指令的常量传播
    bool processStore(sysy::StoreInst* store);
    
    // 处理 load 指令的常量传播
    bool processLoad(sysy::LoadInst* load);
    
    // 处理单个指令（集成常量传播和折叠）
    bool processInstruction(sysy::Instruction* inst);
    
    // 替换指令为常量值
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);

public:
    ConstantFolding() : FunctionPass("ConstantFolding"), sccpAnalysis(nullptr) {}
    
    // 在函数上运行常量折叠优化
    bool runOnFunction(sysy::Function* function) override;
    
    // 获取 SCCP 分析结果（用于其他优化）
    const SCCPAnalysis* getSCCPAnalysis() const { return sccpAnalysis.get(); }
};

} // namespace IRpass