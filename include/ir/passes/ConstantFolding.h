#pragma once

#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/IRPass.h"
#include "ir/IRPassManager.h"
#include <unordered_map>
#include <vector>
#include <map>
/*
集成常量传播和折叠

新增了 getConstantValue() 方法，统一处理常量值的获取
在一次遍历中同时进行常量传播（store/load）和常量折叠（算术运算）

class IntegratedConstantOptimizer:
    def __init__(self):
        self.const_values = {}  # 变量 -> 常量值的映射
        
    def optimize(self, ir):
        for bb in ir.basic_blocks:
            for inst in bb.instructions:
                self.process_instruction(inst)
    
    def process_instruction(self, inst):
        if inst.opcode == 'ASSIGN':
            # 尝试计算右侧表达式的值
            value = self.evaluate_expression(inst.rhs)
            if value is not None:
                # 常量折叠 + 常量传播一步完成
                self.const_values[inst.lhs] = value
                inst.replace_with_constant(value)
        
        elif inst.opcode in ['ADD', 'SUB', 'MUL', 'DIV']:
            # 尝试折叠二元运算
            left_val = self.get_constant_value(inst.left)
            right_val = self.get_constant_value(inst.right)
            
            if left_val is not None and right_val is not None:
                result = self.compute_operation(inst.opcode, left_val, right_val)
                inst.replace_with_constant(result)
                if inst.dest:
                    self.const_values[inst.dest] = result
    
    def evaluate_expression(self, expr):
        # 递归计算表达式，结合传播和折叠
        if expr.is_constant():
            return expr.value
        elif expr.is_variable():
            return self.const_values.get(expr.name)
        elif expr.is_binary_op():
            left = self.evaluate_expression(expr.left)
            right = self.evaluate_expression(expr.right)
            if left is not None and right is not None:
                return self.compute_operation(expr.op, left, right)
        return None

*/
namespace IRpass {

class ConstantFolding : public FunctionPass {
private:
    // 用于存储已知的常量值（变量/指令 -> 常量）
    std::unordered_map<sysy::Value*, sysy::Value*> constantMap;
    
    // 用于延迟执行的替换操作（指令 -> 常量）
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;
    
    // 判断一个值是否是常量（包括常量值和已知的常量变量）
    bool isConstantValue(sysy::Value* value);
    
    // 获取值对应的常量（如果存在）
    sysy::Value* getConstantValue(sysy::Value* value);
    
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
    ConstantFolding() : FunctionPass("ConstantFolding") {}
    
    // 在函数上运行常量折叠优化
    bool runOnFunction(sysy::Function* function) override;
};

} // namespace IRpass