#ifndef IR_PASSES_CONSTANT_PROPAGATION_H
#define IR_PASSES_CONSTANT_PROPAGATION_H

#include "IR.h"
#include "Debug.h"
#include "IRBuilder.h"
#include "IRPassManager.h"
#include <cmath>
#include <map>
#include <vector>
#include <memory>
#include <unordered_map>
#include <unordered_set>
#include <queue>
#include <sstream>
#include <iostream>
#include <cassert>

namespace sysy {
    class Function;
    class Instruction;
    class BinaryInst;
    class UnaryInst;
    class PhiInst;
    class StoreInst;
    class LoadInst;
    class Value;
    class BasicBlock;
    class GlobalValue;
    class ConstantValue;
    class UncondBrInst;
    class CondBrInst;
}

namespace IRpass {

// 常量传播中的值状态
enum class ConstantPropagationValueState {
    TOP,        // 未初始化/未知
    CONSTANT,   // 常量值
    BOTTOM      // 不确定/多个可能值
};

// 常量传播中的值信息
struct ConstantPropagationValueInfo {
    ConstantPropagationValueState state;
    sysy::Value* constantValue;
    
    ConstantPropagationValueInfo() : state(ConstantPropagationValueState::TOP), constantValue(nullptr) {}
    ConstantPropagationValueInfo(sysy::Value* value) : state(ConstantPropagationValueState::CONSTANT), constantValue(value) {}
    
    bool isTop() const { return state == ConstantPropagationValueState::TOP; }
    bool isConstant() const { return state == ConstantPropagationValueState::CONSTANT; }
    bool isBottom() const { return state == ConstantPropagationValueState::BOTTOM; }
    
    void markBottom() { state = ConstantPropagationValueState::BOTTOM; constantValue = nullptr; }
    void setConstant(sysy::Value* value) { state = ConstantPropagationValueState::CONSTANT; constantValue = value; }
};

// 常量传播分析类
class ConstantPropagationAnalysis {
private:
    sysy::Function* function;
    
    // 数据流分析状态
    std::unordered_map<sysy::Value*, ConstantPropagationValueInfo> valueState;
    
public:
    ConstantPropagationAnalysis(sysy::Function* func) : function(func) {}
    
    // 核心分析方法
    ConstantPropagationValueInfo getValueInfo(sysy::Value* value);
    ConstantPropagationValueInfo meetValues(const ConstantPropagationValueInfo& a, const ConstantPropagationValueInfo& b);
    
    // 常量折叠方法
    ConstantPropagationValueInfo foldBinaryInst(sysy::BinaryInst* inst);
    ConstantPropagationValueInfo foldUnaryInst(sysy::UnaryInst* inst);
    ConstantPropagationValueInfo foldCmpInst(sysy::Instruction* inst);
    ConstantPropagationValueInfo foldCastInst(sysy::Instruction* inst);
    ConstantPropagationValueInfo foldLoadInst(sysy::LoadInst* inst);

    // 算术表达式简化方法
    sysy::Value* simplifyArithmeticExpression(sysy::BinaryInst* inst);
    
    // 查询方法
    bool isConstant(sysy::Value* value) const;
    sysy::Value* getConstantValue(sysy::Value* value) const;
    
    // 状态管理
    void setValueState(sysy::Value* value, const ConstantPropagationValueInfo& info);
    void clearState();
    void cleanupDeletedInstructions(const std::vector<sysy::Instruction*>& deletedInstructions);

    // 获取状态映射（用于调试）
    const std::unordered_map<sysy::Value*, ConstantPropagationValueInfo>& getValueState() const { return valueState; }
};

// 常量传播Pass类
class ConstantPropagation : public FunctionPass {
private:
    std::unique_ptr<ConstantPropagationAnalysis> analysis;
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;
    
public:
    ConstantPropagation() : FunctionPass("ConstantPropagation") {}
    
    bool runOnTarget(sysy::Function* function) override;
    
private:
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);
    std::string getNameOrPtr(sysy::Value* v);
};

} // namespace IRpass

#endif // IR_PASSES_CONSTANT_PROPAGATION_H
