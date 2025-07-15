/**
 * @file ARMInstruction.h
 * @brief ARM指令和操作数表示
 * 
 * 本文件定义了ARM指令和操作数的表示，包括ARMInstruction和ARMOperand类。
 * ARMInstruction表示一条完整的ARM汇编指令，包括操作码和操作数列表。
 * ARMOperand表示指令中的一个操作数，可以是寄存器、立即数、内存地址、标签等。
 * 
 * 这些类支持从MIR中间表示到ARM具体指令的映射，并提供了字符串化功能，用于代码生成。
 */

#ifndef ARM_INSTRUCTION_H
#define ARM_INSTRUCTION_H

#include "MIR.h"
#include "ARMInstructionSet.h"
#include "ARM.h"
#include <string>
#include <vector>
#include <memory>
#include <map>
#include <cassert> // Added for assert

namespace Target {
namespace ARM {
class ARMFunction;
class ARMModule;
}
}

namespace Target {
namespace ARM {

// 前向声明
class ARMBasicBlock;

// 使用ARM命名空间中的类型
using ARMInstrType = ::ARM::Opcode;
using ARMCondition = ::ARM::ConditionCode;

/**
 * @brief ARM指令操作数类型
 */
enum class ARMOperandType {
    REGISTER,       // 寄存器操作数
    IMMEDIATE,      // 立即数操作数
    MEMORY,         // 内存操作数
    LABEL,          // 标签操作数
    CONDITION,      // 条件码操作数
    SHIFT,          // 移位操作数
    NONE            // 无操作数
};

/**
 * @brief ARM指令操作数类
 */
class ARMOperand {
public:
    // 构造函数
    ARMOperand() : type(ARMOperandType::NONE), value(0), offset(0), shift(0), shiftType(0), isSP(false),ifAlloca(false),ifSpill(false){}
    
    // 创建寄存器操作数
    static ARMOperand createRegister(int regNum, bool isStackPointer = false) {
        ARMOperand op;
        op.type = ARMOperandType::REGISTER;
        op.value = regNum;
        op.isSP = isStackPointer;
        if(regNum==32)
        {
            op.value=31;
            op.isSP=true;
        }
        return op;
    }
    
    // 创建sp寄存器操作数（栈指针）
    static ARMOperand createStackPointer() {
        return createRegister(31, true); // 31号寄存器，标记为sp
    }
    
    // 创建xzr寄存器操作数（零寄存器）
    static ARMOperand createZeroRegister() {
        return createRegister(31, false); // 31号寄存器，标记为xzr
    }
    
    // 创建立即数操作数
    static ARMOperand createImmediate(int64_t imm) {
        ARMOperand op;
        op.type = ARMOperandType::IMMEDIATE;
        op.value = imm;
        return op;
    }
    
    // 创建内存操作数 [base, offset]
    static ARMOperand createMemory(int baseReg, int offset = 0,int isSpill=0) {
        ARMOperand op;
        op.type = ARMOperandType::MEMORY;
        op.value = baseReg;
        if(baseReg==31)
            op.isSP=true;
        op.offset = offset;
        op.ifSpill = isSpill;
        return op;
    }
    
    // 创建标签操作数
    static ARMOperand createLabel(ARMBasicBlock* block) {
        ARMOperand op;
        op.type = ARMOperandType::LABEL;
        if (block) {
            op.label = ".L" + std::to_string(reinterpret_cast<uintptr_t>(block));
        } else {
            op.label = ".Ltmp";
        }
        return op;
    }
    
    // 创建标签操作数（从字符串创建）
    static ARMOperand createLabel(const std::string& labelName) {
        ARMOperand op;
        op.type = ARMOperandType::LABEL;
        op.label = labelName;
        return op;
    }
    
    // 创建符号操作数（用于全局变量）
    static ARMOperand createSymbol(const std::string& symbolName) {
        ARMOperand op;
        op.type = ARMOperandType::LABEL; // 复用标签类型
        op.label = symbolName;
        return op;
    }
    
    // 获取符号名称
    const std::string& getSymbolName() const {
        assert(type == ARMOperandType::LABEL);
        return label;
    }
    
    // 判断是否为全局符号（非标签）
    bool isGlobalSymbol() const {
        return type == ARMOperandType::LABEL && 
               !label.empty() && 
               label[0] != '.' && 
               label.find("_") != 0; // 排除内部标签
    }
    
    // 判断是否为lo12偏移符号
    bool isLo12Symbol() const {
        return type == ARMOperandType::LABEL && 
               label.find(":lo12:") == 0;
    }
    
    // 创建带移位的寄存器操作数
    static ARMOperand createShiftedRegister(int regNum, int shiftAmount, int shiftType) {
        ARMOperand op;
        op.type = ARMOperandType::REGISTER;
        op.value = regNum;
        op.shift = shiftAmount;
        op.shiftType = shiftType;
        return op;
    }
    
    // 创建条件码操作数
    static ARMOperand createCondition(ARMCondition cond) {
        ARMOperand op;
        op.type = ARMOperandType::CONDITION;
        op.value = static_cast<int>(cond);
        return op;
    }
    
    // 获取操作数类型
    ARMOperandType getType() const { return type; }
    
    // 获取操作数值
    int64_t getValue() const { return value; }
    
    // 获取偏移量
    int getOffset() const { return offset; }
    
    // 获取标签名
    const std::string& getLabel() const { return label; }
    
    // 获取移位量
    int getShift() const { return shift; }
    
    // 获取移位类型
    int getShiftType() const { return shiftType; }
    
    // 判断是否为栈指针寄存器
    bool isStackPointer() const { return isSP; }
    
    // 判断是否为寄存器操作数
    bool isRegister() const { return type == ARMOperandType::REGISTER; }
    
    // 判断是否为立即数操作数
    bool isImmediate() const { return type == ARMOperandType::IMMEDIATE; }
    
    // 判断是否为内存操作数
    bool isMemory() const { return type == ARMOperandType::MEMORY; }
    
    // 判断是否为标签操作数
    bool isLabel() const { return type == ARMOperandType::LABEL; }
    
    // 判断是否为条件码操作数
    bool isCondition() const { return type == ARMOperandType::CONDITION; }
    
    // 判断寄存器是否为虚拟寄存器（编号大于100的寄存器）
    bool isVirtualRegister() const { return isRegister() && value >= 100; }

    bool isAlloca() const { return ifAlloca; }

    void setAlloca(bool alloca) { ifAlloca=alloca; }

    bool isSpill() const { return ifSpill; }

    void setSpill(bool spill) { ifSpill=spill; }
    
    // 获取操作数的字符串表示
    std::string toString() const {
        switch (type) {
            case ARMOperandType::REGISTER:
                if (isVirtualRegister()) {
                    return "v" + std::to_string(value - 100);
                } else if (isSP) {
                    return "sp";
                } else if (value == 31) {
                    return "xzr";
                } else {
                    return "x" + std::to_string(value);
                }
            case ARMOperandType::IMMEDIATE:
                return "#" + std::to_string(value);
            case ARMOperandType::MEMORY: {
                std::string base;
                if (value == -1) {
                    base = "sp";
                } else if (isVirtualRegister()) {
                    base = "v" + std::to_string(value - 100);
                } else {
                    base = "x" + std::to_string(value);
                }
                return "[" + base + (offset != 0 ? ", #" + std::to_string(offset) : "") + "]";
            }
            case ARMOperandType::LABEL:
                // 处理特殊的:lo12:偏移表示
                if (isLo12Symbol()) {
                    return label;
                } else if (isGlobalSymbol()) {
                    // 全局符号
                    return label;
                } else {
                    // 普通标签
                    return label;
                }
            case ARMOperandType::CONDITION:
                switch (static_cast<ARMCondition>(value)) {
                    case ARMCondition::EQ: return "eq";
                    case ARMCondition::NE: return "ne";
                    case ARMCondition::GT: return "gt";
                    case ARMCondition::GE: return "ge";
                    case ARMCondition::LT: return "lt";
                    case ARMCondition::LE: return "le";
                    default: return "al";
                }
            default:
                return "<unknown>";
        }
    }
    std::string toStringR(ARMModule* module,ARMFunction* funct) const;
    
private:
    ARMOperandType type;    // 操作数类型
    int64_t value;          // 操作数值（寄存器编号、立即数值、条件码）
    int offset;             // 内存操作数的偏移量
    std::string label;      // 标签名
    int shift;              // 移位量
    int shiftType;          // 移位类型
    bool isSP;              // 是否为栈指针寄存器（sp vs xzr）
    bool ifAlloca;
    bool ifSpill;
};

/**
 * @brief ARM指令类
 * 
 * 表示一条完整的ARM指令，包括操作码和操作数
 */
class ARMInstruction {
public:
    /**
     * @brief 构造函数
     * 
     * @param type 指令类型
     */
    ARMInstruction(ARMInstrType type);
    
    /**
     * @brief 获取指令类型
     */
    ARMInstrType getType() const { return type; }
    
    /**
     * @brief 获取指令条件码
     */
    ARMCondition getCondition() const { return condition; }
    
    /**
     * @brief 设置指令条件码
     * 
     * @param cond 条件码
     */
    void setCondition(ARMCondition cond) { condition = cond; }
    
    /**
     * @brief 添加操作数
     * 
     * @param op 操作数
     */
    void addOperand(const ARMOperand& op) { operands.push_back(op); }
    
    /**
     * @brief 获取操作数数量
     */
    size_t getNumOperands() const { return operands.size(); }
    
    /**
     * @brief 获取指定索引的操作数
     * 
     * @param index 操作数索引
     */
    const ARMOperand& getOperand(size_t index) const { return operands[index]; }
    
    /**
     * @brief 设置指定索引的操作数
     * 
     * @param index 操作数索引
     * @param op 新的操作数
     */
    void setOperand(size_t index, const ARMOperand& op) { operands[index] = op; }
    
    /**
     * @brief 替换指令中的虚拟寄存器
     * 
     * 根据提供的映射表，将指令中的虚拟寄存器替换为物理寄存器
     * 
     * @param regMapping 虚拟寄存器到物理寄存器的映射
     */
    virtual void replaceVirtualRegisters(const std::map<int, ::ARM::Register>& regMapping);
    
    /**
     * @brief 获取指令的字符串表示
     */
    std::string toString() const;
    std::string toStringR(ARMModule* module,ARMFunction* funct) const;
    
    /**
     * @brief 设置指令的移位值（用于MOVZ/MOVK等指令）
     * 
     * @param shiftValue 移位值
     */
    void setShift(int shiftValue) {
        // 添加移位值作为额外操作数
        operands.push_back(ARMOperand::createImmediate(shiftValue));
    }
    
private:
    ARMInstrType type;                  // 指令类型
    ARMCondition condition;             // 条件码
    std::vector<ARMOperand> operands;   // 操作数列表
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTRUCTION_H 