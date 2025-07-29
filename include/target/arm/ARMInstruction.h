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
 * @brief ARM寄存器类型
 */
enum class ARMRegType {
    INT,   // 32位整数寄存器 (w0-w30)
    FLOAT, // 32位浮点寄存器 (s0-s31)
    ADDR   // 64位地址寄存器 (x0-x30)
};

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
    LARGEIMM,       // 大立即数
    NONE            // 无操作数
};

/**
 * @brief ARM指令操作数类
 */
class ARMOperand {
public:
    // 构造函数
    ARMOperand() : type(ARMOperandType::NONE), value(0), offset(0), shift(0), shiftType(0), 
                  isSP(false), ifAlloca(false), ifSpill(false), regType(ARMRegType::ADDR) {}
    
    // 创建寄存器操作数
    static ARMOperand createRegister(int regNum, bool isStackPointer = false, ARMRegType type = ARMRegType::ADDR) {
        ARMOperand op;
        op.type = ARMOperandType::REGISTER;
        op.value = regNum;
        op.isSP = isStackPointer;
        op.regType = type;
        if(regNum==32)
        {
            op.value=31;
            op.isSP=true;
        }
        return op;
    }
    
    // 获取寄存器类型的字符串表示，用于日志和调试
    std::string getRegTypeName() const {
        switch (regType) {
            case ARMRegType::INT:
                return "INT(w)";
            case ARMRegType::FLOAT:
                return "FLOAT(s)";
            case ARMRegType::ADDR:
                return "ADDR(x)";
            default:
                return "UNKNOWN";
        }
    }
    
    // 创建sp寄存器操作数（栈指针）
    static ARMOperand createStackPointer() {
        return createRegister(31, true, ARMRegType::ADDR); // 31号寄存器，标记为sp，地址类型
    }
    
    // 创建xzr寄存器操作数（零寄存器）
    static ARMOperand createZeroRegister() {
        return createRegister(31, false, ARMRegType::ADDR); // 31号寄存器，标记为xzr，地址类型
    }
    
    // 创建立即数操作数
    static ARMOperand createImmediate(int64_t imm) {
        ARMOperand op;
        op.type = ARMOperandType::IMMEDIATE;
        op.value = imm;
        return op;
    }

    static ARMOperand createLargeImmediate(int64_t imm) {
        ARMOperand op;
        op.type = ARMOperandType::LARGEIMM;
        op.label="="+std::to_string(imm);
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
    
    /**
     * @brief 创建一个符号操作数（全局变量或函数名）
     * 
     * @param symbolName 符号名
     * @param type 寄存器类型（用于确定加载全局变量时使用的寄存器类型）
     * @return 符号操作数
     */
    static ARMOperand createSymbol(const std::string& symbolName, ARMRegType type = ARMRegType::ADDR) {
        ARMOperand op;
        op.type = ARMOperandType::LABEL;
        op.label = symbolName;
        op.regType = type; // 存储寄存器类型信息
        return op;
    }
    
    /**
     * @brief 创建一个带有:lo12:修饰符的符号操作数（用于页内偏移）
     * 
     * @param symbolName 符号名
     * @param type 寄存器类型
     * @return 带有:lo12:修饰符的符号操作数
     */
    static ARMOperand createLo12Symbol(const std::string& symbolName, ARMRegType type = ARMRegType::ADDR) {
        ARMOperand op;
        op.type = ARMOperandType::LABEL;
        op.label = ":lo12:" + symbolName;
        op.regType = type;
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
    
    /**
     * @brief 判断是否为带有:lo12:修饰符的符号
     * 
     * @return 如果是带有:lo12:修饰符的符号则返回true
     */
    bool isLo12Symbol() const {
        return isLabel() && label.find(":lo12:") == 0;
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

    bool isLargeImmediate() const { return type == ARMOperandType::LARGEIMM; }
    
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
    
    // 获取/设置寄存器类型
    ARMRegType getRegType() const { return regType; }
    void setRegType(ARMRegType type) { regType = type; }
    
    // 判断寄存器是否为物理寄存器
    bool isPhysicalRegister() const { return isRegister() && value < 100; }
    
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
                    // 根据寄存器类型使用不同前缀
                    switch (regType) {
                        case ARMRegType::INT:
                            return "w" + std::to_string(value);
                        case ARMRegType::FLOAT:
                            return "s" + std::to_string(value);
                        case ARMRegType::ADDR:
                        default:
                            return "x" + std::to_string(value);
                    }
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
                    return label; // 直接返回:lo12:标签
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
    ARMRegType regType;     // 寄存器类型（整数/浮点/地址）
};

/**
 * @brief ARM指令类
 * 
 * 表示一条完整的ARM指令，包括操作码和操作数
 */
class ARMInstruction {
private:
    ARMInstrType type;            // 指令类型
    std::vector<ARMOperand> operands;  // 操作数列表
    ARMCondition condition;       // 条件码
    int shift;                    // 移位值（用于MOVK等指令）
    ARMBasicBlock* parent;        // 父基本块

public:
    ARMInstruction(ARMInstrType type);
    
    // Getters and setters
    ARMInstrType getType() const { return type; }
    const std::vector<ARMOperand>& getOperands() const { return operands; }
    std::vector<ARMOperand>& getOperands() { return operands; }
    const ARMOperand& getOperand(size_t index) const { return operands.at(index); }
    ARMOperand& getOperand(size_t index) { return operands.at(index); }
    size_t getNumOperands() const { return operands.size(); }
    
    // 添加操作数
    void addOperand(const ARMOperand& operand) { operands.push_back(operand); }
    
    // 设置条件码
    void setCondition(ARMCondition cond) { condition = cond; }
    ARMCondition getCondition() const { return condition; }
    
    // 设置移位值
    void setShift(int shiftValue) { shift = shiftValue; }
    int getShift() const { return shift; }
    
    /**
     * @brief 获取父基本块
     */
    ARMBasicBlock* getParent() const { return parent; }
    
    /**
     * @brief 获取父函数
     * @return 包含此指令的函数指针，如果未找到则返回nullptr
     */
    ARMFunction* getParentFunction() const;
    
    /**
     * @brief 设置指令的父基本块
     */
    void setParent(ARMBasicBlock* bb) { parent = bb; }
    
    /**
     * @brief 检查指令是否修改指定寄存器
     * 
     * @param regNum 要检查的寄存器编号
     * @return true 如果指令修改了该寄存器，否则为false
     */
    bool modifiesRegister(int regNum) const;
    
    // 替换虚拟寄存器为物理寄存器
    void replaceVirtualRegisters(const std::map<int, ::ARM::Register>& regMapping);

    /**
     * @brief 根据指令类型确定寄存器使用情况
     * 
     * 判断指定操作数是否应使用特定寄存器类型
     * 
     * @param opIndex 操作数索引
     * @return 适合该操作数的寄存器类型
     */
    ARMRegType determineRegisterType(size_t opIndex) const;
    
    /**
     * @brief 获取指令的字符串表示
     */
    std::string toString() const;
    std::string toStringR(ARMModule* module,ARMFunction* funct) const;

    /**
     * @brief 判断指令是否支持扩展操作符(UXTW/SXTW等)
     *
     * 基于ARM64官方文档，不同指令对扩展操作符的支持不同。
     * 例如：ADD/CMP支持扩展操作符，但SUB/MUL等不支持。
     */
    static bool supportsExtension(ARMInstrType instrType);
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTRUCTION_H 