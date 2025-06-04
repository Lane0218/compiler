//  ARM指令集定义
#ifndef ARM_INSTRUCTION_SET_H
#define ARM_INSTRUCTION_SET_H

#include <map>
#include <memory>
#include <string>
#include <vector>

namespace ARM
{

// ARM寄存器枚举
enum class Register
{
    R0 = 0,
    R1,
    R2,
    R3,
    R4,
    R5,
    R6,
    R7,
    R8,
    R9,
    R10,
    R11,
    R12,
    R13,
    R14,
    R15,
    // 别名寄存器
    SP = R13, // Stack Pointer
    LR = R14, // Link Register
    PC = R15, // Program Counter
    // CPSR寄存器
    CPSR,
    // 无效寄存器
    INVALID_REG
};

// ARM条件码枚举
enum class ConditionCode
{
    EQ = 0, // Equal
    NE, // Not Equal
    CS, // Carry Set
    CC, // Carry Clear
    MI, // Minus
    PL, // Plus
    VS, // Overflow Set
    VC, // Overflow Clear
    HI, // Higher
    LS, // Lower or Same
    GE, // Greater or Equal
    LT, // Less Than
    GT, // Greater Than
    LE, // Less or Equal
    AL, // Always
    NV // Never
};

// ARM指令类型枚举
enum class InstructionType
{
    // 数据处理指令
    ADD,
    SUB,
    MUL,
    DIV,
    AND,
    OR,
    XOR,
    NOT,
    MOV,
    MVN,
    CMP,
    TST,

    // 内存访问指令
    LDR,
    STR,
    LDM,
    STM,

    // 分支指令
    B,
    BL,
    BX,
    BLX,

    // 状态寄存器指令
    MRS,
    MSR,

    // 特殊指令
    NOP,
    SWI,
    BKPT,

    // 浮点指令
    VADD,
    VSUB,
    VMUL,
    VDIV,
    VLDR,
    VSTR,

    // 无效指令
    INVALID_INST
};

// 操作数类型枚举
enum class OperandType
{
    REGISTER, // 寄存器操作数
    IMMEDIATE, // 立即数操作数
    MEMORY, // 内存操作数
    LABEL, // 标签操作数
    REGISTER_LIST, // 寄存器列表
    SHIFT // 移位操作数
};

// 移位类型枚举
enum class ShiftType
{
    LSL, // Logical Shift Left
    LSR, // Logical Shift Right
    ASR, // Arithmetic Shift Right
    ROR, // Rotate Right
    RRX // Rotate Right with Extend
};

// 前向声明
class Operand;
class Instruction;

// 操作数基类
class Operand
{
public:
    OperandType type;

    explicit Operand(OperandType t)
        : type(t)
    {
    }
    virtual ~Operand() = default;
    virtual std::string              toString() const = 0;
    virtual std::unique_ptr<Operand> clone() const = 0;
};

// 寄存器操作数
class RegisterOperand : public Operand
{
public:
    Register reg;

    explicit RegisterOperand(Register r)
        : Operand(OperandType::REGISTER)
        , reg(r)
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// 立即数操作数
class ImmediateOperand : public Operand
{
public:
    int32_t value;
    bool    isHex; // 是否以十六进制显示

    explicit ImmediateOperand(int32_t val, bool hex = false)
        : Operand(OperandType::IMMEDIATE)
        , value(val)
        , isHex(hex)
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// 内存操作数
class MemoryOperand : public Operand
{
public:
    Register                 baseReg;
    std::unique_ptr<Operand> offset; // 可以是寄存器或立即数
    bool                     preIndex; // 前索引还是后索引
    bool                     writeBack; // 是否写回

    MemoryOperand(Register base, std::unique_ptr<Operand> off = nullptr, bool pre = true, bool wb = false)
        : Operand(OperandType::MEMORY)
        , baseReg(base)
        , offset(std::move(off))
        , preIndex(pre)
        , writeBack(wb)
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// 标签操作数
class LabelOperand : public Operand
{
public:
    std::string label;

    explicit LabelOperand(const std::string &lbl)
        : Operand(OperandType::LABEL)
        , label(lbl)
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// 寄存器列表操作数
class RegisterListOperand : public Operand
{
public:
    std::vector<Register> registers;

    explicit RegisterListOperand(const std::vector<Register> &regs)
        : Operand(OperandType::REGISTER_LIST)
        , registers(regs)
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// 移位操作数
class ShiftOperand : public Operand
{
public:
    Register                 reg;
    ShiftType                shiftType;
    std::unique_ptr<Operand> shiftAmount; // 立即数或寄存器

    ShiftOperand(Register r, ShiftType st, std::unique_ptr<Operand> amount)
        : Operand(OperandType::SHIFT)
        , reg(r)
        , shiftType(st)
        , shiftAmount(std::move(amount))
    {
    }

    std::string              toString() const override;
    std::unique_ptr<Operand> clone() const override;
};

// ARM指令类
class Instruction
{
public:
    InstructionType                       type;
    ConditionCode                         condition;
    std::vector<std::unique_ptr<Operand>> operands;
    bool                                  updateFlags; // 是否更新标志位
    std::string                           comment; // 注释

    Instruction(InstructionType t, ConditionCode cond = ConditionCode::AL)
        : type(t)
        , condition(cond)
        , updateFlags(false)
    {
    }

    // 添加操作数
    void addOperand(std::unique_ptr<Operand> operand);

    // 设置标志位更新
    void setUpdateFlags(bool update)
    {
        updateFlags = update;
    }

    // 设置注释
    void setComment(const std::string &comm)
    {
        comment = comm;
    }

    // 转换为字符串
    std::string toString() const;

    // 获取指令助记符
    std::string getMnemonic() const;

    // 获取条件码字符串
    std::string getConditionString() const;

    // 克隆指令
    std::unique_ptr<Instruction> clone() const;
};

// ARM指令集管理类
class ARMInstructionSet
{
private:
    static std::map<InstructionType, std::string> instructionNames;
    static std::map<ConditionCode, std::string>   conditionNames;
    static std::map<Register, std::string>        registerNames;
    static std::map<ShiftType, std::string>       shiftTypeNames;

public:
    // 初始化指令集
    static void initialize();

    // 获取指令名称
    static std::string getInstructionName(InstructionType type);

    // 获取条件码名称
    static std::string getConditionName(ConditionCode cond);

    // 获取寄存器名称
    static std::string getRegisterName(Register reg);

    // 获取移位类型名称
    static std::string getShiftTypeName(ShiftType shift);

    // 创建指令的便利方法
    static std::unique_ptr<Instruction> createDataProcessing(
        InstructionType type, Register dst, Register src1, std::unique_ptr<Operand> src2, ConditionCode cond = ConditionCode::AL);

    static std::unique_ptr<Instruction> createMemoryAccess(
        InstructionType type, Register reg, std::unique_ptr<MemoryOperand> mem, ConditionCode cond = ConditionCode::AL);

    static std::unique_ptr<Instruction> createBranch(InstructionType type, const std::string &label, ConditionCode cond = ConditionCode::AL);

    // 验证指令格式
    static bool validateInstruction(const Instruction &inst);

    // 获取指令大小（字节）
    static size_t getInstructionSize(const Instruction &inst);
};

} // namespace ARM

#endif // ARM_INSTRUCTION_SET_H
