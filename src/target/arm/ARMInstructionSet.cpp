#include "target/arm/ARMInstructionSet.h"
#include <algorithm>
#include <iomanip>
#include <sstream>

namespace ARM
{

// 静态成员初始化
std::map<InstructionType, std::string> ARMInstructionSet::instructionNames;
std::map<ConditionCode, std::string>   ARMInstructionSet::conditionNames;
std::map<Register, std::string>        ARMInstructionSet::registerNames;
std::map<ShiftType, std::string>       ARMInstructionSet::shiftTypeNames;

// RegisterOperand实现
std::string RegisterOperand::toString() const
{
    return ARMInstructionSet::getRegisterName(reg);
}

std::unique_ptr<Operand> RegisterOperand::clone() const
{
    return std::make_unique<RegisterOperand>(reg);
}

// ImmediateOperand实现
std::string ImmediateOperand::toString() const
{
    std::stringstream ss;
    ss << "#";
    if (isHex)
    {
        ss << "0x" << std::hex << value;
    }
    else
    {
        ss << std::dec << value;
    }
    return ss.str();
}

std::unique_ptr<Operand> ImmediateOperand::clone() const
{
    return std::make_unique<ImmediateOperand>(value, isHex);
}

// MemoryOperand实现
std::string MemoryOperand::toString() const
{
    std::stringstream ss;
    ss << "[" << ARMInstructionSet::getRegisterName(baseReg);

    if (offset)
    {
        if (preIndex)
        {
            ss << ", " << offset->toString();
        }
        else
        {
            ss << "], " << offset->toString();
        }
    }

    if (preIndex)
    {
        ss << "]";
        if (writeBack)
        {
            ss << "!";
        }
    }

    return ss.str();
}

std::unique_ptr<Operand> MemoryOperand::clone() const
{
    std::unique_ptr<Operand> clonedOffset = nullptr;
    if (offset)
    {
        clonedOffset = offset->clone();
    }
    return std::make_unique<MemoryOperand>(baseReg, std::move(clonedOffset), preIndex, writeBack);
}

// LabelOperand实现
std::string LabelOperand::toString() const
{
    return label;
}

std::unique_ptr<Operand> LabelOperand::clone() const
{
    return std::make_unique<LabelOperand>(label);
}

// RegisterListOperand实现
std::string RegisterListOperand::toString() const
{
    if (registers.empty())
    {
        return "{}";
    }

    std::stringstream ss;
    ss << "{";

    // 对寄存器进行排序以便更好的显示
    std::vector<Register> sortedRegs = registers;
    std::sort(sortedRegs.begin(), sortedRegs.end());

    // 查找连续的寄存器范围
    std::vector<std::pair<Register, Register>> ranges;
    Register                                   start = sortedRegs[0];
    Register                                   end = start;

    for (size_t i = 1; i < sortedRegs.size(); ++i)
    {
        if (static_cast<int>(sortedRegs[i]) == static_cast<int>(end) + 1)
        {
            end = sortedRegs[i];
        }
        else
        {
            ranges.push_back({ start, end });
            start = end = sortedRegs[i];
        }
    }
    ranges.push_back({ start, end });

    // 格式化输出
    for (size_t i = 0; i < ranges.size(); ++i)
    {
        if (i > 0)
            ss << ", ";

        if (ranges[i].first == ranges[i].second)
        {
            ss << ARMInstructionSet::getRegisterName(ranges[i].first);
        }
        else if (static_cast<int>(ranges[i].second) == static_cast<int>(ranges[i].first) + 1)
        {
            ss << ARMInstructionSet::getRegisterName(ranges[i].first) << ", " << ARMInstructionSet::getRegisterName(ranges[i].second);
        }
        else
        {
            ss << ARMInstructionSet::getRegisterName(ranges[i].first) << "-" << ARMInstructionSet::getRegisterName(ranges[i].second);
        }
    }

    ss << "}";
    return ss.str();
}

std::unique_ptr<Operand> RegisterListOperand::clone() const
{
    return std::make_unique<RegisterListOperand>(registers);
}

// ShiftOperand实现
std::string ShiftOperand::toString() const
{
    std::stringstream ss;
    ss << ARMInstructionSet::getRegisterName(reg);
    if (shiftAmount)
    {
        ss << ", " << ARMInstructionSet::getShiftTypeName(shiftType) << " " << shiftAmount->toString();
    }
    return ss.str();
}

std::unique_ptr<Operand> ShiftOperand::clone() const
{
    std::unique_ptr<Operand> clonedAmount = nullptr;
    if (shiftAmount)
    {
        clonedAmount = shiftAmount->clone();
    }
    return std::make_unique<ShiftOperand>(reg, shiftType, std::move(clonedAmount));
}

// Instruction实现
void Instruction::addOperand(std::unique_ptr<Operand> operand)
{
    operands.push_back(std::move(operand));
}

std::string Instruction::toString() const
{
    std::stringstream ss;

    // 指令助记符
    ss << getMnemonic();

    // 条件码（如果不是AL）
    if (condition != ConditionCode::AL)
    {
        ss << getConditionString();
    }

    // 标志位更新（S后缀）
    if (updateFlags
        && (type == InstructionType::ADD || type == InstructionType::SUB || type == InstructionType::AND || type == InstructionType::OR
            || type == InstructionType::XOR || type == InstructionType::MOV))
    {
        ss << "S";
    }

    // 操作数
    if (!operands.empty())
    {
        ss << " ";
        for (size_t i = 0; i < operands.size(); ++i)
        {
            if (i > 0)
                ss << ", ";
            ss << operands[i]->toString();
        }
    }

    // 注释
    if (!comment.empty())
    {
        ss << " ; " << comment;
    }

    return ss.str();
}

std::string Instruction::getMnemonic() const
{
    return ARMInstructionSet::getInstructionName(type);
}

std::string Instruction::getConditionString() const
{
    return ARMInstructionSet::getConditionName(condition);
}

std::unique_ptr<Instruction> Instruction::clone() const
{
    auto cloned = std::make_unique<Instruction>(type, condition);
    cloned->updateFlags = updateFlags;
    cloned->comment = comment;

    for (const auto &operand : operands)
    {
        cloned->addOperand(operand->clone());
    }

    return cloned;
}

// ARMInstructionSet静态方法实现
void ARMInstructionSet::initialize()
{
    // 初始化指令名称映射
    instructionNames = { // 数据处理指令
        { InstructionType::ADD, "add" }, { InstructionType::SUB, "sub" }, { InstructionType::MUL, "mul" }, { InstructionType::DIV, "div" },
        { InstructionType::AND, "and" }, { InstructionType::OR, "orr" }, { InstructionType::XOR, "eor" }, { InstructionType::NOT, "mvn" },
        { InstructionType::MOV, "mov" }, { InstructionType::MVN, "mvn" }, { InstructionType::CMP, "cmp" }, { InstructionType::TST, "tst" },

        // 内存访问指令
        { InstructionType::LDR, "ldr" }, { InstructionType::STR, "str" }, { InstructionType::LDM, "ldm" }, { InstructionType::STM, "stm" },

        // 分支指令
        { InstructionType::B, "b" }, { InstructionType::BL, "bl" }, { InstructionType::BX, "bx" }, { InstructionType::BLX, "blx" },

        // 状态寄存器指令
        { InstructionType::MRS, "mrs" }, { InstructionType::MSR, "msr" },

        // 特殊指令
        { InstructionType::NOP, "nop" }, { InstructionType::SWI, "swi" }, { InstructionType::BKPT, "bkpt" },

        // 浮点指令
        { InstructionType::VADD, "vadd.f32" }, { InstructionType::VSUB, "vsub.f32" }, { InstructionType::VMUL, "vmul.f32" },
        { InstructionType::VDIV, "vdiv.f32" }, { InstructionType::VLDR, "vldr" }, { InstructionType::VSTR, "vstr" }
    };

    // 初始化条件码名称映射
    conditionNames = { { ConditionCode::EQ, "eq" }, { ConditionCode::NE, "ne" }, { ConditionCode::CS, "cs" }, { ConditionCode::CC, "cc" },
        { ConditionCode::MI, "mi" }, { ConditionCode::PL, "pl" }, { ConditionCode::VS, "vs" }, { ConditionCode::VC, "vc" },
        { ConditionCode::HI, "hi" }, { ConditionCode::LS, "ls" }, { ConditionCode::GE, "ge" }, { ConditionCode::LT, "lt" },
        { ConditionCode::GT, "gt" }, { ConditionCode::LE, "le" }, { ConditionCode::AL, "al" }, { ConditionCode::NV, "nv" } };

    // 初始化寄存器名称映射
    registerNames = { { Register::R0, "r0" }, { Register::R1, "r1" }, { Register::R2, "r2" }, { Register::R3, "r3" }, { Register::R4, "r4" },
        { Register::R5, "r5" }, { Register::R6, "r6" }, { Register::R7, "r7" }, { Register::R8, "r8" }, { Register::R9, "r9" },
        { Register::R10, "r10" }, { Register::R11, "r11" }, { Register::R12, "r12" }, { Register::R13, "sp" }, { Register::R14, "lr" },
        { Register::R15, "pc" }, { Register::CPSR, "cpsr" } };

    // 初始化移位类型名称映射
    shiftTypeNames
        = { { ShiftType::LSL, "lsl" }, { ShiftType::LSR, "lsr" }, { ShiftType::ASR, "asr" }, { ShiftType::ROR, "ror" }, { ShiftType::RRX, "rrx" } };
}

std::string ARMInstructionSet::getInstructionName(InstructionType type)
{
    auto it = instructionNames.find(type);
    if (it != instructionNames.end())
    {
        return it->second;
    }
    return "unknown";
}

std::string ARMInstructionSet::getConditionName(ConditionCode cond)
{
    auto it = conditionNames.find(cond);
    if (it != conditionNames.end())
    {
        return it->second;
    }
    return "";
}

std::string ARMInstructionSet::getRegisterName(Register reg)
{
    auto it = registerNames.find(reg);
    if (it != registerNames.end())
    {
        return it->second;
    }
    return "unknown";
}

std::string ARMInstructionSet::getShiftTypeName(ShiftType shift)
{
    auto it = shiftTypeNames.find(shift);
    if (it != shiftTypeNames.end())
    {
        return it->second;
    }
    return "unknown";
}

// 创建数据处理指令
std::unique_ptr<Instruction> ARMInstructionSet::createDataProcessing(
    InstructionType type, Register dst, Register src1, std::unique_ptr<Operand> src2, ConditionCode cond)
{

    auto inst = std::make_unique<Instruction>(type, cond);

    // CMP和TST指令不需要目标寄存器
    if (type != InstructionType::CMP && type != InstructionType::TST)
    {
        inst->addOperand(std::make_unique<RegisterOperand>(dst));
    }

    // MOV和MVN指令只需要一个源操作数
    if (type != InstructionType::MOV && type != InstructionType::MVN)
    {
        inst->addOperand(std::make_unique<RegisterOperand>(src1));
    }

    if (src2)
    {
        inst->addOperand(std::move(src2));
    }

    return inst;
}

// 创建内存访问指令
std::unique_ptr<Instruction> ARMInstructionSet::createMemoryAccess(
    InstructionType type, Register reg, std::unique_ptr<MemoryOperand> mem, ConditionCode cond)
{

    auto inst = std::make_unique<Instruction>(type, cond);
    inst->addOperand(std::make_unique<RegisterOperand>(reg));
    inst->addOperand(std::move(mem));

    return inst;
}

// 创建分支指令
std::unique_ptr<Instruction> ARMInstructionSet::createBranch(InstructionType type, const std::string &label, ConditionCode cond)
{

    auto inst = std::make_unique<Instruction>(type, cond);
    inst->addOperand(std::make_unique<LabelOperand>(label));

    return inst;
}

// 验证指令格式
bool ARMInstructionSet::validateInstruction(const Instruction &inst)
{
    switch (inst.type)
    {
    case InstructionType::ADD:
    case InstructionType::SUB:
    case InstructionType::AND:
    case InstructionType::OR:
    case InstructionType::XOR:
        // 需要3个操作数：dst, src1, src2
        return inst.operands.size() == 3;

    case InstructionType::MOV:
    case InstructionType::MVN:
        // 需要2个操作数：dst, src
        return inst.operands.size() == 2;

    case InstructionType::CMP:
    case InstructionType::TST:
        // 需要2个操作数：src1, src2
        return inst.operands.size() == 2;

    case InstructionType::LDR:
    case InstructionType::STR:
        // 需要2个操作数：reg, memory
        return inst.operands.size() == 2 && inst.operands[1]->type == OperandType::MEMORY;

    case InstructionType::B:
    case InstructionType::BL:
        // 需要1个操作数：label
        return inst.operands.size() == 1 && inst.operands[0]->type == OperandType::LABEL;

    case InstructionType::BX:
    case InstructionType::BLX:
        // 需要1个操作数：register
        return inst.operands.size() == 1 && inst.operands[0]->type == OperandType::REGISTER;

    case InstructionType::NOP:
        // 不需要操作数
        return inst.operands.empty();

    default:
        return false;
    }
}

// 获取指令大小
size_t ARMInstructionSet::getInstructionSize(const Instruction &inst)
{
    // ARM指令通常是4字节（32位）
    // Thumb指令是2字节（16位）
    // 这里假设都是ARM模式
    return 4;
}

} // namespace ARM
