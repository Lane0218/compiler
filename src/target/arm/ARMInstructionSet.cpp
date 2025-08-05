/**
 * @file ARMInstructionSet.cpp
 * @brief ARM指令集定义的实现
 * 
 * 本文件实现了ARMInstructionSet.h中定义的ARM指令集相关功能。
 * 它提供了ARM指令属性、操作码名称和条件码名称等信息的实现，
 * 为指令选择和代码生成提供必要的ARM架构知识。
 * 
 * 主要实现包括：
 * - 指令名称与操作码的映射表
 * - 条件码字符串表示
 * - 指令属性查询方法（如浮点/向量指令判定）
 * - 指令支持的寻址模式
 * - 条件分支处理逻辑
 * 
 * 该文件的实现确保生成的代码符合ARM指令集规范。
 */

#include "ARMInstructionSet.h"
#include "Debug.h"
#include <cassert>

namespace ARM
{

// 操作码名称映射
const std::unordered_map<Opcode, std::string> InstructionSet::opcodeNames = {
    // 1. 核心整数指令
    { Opcode::ADD, "ADD" }, { Opcode::SUB, "SUB" }, { Opcode::MUL, "MUL" }, { Opcode::SDIV, "SDIV" },
    { Opcode::MOV, "MOV" }, {Opcode::NEG, "NEG" },
    { Opcode::LSL, "LSL" }, { Opcode::LSR, "LSR" }, { Opcode::ASR, "ASR" },
    { Opcode::MOVZ, "MOVZ" }, { Opcode::MOVK, "MOVK" }, { Opcode::MOVN, "MOVN" },
    { Opcode::LDR, "LDR" },
    { Opcode::STR, "STR" }, { Opcode::CMP, "CMP" }, { Opcode::CSET, "CSET" }, { Opcode::CBNZ, "CBNZ" },

    // 2. 控制流指令
    { Opcode::B, "B" }, { Opcode::BCOND, "B.cond" }, // 占位符，实际使用时会被替换
    { Opcode::CBZ, "CBZ" }, { Opcode::CBNZ, "CBNZ" }, { Opcode::BL, "BL" }, { Opcode::RET, "RET" },

    // 3. 单精度浮点指令
    { Opcode::FADD, "FADD" }, { Opcode::FSUB, "FSUB" }, { Opcode::FMUL, "FMUL" }, { Opcode::FDIV, "FDIV" }, { Opcode::FABS, "FABS" },
    { Opcode::FNEG, "FNEG" }, { Opcode::FMOV, "FMOV" }, { Opcode::FCMP, "FCMP" }, { Opcode::FCVT, "FCVT" }, { Opcode::SCVTF, "SCVTF" }, { Opcode::FCVTZS, "FCVTZS" },

    // 4. 内存与栈操作
    { Opcode::LDP, "LDP" }, { Opcode::STP, "STP" }, { Opcode::ADRP, "ADRP" },

    // 5. NEON向量指令
    { Opcode::LD1, "LD1" }, { Opcode::ST1, "ST1" }, { Opcode::VFADD, "FADD" }, // 向量版本
    { Opcode::VFSUB, "FSUB" }, // 向量版本
    { Opcode::VFMUL, "FMUL" }, // 向量版本
    { Opcode::VFDIV, "FDIV" } // 向量版本
};

// 条件码名称映射
const std::unordered_map<ConditionCode, std::string> InstructionSet::conditionCodeNames = {
    { ConditionCode::EQ, "eq" }, // 等于
    { ConditionCode::NE, "ne" }, // 不等于
    { ConditionCode::GT, "gt" }, // 大于
    { ConditionCode::GE, "ge" }, // 大于等于
    { ConditionCode::LT, "lt" }, // 小于
    { ConditionCode::LE, "le" }, // 小于等于
    { ConditionCode::VS, "vs" }, // 溢出
    { ConditionCode::VC, "vc" }, // 未溢出
    { ConditionCode::HI, "hi" }, // 无符号大于
    { ConditionCode::LS, "ls" }, // 无符号小于等于
    { ConditionCode::AL, "al" } // 总是执行
};

std::string InstructionSet::getOpcodeName(Opcode op)
{
    auto it = opcodeNames.find(op);
    assert(it != opcodeNames.end() && "Unknown opcode");
    return it->second;
}

std::string InstructionSet::getConditionCodeName(ConditionCode cond)
{
    auto it = conditionCodeNames.find(cond);
    assert(it != conditionCodeNames.end() && "Unknown condition code");
    return it->second;
}

bool InstructionSet::isFloatingPoint(Opcode op)
{
    switch (op)
    {
    case Opcode::FADD:
    case Opcode::FSUB:
    case Opcode::FMUL:
    case Opcode::FDIV:
    case Opcode::FABS:
    case Opcode::FNEG:
    case Opcode::FMOV:
    case Opcode::FCMP:
    case Opcode::FCVT:
    case Opcode::FCVTZS:
        return true;
    default:
        Utils::Debug::verbose("InstructionSet::isFloatingPoint中未分类的指令: " +
                             std::to_string(static_cast<int>(op)));
        return false;
    }
}

bool InstructionSet::isVector(Opcode op)
{
    switch (op)
    {
    case Opcode::LD1:
    case Opcode::ST1:
    case Opcode::VFADD:
    case Opcode::VFSUB:
    case Opcode::VFMUL:
    case Opcode::VFDIV:
        return true;
    default:
        Utils::Debug::verbose("InstructionSet::isVector中未分类的指令: " +
                             std::to_string(static_cast<int>(op)));
        return false;
    }
}

bool InstructionSet::isControlFlow(Opcode op)
{
    switch (op)
    {
    case Opcode::B:
    case Opcode::BCOND:
    case Opcode::CBZ:
    case Opcode::CBNZ:
    case Opcode::BL:
    case Opcode::RET:
        return true;
    default:
        Utils::Debug::verbose("InstructionSet::isControlFlow中未分类的指令: " +
                             std::to_string(static_cast<int>(op)));
        return false;
    }
}

bool InstructionSet::isMemoryOperation(Opcode op)
{
    switch (op)
    {
    case Opcode::LDR:
    case Opcode::STR:
    case Opcode::LDP:
    case Opcode::STP:
    case Opcode::LD1:
    case Opcode::ST1:
    case Opcode::ADRP:
        return true;
    default:
        Utils::Debug::verbose("InstructionSet::isMemoryOperation中未分类的指令: " +
                             std::to_string(static_cast<int>(op)));
        return false;
    }
}
bool InstructionSet::isArithmetic(Opcode op)
{
    switch (op)
    {
    case Opcode::ADD:
    case Opcode::SUB:
    case Opcode::MUL:
    case Opcode::SDIV:
    case Opcode::NEG:
    case Opcode::LSL:
    case Opcode::LSR:
    case Opcode::ASR:
    case Opcode::MOV:
    case Opcode::MOVZ:
    case Opcode::MOVK:
    case Opcode::MOVN:
    case Opcode::CMP:
    case Opcode::FADD:
    case Opcode::FSUB:
    case Opcode::FMUL:
    case Opcode::FDIV:
    case Opcode::FABS:
    case Opcode::FNEG:
    case Opcode::FMOV:
    case Opcode::FCMP:
    case Opcode::FCVT:
    case Opcode::FCVTZS:
    case Opcode::VFADD:
    case Opcode::VFSUB:
    case Opcode::VFMUL:
    case Opcode::VFDIV:
        return true;
    default:
        Utils::Debug::verbose("InstructionSet::isArithmetic中未分类的指令: " +
                             std::to_string(static_cast<int>(op)));
        return false;
    }
}

bool InstructionSet::isConditionalBranch(Opcode op)
{
    return op == Opcode::BCOND || op == Opcode::CBZ || op == Opcode::CBNZ;
}

std::string InstructionSet::getConditionalBranchName(ConditionCode cond)
{
    return getBranchWithCondName(cond);
}

std::vector<AddressingMode> InstructionSet::getSupportedAddressingModes(Opcode op)
{
    if (op == Opcode::LDR || op == Opcode::STR)
    {
        return { AddressingMode::Immediate, AddressingMode::Register, AddressingMode::RegisterOffset, AddressingMode::PreIndex,
            AddressingMode::PostIndex };
    }
    else if (op == Opcode::LDP || op == Opcode::STP)
    {
        return { AddressingMode::RegisterPair, AddressingMode::PreIndex, AddressingMode::PostIndex };
    }
    else if (isMemoryOperation(op))
    {
        return { AddressingMode::RegisterOffset };
    }
    else
    {
        return { AddressingMode::Register, AddressingMode::Immediate };
    }
}

int InstructionSet::getDefaultOperandCount(Opcode op)
{
    switch (op)
    {
    // 三操作数指令
    case Opcode::ADD:
    case Opcode::SUB:
    case Opcode::MUL:
    case Opcode::SDIV:
    case Opcode::LSL:
    case Opcode::LSR:
    case Opcode::ASR:
    case Opcode::FADD:
    case Opcode::FSUB:
    case Opcode::FMUL:
    case Opcode::FDIV:
    case Opcode::VFADD:
    case Opcode::VFSUB:
    case Opcode::VFMUL:
    case Opcode::VFDIV:
        return 3;

    // 两操作数指令
    case Opcode::CMP:
    case Opcode::FCMP:
    case Opcode::MOV:
    case Opcode::FMOV:
    case Opcode::FCVT:
    case Opcode::FCVTZS:
    case Opcode::FABS:
    case Opcode::NEG:
    case Opcode::FNEG:
    case Opcode::CBZ:
    case Opcode::CBNZ:
    case Opcode::ADRP:
        return 2;

    // 一操作数指令
    case Opcode::B:
    case Opcode::BL:
    case Opcode::RET:
        return 1;

    // 内存操作指令
    case Opcode::LDR:
    case Opcode::STR:
        return 2; // 目标寄存器 + 内存地址表达式

    // 内存配对操作指令
    case Opcode::LDP:
    case Opcode::STP:
        return 3; // 两个目标寄存器 + 内存地址表达式

    // 向量加载存储指令
    case Opcode::LD1:
    case Opcode::ST1:
        return 2; // 向量寄存器 + 内存地址表达式

    // 条件分支指令
    case Opcode::BCOND:
        return 1; // 只需要目标标签

    default:
        return 0; // 未知指令
    }
}

std::string InstructionSet::getBranchWithCondName(ConditionCode cond)
{
    return "B." + getConditionCodeName(cond);
}

} // namespace ARM
