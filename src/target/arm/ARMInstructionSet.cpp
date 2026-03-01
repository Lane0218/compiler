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
    { Opcode::ADD, "ADD" }, { Opcode::SUB, "SUB" }, { Opcode::MUL, "MUL" }, { Opcode::MADD, "MADD" }, { Opcode::SDIV, "SDIV" },
    { Opcode::MOV, "MOV" }, {Opcode::NEG, "NEG" },
    // 位运算指令
    { Opcode::AND, "AND" }, { Opcode::ORR, "ORR" }, { Opcode::EOR, "EOR" },
    // 位移指令
    { Opcode::LSL, "lsl" }, { Opcode::LSR, "lsr" }, { Opcode::ASR, "asr" },
    { Opcode::MOVZ, "MOVZ" }, { Opcode::MOVK, "MOVK" }, { Opcode::MOVN, "MOVN" },
    { Opcode::LDR, "LDR" },
    { Opcode::STR, "STR" }, { Opcode::CMP, "CMP" }, { Opcode::CSET, "CSET" }, { Opcode::CSEL, "CSEL" }, { Opcode::CBNZ, "CBNZ" },

    // 2. 控制流指令
    { Opcode::B, "B" }, { Opcode::BCOND, "B.cond" }, // 占位符，实际使用时会被替换
    { Opcode::CBZ, "CBZ" }, { Opcode::CBNZ, "CBNZ" }, { Opcode::BL, "BL" }, { Opcode::RET, "RET" },

    // 3. 单精度浮点指令
    { Opcode::FADD, "FADD" }, { Opcode::FSUB, "FSUB" }, { Opcode::FMUL, "FMUL" }, { Opcode::FDIV, "FDIV" }, { Opcode::FABS, "FABS" },
    { Opcode::FNEG, "FNEG" }, { Opcode::FMOV, "FMOV" }, { Opcode::FCMP, "FCMP" }, { Opcode::FCVT, "FCVT" }, { Opcode::SCVTF, "SCVTF" }, { Opcode::FCVTZS, "FCVTZS" },

    // 4. 内存与栈操作
    { Opcode::LDP, "LDP" }, { Opcode::STP, "STP" }, { Opcode::ADRP, "ADRP" },

    // 4.5. 预取指令 (ARM64)
    { Opcode::PRFM, "prfm" },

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
    case Opcode::PRFM:
        return true;
    default:
        return false;
    }
}

std::string InstructionSet::getBranchWithCondName(ConditionCode cond)
{
    return "B." + getConditionCodeName(cond);
}

} // namespace ARM
