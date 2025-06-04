// ARM寄存器信息
// src/target/arm/ARMRegisterInfo.cpp
#include "target/arm/ARMRegisterInfo.h"
#include <cassert>
#include <unordered_map>

namespace ARM
{

// 寄存器名称映射
static std::unordered_map<Register, std::string> registerNames;

// 寄存器类型映射
static std::unordered_map<Register, RegisterType> registerTypes;

// 被调用者保存的寄存器 (r4-r11, sp)
static std::set<Register> calleeSavedRegisters;

// 调用者保存的寄存器 (r0-r3, r12, lr, pc)
static std::set<Register> callerSavedRegisters;

// 参数寄存器 (r0-r3)
static std::set<Register> argumentRegisters;

// 返回值寄存器 (r0)
static Register returnRegister;

// 寄存器别名映射
static std::unordered_map<Register, Register> registerAliases;

// 初始化寄存器信息
void RegisterInfo::initialize()
{
    // 初始化寄存器名称
    registerNames = { { Register::R0, "r0" }, { Register::R1, "r1" }, { Register::R2, "r2" }, { Register::R3, "r3" }, { Register::R4, "r4" },
        { Register::R5, "r5" }, { Register::R6, "r6" }, { Register::R7, "r7" }, { Register::R8, "r8" }, { Register::R9, "r9" },
        { Register::R10, "r10" }, { Register::R11, "r11" }, { Register::R12, "r12" }, { Register::SP, "sp" }, { Register::LR, "lr" },
        { Register::PC, "pc" }, { Register::CPSR, "cpsr" }, { Register::INVALID_REG, "invalid" } };

    // 初始化寄存器类型
    for (int i = static_cast<int>(Register::R0); i <= static_cast<int>(Register::R12); ++i)
    {
        registerTypes[static_cast<Register>(i)] = RegisterType::GENERAL;
    }

    registerTypes[Register::SP] = RegisterType::SPECIAL;
    registerTypes[Register::LR] = RegisterType::SPECIAL;
    registerTypes[Register::PC] = RegisterType::SPECIAL;
    registerTypes[Register::CPSR] = RegisterType::STATUS;

    // 初始化被调用者保存的寄存器（根据ARM调用约定）
    calleeSavedRegisters
        = { Register::R4, Register::R5, Register::R6, Register::R7, Register::R8, Register::R9, Register::R10, Register::R11, Register::SP };

    // 初始化调用者保存的寄存器（根据ARM调用约定）
    callerSavedRegisters = { Register::R0, Register::R1, Register::R2, Register::R3, Register::R12, Register::LR, Register::PC };

    // 初始化参数寄存器
    argumentRegisters = { Register::R0, Register::R1, Register::R2, Register::R3 };

    // 初始化返回值寄存器
    returnRegister = Register::R0;

    // 初始化寄存器别名
    registerAliases = { { Register::SP, Register::R13 }, { Register::LR, Register::R14 }, { Register::PC, Register::R15 } };
}

std::string RegisterInfo::getRegisterName(Register reg)
{
    auto it = registerNames.find(reg);
    assert(it != registerNames.end() && "Invalid register");
    return it->second;
}

RegisterType RegisterInfo::getRegisterType(Register reg)
{
    auto it = registerTypes.find(reg);
    if (it != registerTypes.end())
    {
        return it->second;
    }
    return RegisterType::GENERAL; // 默认为通用寄存器
}

bool RegisterInfo::isCalleeSaved(Register reg)
{
    return calleeSavedRegisters.find(reg) != calleeSavedRegisters.end();
}

bool RegisterInfo::isCallerSaved(Register reg)
{
    return callerSavedRegisters.find(reg) != callerSavedRegisters.end();
}

bool RegisterInfo::isArgumentRegister(Register reg)
{
    return argumentRegisters.find(reg) != argumentRegisters.end();
}

bool RegisterInfo::isReturnRegister(Register reg)
{
    return reg == returnRegister;
}

bool RegisterInfo::isGeneralPurpose(Register reg)
{
    return getRegisterType(reg) == RegisterType::GENERAL;
}

bool RegisterInfo::isSpecial(Register reg)
{
    return getRegisterType(reg) == RegisterType::SPECIAL || getRegisterType(reg) == RegisterType::STATUS;
}

Register RegisterInfo::getAliasRegister(Register reg)
{
    auto it = registerAliases.find(reg);
    if (it != registerAliases.end())
    {
        return it->second;
    }
    return reg; // 如果没有别名，返回原寄存器
}

std::vector<Register> RegisterInfo::getRegistersByType(RegisterType type)
{
    std::vector<Register> result;
    for (const auto &pair : registerTypes)
    {
        if (pair.second == type)
        {
            result.push_back(pair.first);
        }
    }
    return result;
}

std::vector<Register> RegisterInfo::getArgumentRegisters()
{
    return { Register::R0, Register::R1, Register::R2, Register::R3 };
}

Register RegisterInfo::getReturnRegister()
{
    return Register::R0;
}

std::vector<Register> RegisterInfo::getAllPhysicalRegisters()
{
    std::vector<Register> result;
    // 添加所有寄存器（除了INVALID_REG）
    for (int i = static_cast<int>(Register::R0); i < static_cast<int>(Register::INVALID_REG); ++i)
    {
        result.push_back(static_cast<Register>(i));
    }
    return result;
}

std::vector<Register> RegisterInfo::getAllocatableRegisters()
{
    std::vector<Register> result;

    // 可分配的寄存器：
    // 1. 通用寄存器 r0-r3 (调用者保存，用于传参和返回)
    // 2. 通用寄存器 r4-r11 (被调用者保存，用于局部变量)
    // 3. 内部调用临时寄存器 r12 (ip)
    for (int i = static_cast<int>(Register::R0); i <= static_cast<int>(Register::R12); ++i)
    {
        result.push_back(static_cast<Register>(i));
    }

    return result;
}

bool RegisterInfo::isAvailableForAllocation(Register reg)
{
    // 特殊寄存器(SP, LR, PC)和状态寄存器(CPSR)不可分配
    if (reg == Register::SP || reg == Register::LR || reg == Register::PC || reg == Register::CPSR || reg == Register::INVALID_REG)
    {
        return false;
    }

    // 只有通用寄存器(r0-r12)可分配
    return isGeneralPurpose(reg);
}

} // namespace ARM
