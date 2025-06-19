/**
 * @file ARMRegisterInfo.cpp
 * @brief ARM寄存器信息实现
 * 
 * 本文件实现了ARMRegisterInfo.h中定义的ARM寄存器信息类和相关功能。
 * 它提供ARM架构寄存器集合的完整信息，包括寄存器名称、类型、调用约定等。
 * 
 * 主要实现包括：
 * - 寄存器名称与物理寄存器编号的映射
 * - 寄存器类型（通用、浮点、特殊）的信息
 * - 调用约定相关的寄存器分类
 * - 参数传递和返回值相关的寄存器规则
 * - 不同形式的寄存器名称表示
 * 
 * 该实现确保生成的代码符合ARM架构ABI规范。
 */

#include "target/arm/ARMRegisterInfo.h"

namespace ARM
{

// 寄存器名称映射实现
const std::unordered_map<Register, std::string> RegisterInfo::regNames = {
    // 通用寄存器
    { Register::X0, "x0" }, { Register::X1, "x1" }, { Register::X2, "x2" }, { Register::X3, "x3" }, { Register::X4, "x4" }, { Register::X5, "x5" },
    { Register::X6, "x6" }, { Register::X7, "x7" }, { Register::X8, "x8" }, { Register::X9, "x9" }, { Register::X10, "x10" },
    { Register::X11, "x11" }, { Register::X12, "x12" }, { Register::X13, "x13" }, { Register::X14, "x14" }, { Register::X15, "x15" },
    { Register::X16, "x16" }, { Register::X17, "x17" }, { Register::X18, "x18" }, { Register::X19, "x19" }, { Register::X20, "x20" },
    { Register::X21, "x21" }, { Register::X22, "x22" }, { Register::X23, "x23" }, { Register::X24, "x24" }, { Register::X25, "x25" },
    { Register::X26, "x26" }, { Register::X27, "x27" }, { Register::X28, "x28" }, { Register::X29, "x29" }, { Register::X30, "x30" },
    { Register::XZR, "xzr" }, { Register::SP, "sp" },

    // 浮点/向量寄存器
    { Register::V0, "v0" }, { Register::V1, "v1" }, { Register::V2, "v2" }, { Register::V3, "v3" }, { Register::V4, "v4" }, { Register::V5, "v5" },
    { Register::V6, "v6" }, { Register::V7, "v7" }, { Register::V8, "v8" }, { Register::V9, "v9" }, { Register::V10, "v10" },
    { Register::V11, "v11" }, { Register::V12, "v12" }, { Register::V13, "v13" }, { Register::V14, "v14" }, { Register::V15, "v15" },
    { Register::V16, "v16" }, { Register::V17, "v17" }, { Register::V18, "v18" }, { Register::V19, "v19" }, { Register::V20, "v20" },
    { Register::V21, "v21" }, { Register::V22, "v22" }, { Register::V23, "v23" }, { Register::V24, "v24" }, { Register::V25, "v25" },
    { Register::V26, "v26" }, { Register::V27, "v27" }, { Register::V28, "v28" }, { Register::V29, "v29" }, { Register::V30, "v30" },
    { Register::V31, "v31" },

    // 特殊寄存器别名
    { Register::FP, "fp" }, { Register::LR, "lr" }
};

// 寄存器类型映射实现
const std::unordered_map<Register, RegisterType> RegisterInfo::regTypes = {
    // 通用寄存器
    { Register::X0, RegisterType::GPR }, { Register::X1, RegisterType::GPR }, { Register::X2, RegisterType::GPR },
    { Register::X3, RegisterType::GPR }, { Register::X4, RegisterType::GPR }, { Register::X5, RegisterType::GPR },
    { Register::X6, RegisterType::GPR }, { Register::X7, RegisterType::GPR }, { Register::X8, RegisterType::GPR },
    { Register::X9, RegisterType::GPR }, { Register::X10, RegisterType::GPR }, { Register::X11, RegisterType::GPR },
    { Register::X12, RegisterType::GPR }, { Register::X13, RegisterType::GPR }, { Register::X14, RegisterType::GPR },
    { Register::X15, RegisterType::GPR }, { Register::X16, RegisterType::GPR }, { Register::X17, RegisterType::GPR },
    { Register::X18, RegisterType::GPR }, { Register::X19, RegisterType::GPR }, { Register::X20, RegisterType::GPR },
    { Register::X21, RegisterType::GPR }, { Register::X22, RegisterType::GPR }, { Register::X23, RegisterType::GPR },
    { Register::X24, RegisterType::GPR }, { Register::X25, RegisterType::GPR }, { Register::X26, RegisterType::GPR },
    { Register::X27, RegisterType::GPR }, { Register::X28, RegisterType::GPR }, { Register::X29, RegisterType::GPR },
    { Register::X30, RegisterType::GPR }, { Register::XZR, RegisterType::GPR }, { Register::SP, RegisterType::SPR },

    // 浮点/向量寄存器
    { Register::V0, RegisterType::FPR }, { Register::V1, RegisterType::FPR }, { Register::V2, RegisterType::FPR },
    { Register::V3, RegisterType::FPR }, { Register::V4, RegisterType::FPR }, { Register::V5, RegisterType::FPR },
    { Register::V6, RegisterType::FPR }, { Register::V7, RegisterType::FPR }, { Register::V8, RegisterType::FPR },
    { Register::V9, RegisterType::FPR }, { Register::V10, RegisterType::FPR }, { Register::V11, RegisterType::FPR },
    { Register::V12, RegisterType::FPR }, { Register::V13, RegisterType::FPR }, { Register::V14, RegisterType::FPR },
    { Register::V15, RegisterType::FPR }, { Register::V16, RegisterType::FPR }, { Register::V17, RegisterType::FPR },
    { Register::V18, RegisterType::FPR }, { Register::V19, RegisterType::FPR }, { Register::V20, RegisterType::FPR },
    { Register::V21, RegisterType::FPR }, { Register::V22, RegisterType::FPR }, { Register::V23, RegisterType::FPR },
    { Register::V24, RegisterType::FPR }, { Register::V25, RegisterType::FPR }, { Register::V26, RegisterType::FPR },
    { Register::V27, RegisterType::FPR }, { Register::V28, RegisterType::FPR }, { Register::V29, RegisterType::FPR },
    { Register::V30, RegisterType::FPR }, { Register::V31, RegisterType::FPR }
};

// 调用约定映射实现
const std::unordered_map<Register, CallingConvention> RegisterInfo::callingConventions = {
    // 通用寄存器
    { Register::X0, CallingConvention::CallerSaved }, { Register::X1, CallingConvention::CallerSaved },
    { Register::X2, CallingConvention::CallerSaved }, { Register::X3, CallingConvention::CallerSaved },
    { Register::X4, CallingConvention::CallerSaved }, { Register::X5, CallingConvention::CallerSaved },
    { Register::X6, CallingConvention::CallerSaved }, { Register::X7, CallingConvention::CallerSaved },
    { Register::X8, CallingConvention::CallerSaved }, { Register::X9, CallingConvention::CallerSaved },
    { Register::X10, CallingConvention::CallerSaved }, { Register::X11, CallingConvention::CallerSaved },
    { Register::X12, CallingConvention::CallerSaved }, { Register::X13, CallingConvention::CallerSaved },
    { Register::X14, CallingConvention::CallerSaved }, { Register::X15, CallingConvention::CallerSaved },
    { Register::X16, CallingConvention::CallerSaved }, { Register::X17, CallingConvention::CallerSaved },
    { Register::X18, CallingConvention::CallerSaved }, { Register::X19, CallingConvention::CalleeSaved },
    { Register::X20, CallingConvention::CalleeSaved }, { Register::X21, CallingConvention::CalleeSaved },
    { Register::X22, CallingConvention::CalleeSaved }, { Register::X23, CallingConvention::CalleeSaved },
    { Register::X24, CallingConvention::CalleeSaved }, { Register::X25, CallingConvention::CalleeSaved },
    { Register::X26, CallingConvention::CalleeSaved }, { Register::X27, CallingConvention::CalleeSaved },
    { Register::X28, CallingConvention::CalleeSaved }, { Register::X29, CallingConvention::CalleeSaved },
    { Register::X30, CallingConvention::CalleeSaved }, { Register::XZR, CallingConvention::Special }, { Register::SP, CallingConvention::Special },

    // 浮点/向量寄存器
    { Register::V0, CallingConvention::CallerSaved }, { Register::V1, CallingConvention::CallerSaved },
    { Register::V2, CallingConvention::CallerSaved }, { Register::V3, CallingConvention::CallerSaved },
    { Register::V4, CallingConvention::CallerSaved }, { Register::V5, CallingConvention::CallerSaved },
    { Register::V6, CallingConvention::CallerSaved }, { Register::V7, CallingConvention::CallerSaved },
    { Register::V8, CallingConvention::CalleeSaved }, { Register::V9, CallingConvention::CalleeSaved },
    { Register::V10, CallingConvention::CalleeSaved }, { Register::V11, CallingConvention::CalleeSaved },
    { Register::V12, CallingConvention::CalleeSaved }, { Register::V13, CallingConvention::CalleeSaved },
    { Register::V14, CallingConvention::CalleeSaved }, { Register::V15, CallingConvention::CalleeSaved },
    { Register::V16, CallingConvention::CallerSaved }, { Register::V17, CallingConvention::CallerSaved },
    { Register::V18, CallingConvention::CallerSaved }, { Register::V19, CallingConvention::CallerSaved },
    { Register::V20, CallingConvention::CallerSaved }, { Register::V21, CallingConvention::CallerSaved },
    { Register::V22, CallingConvention::CallerSaved }, { Register::V23, CallingConvention::CallerSaved },
    { Register::V24, CallingConvention::CallerSaved }, { Register::V25, CallingConvention::CallerSaved },
    { Register::V26, CallingConvention::CallerSaved }, { Register::V27, CallingConvention::CallerSaved },
    { Register::V28, CallingConvention::CallerSaved }, { Register::V29, CallingConvention::CallerSaved },
    { Register::V30, CallingConvention::CallerSaved }, { Register::V31, CallingConvention::CallerSaved }
};

// 获取寄存器名称
std::string RegisterInfo::getName(Register reg)
{
    auto it = regNames.find(reg);
    if (it != regNames.end())
    {
        return it->second;
    }
    return "invalid_reg";
}

// 获取寄存器类型
RegisterType RegisterInfo::getType(Register reg)
{
    auto it = regTypes.find(reg);
    if (it != regTypes.end())
    {
        return it->second;
    }
    return RegisterType::GPR; // 默认返回GPR类型
}

// 获取调用约定类型
CallingConvention RegisterInfo::getCallingConvention(Register reg)
{
    auto it = callingConventions.find(reg);
    if (it != callingConventions.end())
    {
        return it->second;
    }
    return CallingConvention::Special; // 默认返回Special
}

// 获取64位版本的寄存器
Register RegisterInfo::get64BitVersion(Register reg)
{
    // 在AArch64中，所有寄存器都是64位的
    return reg;
}

// 检查是否为参数寄存器
bool RegisterInfo::isParameterRegister(Register reg)
{
    if (getType(reg) == RegisterType::GPR)
    {
        return reg >= Register::X0 && reg <= Register::X7;
    }
    return false;
}

// 检查是否为浮点参数寄存器
bool RegisterInfo::isFloatParameterRegister(Register reg)
{
    if (getType(reg) == RegisterType::FPR)
    {
        return reg >= Register::V0 && reg <= Register::V7;
    }
    return false;
}

// 获取所有参数寄存器
std::vector<Register> RegisterInfo::getArgumentRegisters()
{
    return { Register::X0, Register::X1, Register::X2, Register::X3, Register::X4, Register::X5, Register::X6, Register::X7 };
}

// 获取所有浮点参数寄存器
std::vector<Register> RegisterInfo::getFloatArgumentRegisters()
{
    return { Register::V0, Register::V1, Register::V2, Register::V3, Register::V4, Register::V5, Register::V6, Register::V7 };
}

// 获取所有被调用者保存的寄存器
std::vector<Register> RegisterInfo::getCalleeSavedRegisters()
{
    return { Register::X19, Register::X20, Register::X21, Register::X22, Register::X23, Register::X24, Register::X25, Register::X26, Register::X27,
        Register::X28, Register::X29, Register::X30, Register::V8, Register::V9, Register::V10, Register::V11, Register::V12, Register::V13,
        Register::V14, Register::V15 };
}

// 获取所有调用者保存的寄存器
std::vector<Register> RegisterInfo::getCallerSavedRegisters()
{
    return { Register::X0, Register::X1, Register::X2, Register::X3, Register::X4, Register::X5, Register::X6, Register::X7, Register::X8,
        Register::X9, Register::X10, Register::X11, Register::X12, Register::X13, Register::X14, Register::X15, Register::X16, Register::X17,
        Register::X18, Register::V0, Register::V1, Register::V2, Register::V3, Register::V4, Register::V5, Register::V6, Register::V7, Register::V16,
        Register::V17, Register::V18, Register::V19, Register::V20, Register::V21, Register::V22, Register::V23, Register::V24, Register::V25,
        Register::V26, Register::V27, Register::V28, Register::V29, Register::V30, Register::V31 };
}

// 获取向量化操作支持的寄存器
std::vector<Register> RegisterInfo::getVectorRegisters()
{
    std::vector<Register> regs;
    for (int i = static_cast<int>(Register::V0); i <= static_cast<int>(Register::V31); ++i)
    {
        regs.push_back(static_cast<Register>(i));
    }
    return regs;
}

// 获取标量浮点寄存器名称
std::string RegisterInfo::getScalarFloatName(Register reg, bool isDouble)
{
    if (getType(reg) != RegisterType::FPR)
    {
        return "invalid_float_reg";
    }

    std::string baseName = regNames.at(reg);
    // 根据浮点精度决定后缀
    if (isDouble)
    {
        return baseName + ".d"; // 64位双精度
    }
    else
    {
        return baseName + ".s"; // 32位单精度
    }
}

// 获取向量寄存器名称
std::string RegisterInfo::getVectorName(Register reg, VectorArrangement arr)
{
    if (getType(reg) != RegisterType::FPR)
    {
        return "invalid_vector_reg";
    }

    std::string baseName = regNames.at(reg);
    std::string suffix;

    // 根据向量元素排列添加后缀
    switch (arr)
    {
    case VectorArrangement::B:
        suffix = ".16b";
        break;
    case VectorArrangement::H:
        suffix = ".8h";
        break;
    case VectorArrangement::S:
        suffix = ".4s";
        break;
    case VectorArrangement::D:
        suffix = ".2d";
        break;
    case VectorArrangement::Q:
        suffix = ".1q";
        break;
    }

    return baseName + suffix;
}

// 获取特殊用途寄存器
std::vector<Register> RegisterInfo::getSpecialRegisters()
{
    return { Register::SP, Register::XZR };
}

// 获取链接寄存器 (Link Register)
Register RegisterInfo::getLinkRegister()
{
    return Register::X30; // LR 在 AArch64 中是 X30
}

// 获取栈指针寄存器 (Stack Pointer)
Register RegisterInfo::getStackPointerRegister()
{
    return Register::SP;
}

// 获取帧指针寄存器 (Frame Pointer)
Register RegisterInfo::getFramePointerRegister()
{
    return Register::X29; // FP 在 AArch64 中是 X29
}

// 检查是否为零寄存器
bool RegisterInfo::isZeroRegister(Register reg)
{
    return reg == Register::XZR;
}

// 检查是否需要保存的寄存器
bool RegisterInfo::isCalleeSaved(Register reg)
{
    auto it = callingConventions.find(reg);
    if (it != callingConventions.end())
    {
        return it->second == CallingConvention::CalleeSaved;
    }
    return false;
}

// 检查是否为调用者保存的寄存器
bool RegisterInfo::isCallerSaved(Register reg)
{
    auto it = callingConventions.find(reg);
    if (it != callingConventions.end())
    {
        return it->second == CallingConvention::CallerSaved;
    }
    return false;
}

// 获取函数返回值寄存器
Register RegisterInfo::getReturnRegister(bool isFloat)
{
    return isFloat ? Register::V0 : Register::X0;
}

// 获取第二个返回值寄存器 (用于返回复合类型等情况)
Register RegisterInfo::getSecondReturnRegister(bool isFloat)
{
    return isFloat ? Register::V1 : Register::X1;
}

// 获取指定索引的参数寄存器
Register RegisterInfo::getArgumentRegister(int index, bool isFloat)
{
    if (isFloat)
    {
        if (index >= 0 && index < 8)
        {
            return static_cast<Register>(static_cast<int>(Register::V0) + index);
        }
    }
    else
    {
        if (index >= 0 && index < 8)
        {
            return static_cast<Register>(static_cast<int>(Register::X0) + index);
        }
    }
    return Register::INVALID_REG;
}

// 获取临时寄存器 (通常用于代码生成的临时计算)
Register RegisterInfo::getTemporaryRegister(bool isFloat)
{
    // 为了不干扰参数传递，使用非参数寄存器
    return isFloat ? Register::V16 : Register::X16;
}

} // namespace ARM
