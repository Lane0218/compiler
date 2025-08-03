/**
 * @file ARMRegisterInfo.cpp
 * @brief ARM寄存器信息实现
 *
 * 本文件实现了ARMRegisterInfo.h中定义的ARM寄存器信息类和相关功能。
 * 它提供ARM架构寄存器集合的完整信息，包括寄存器名称、类型、调用约定等。
 *
 * 主要实现包括：
 * - 寄存器名称与物理寄存器编号的映射（通过RegisterManager）
 * - 寄存器类型（通用、浮点、特殊）的信息
 * - 调用约定相关的寄存器分类
 * - 参数传递和返回值相关的寄存器规则
 * - 不同形式的寄存器名称表示
 *
 * 该实现确保生成的代码符合ARM架构ABI规范。
 * 注意：现在统一使用Register.h中的物理寄存器编号系统。
 */

#include "ARMRegisterInfo.h"

namespace ARM
{

// 获取寄存器名称
std::string RegisterInfo::getName(int regId)
{
    return RegisterManager::getPhysicalRegisterName(regId);
}

// 获取寄存器类型
RegisterType RegisterInfo::getType(int regId)
{
    if (RegisterManager::isPhysicalGPR(regId) || RegisterManager::isZeroRegister(regId)) {
        return RegisterType::GPR;
    } else if (RegisterManager::isPhysicalFPR(regId)) {
        return RegisterType::FPR;
    } else if (RegisterManager::isStackPointer(regId)) {
        return RegisterType::SPR;
    }
    return RegisterType::GPR; // 默认返回GPR类型
}

// 获取调用约定类型
CallingConvention RegisterInfo::getCallingConvention(int regId)
{
    if (RegisterManager::isCalleeSaved(regId)) {
        return CallingConvention::CalleeSaved;
    } else if (RegisterManager::isCallerSaved(regId)) {
        return CallingConvention::CallerSaved;
    } else {
        return CallingConvention::Special; // 栈指针、零寄存器等特殊寄存器
    }
}

// 检查是否为参数寄存器
bool RegisterInfo::isParameterRegister(int regId)
{
    if (RegisterManager::isPhysicalGPR(regId)) {
        int physNum = regId - RegID::PHYS_GPR_BASE;
        return physNum >= 0 && physNum <= 7; // X0-X7
    }
    return false;
}

// 检查是否为浮点参数寄存器
bool RegisterInfo::isFloatParameterRegister(int regId)
{
    if (RegisterManager::isPhysicalFPR(regId)) {
        int physNum = regId - RegID::PHYS_FPR_BASE;
        return physNum >= 0 && physNum <= 7; // V0-V7
    }
    return false;
}

// 获取所有参数寄存器
std::vector<int> RegisterInfo::getArgumentRegisters()
{
    return RegisterManager::getArgumentRegisters(false);
}

// 获取所有浮点参数寄存器
std::vector<int> RegisterInfo::getFloatArgumentRegisters()
{
    return RegisterManager::getArgumentRegisters(true);
}

// 获取所有被调用者保存的寄存器
std::vector<int> RegisterInfo::getCalleeSavedRegisters()
{
    std::vector<int> regs;
    auto intRegs = RegisterManager::getCalleeSavedRegisters(false);
    auto fpRegs = RegisterManager::getCalleeSavedRegisters(true);

    regs.insert(regs.end(), intRegs.begin(), intRegs.end());
    regs.insert(regs.end(), fpRegs.begin(), fpRegs.end());

    return regs;
}

// 获取所有调用者保存的寄存器
std::vector<int> RegisterInfo::getCallerSavedRegisters()
{
    std::vector<int> regs;
    auto intRegs = RegisterManager::getCallerSavedRegisters(false);
    auto fpRegs = RegisterManager::getCallerSavedRegisters(true);

    regs.insert(regs.end(), intRegs.begin(), intRegs.end());
    regs.insert(regs.end(), fpRegs.begin(), fpRegs.end());

    return regs;
}

// 获取向量化操作支持的寄存器
std::vector<int> RegisterInfo::getVectorRegisters()
{
    std::vector<int> regs;
    // 所有浮点寄存器都支持向量操作 V0-V31
    for (int i = 0; i <= 31; i++) {
        regs.push_back(RegisterManager::getPhysicalRegister(i, true));
    }
    return regs;
}

// 获取标量浮点寄存器名称
std::string RegisterInfo::getScalarFloatName(int regId, bool isDouble)
{
    if (getType(regId) != RegisterType::FPR)
    {
        return "invalid_float_reg";
    }

    std::string baseName = RegisterManager::getPhysicalRegisterName(regId);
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
std::string RegisterInfo::getVectorName(int regId, VectorArrangement arr)
{
    if (getType(regId) != RegisterType::FPR)
    {
        return "invalid_vector_reg";
    }

    std::string baseName = RegisterManager::getPhysicalRegisterName(regId);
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
std::vector<int> RegisterInfo::getSpecialRegisters()
{
    return { RegisterManager::getStackPointer(), RegisterManager::getPhysicalRegister(31, false) }; // SP, XZR
}

// 获取链接寄存器 (Link Register)
int RegisterInfo::getLinkRegister()
{
    return RegisterManager::getLinkRegister();
}

// 获取栈指针寄存器 (Stack Pointer)
int RegisterInfo::getStackPointerRegister()
{
    return RegisterManager::getStackPointer();
}

// 获取帧指针寄存器 (Frame Pointer)
int RegisterInfo::getFramePointerRegister()
{
    return RegisterManager::getFramePointerRegister();
}

// 检查是否为零寄存器
bool RegisterInfo::isZeroRegister(int regId)
{
    return RegisterManager::isZeroRegister(regId);
}

// 检查是否需要保存的寄存器
bool RegisterInfo::isCalleeSaved(int regId)
{
    return RegisterManager::isCalleeSaved(regId);
}

// 检查是否为调用者保存的寄存器
bool RegisterInfo::isCallerSaved(int regId)
{
    return RegisterManager::isCallerSaved(regId);
}

// 获取函数返回值寄存器
int RegisterInfo::getReturnRegister(bool isFloat)
{
    return RegisterManager::getReturnRegister(isFloat);
}

// 获取第二个返回值寄存器 (用于返回复合类型等情况)
int RegisterInfo::getSecondReturnRegister(bool isFloat)
{
    return RegisterManager::getArgumentRegister(1, isFloat); // X1 或 V1
}

// 获取指定索引的参数寄存器
int RegisterInfo::getArgumentRegister(int index, bool isFloat)
{
    return RegisterManager::getArgumentRegister(index, isFloat);
}

// 获取临时寄存器 (通常用于代码生成的临时计算)
int RegisterInfo::getTemporaryRegister(bool isFloat)
{
    return RegisterManager::getTemporaryRegister(isFloat);
}

} // namespace ARM
