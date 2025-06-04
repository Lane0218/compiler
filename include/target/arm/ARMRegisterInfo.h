// ARM寄存器信息
#pragma once

#include <map>
#include <set>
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
    IP = R12, // Intra-Procedure Call scratch register
    SP = R13, // Stack Pointer
    LR = R14, // Link Register
    PC = R15, // Program Counter
    // CPSR寄存器
    CPSR,
    // 无效寄存器
    INVALID_REG
};

// 寄存器类型
enum class RegisterType
{
    GENERAL, // 通用寄存器
    SPECIAL, // 特殊寄存器
    STATUS // 状态寄存器
};

// 寄存器信息管理类
class RegisterInfo
{
public:
    // 获取寄存器名称
    static std::string getRegisterName(Register reg);

    // 获取寄存器类型
    static RegisterType getRegisterType(Register reg);

    // 调用约定相关方法
    static bool isCalleeSaved(Register reg); // 被调用者保存的寄存器
    static bool isCallerSaved(Register reg); // 调用者保存的寄存器
    static bool isArgumentRegister(Register reg); // 参数寄存器
    static bool isReturnRegister(Register reg); // 返回值寄存器

    // 寄存器用途分类
    static bool isGeneralPurpose(Register reg);
    static bool isSpecial(Register reg);

    // 获取寄存器的别名
    static Register getAliasRegister(Register reg);

    // 获取特定类型的所有寄存器
    static std::vector<Register> getRegistersByType(RegisterType type);

    // 获取参数寄存器列表 (r0-r3)
    static std::vector<Register> getArgumentRegisters();

    // 获取返回值寄存器 (r0)
    static Register getReturnRegister();

    // 寄存器分配相关
    static std::vector<Register> getAllPhysicalRegisters();
    static std::vector<Register> getAllocatableRegisters();
    static bool                  isAvailableForAllocation(Register reg);

    // 初始化寄存器信息
    static void initialize();
};

} // namespace ARM