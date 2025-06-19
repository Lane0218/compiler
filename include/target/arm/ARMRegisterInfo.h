/**
 * @file ARMRegisterInfo.h
 * @brief ARM寄存器定义和信息
 * 
 * 本文件定义了ARM架构的寄存器集合及相关信息，为代码生成提供寄存器知识库。
 * 主要内容包括：
 * - Register枚举：定义所有ARM寄存器
 * - RegisterType枚举：区分通用寄存器、浮点寄存器和特殊寄存器
 * - CallingConvention枚举：定义调用约定相关属性
 * - RegisterInfo类：提供寄存器相关的工具方法
 * 
 * 该文件支持寄存器分配和函数调用约定实现，确保生成的代码符合ARM ABI。
 */

#ifndef ARM_REGISTER_INFO_H
#define ARM_REGISTER_INFO_H

#include <string>
#include <unordered_map>
#include <vector>

namespace ARM
{

/**
 * 寄存器类型枚举
 */
enum class RegisterType
{
    GPR, // 通用寄存器
    FPR, // 浮点/向量寄存器
    SPR // 特殊寄存器
};

/**
 * 调用约定类型
 */
enum class CallingConvention
{
    CallerSaved, // 调用者保存
    CalleeSaved, // 被调用者保存
    Special // 特殊用途
};

/**
 * AArch64寄存器枚举
 */
enum class Register
{
    // clang-format off
    // 通用寄存器
    X0, X1, X2, X3, X4, X5, X6, X7,
    X8, X9, X10, X11, X12, X13, X14, X15,
    X16, X17, X18, X19, X20, X21, X22, X23, 
    X24, X25, X26, X27, X28, X29, X30, XZR,
    SP,
    
    // 浮点/向量寄存器
    V0, V1, V2, V3, V4, V5, V6, V7,
    V8, V9, V10, V11, V12, V13, V14, V15,
    V16, V17, V18, V19, V20, V21, V22, V23,
    V24, V25, V26, V27, V28, V29, V30, V31,
    
    // 特殊寄存器别名
    FP = X29,  // 帧指针
    LR = X30,  // 链接寄存器
    
    INVALID_REG
    // clang-format on
};

/**
 * 向量寄存器排列方式
 */
enum class VectorArrangement
{
    B, // 8位元素 (16个)
    H, // 16位元素 (8个)
    S, // 32位元素 (4个)
    D, // 64位元素 (2个)
    Q // 128位单元素
};

/**
 * 寄存器信息类
 */
class RegisterInfo
{
public:
    // 获取寄存器名称
    static std::string getName(Register reg);

    // 获取寄存器类型
    static RegisterType getType(Register reg);

    // 获取调用约定类型
    static CallingConvention getCallingConvention(Register reg);

    // 获取64位版本的寄存器
    static Register get64BitVersion(Register reg);

    // 检查是否为参数寄存器
    static bool isParameterRegister(Register reg);

    // 检查是否为浮点参数寄存器
    static bool isFloatParameterRegister(Register reg);

    // 获取所有参数寄存器
    static std::vector<Register> getArgumentRegisters();

    // 获取所有浮点参数寄存器
    static std::vector<Register> getFloatArgumentRegisters();

    // 获取所有被调用者保存的寄存器
    static std::vector<Register> getCalleeSavedRegisters();

    // 获取所有调用者保存的寄存器
    static std::vector<Register> getCallerSavedRegisters();

    // 获取向量化操作支持的寄存器
    static std::vector<Register> getVectorRegisters();

    // 获取标量浮点寄存器名称
    static std::string getScalarFloatName(Register reg, bool isDouble);

    // 获取向量寄存器名称
    static std::string getVectorName(Register reg, VectorArrangement arr);

    // 获取特殊用途寄存器
    static std::vector<Register> getSpecialRegisters();

    // 获取链接寄存器 (Link Register)
    static Register getLinkRegister();

    // 获取栈指针寄存器 (Stack Pointer)
    static Register getStackPointerRegister();

    // 获取帧指针寄存器 (Frame Pointer)
    static Register getFramePointerRegister();

    // 检查是否为零寄存器
    static bool isZeroRegister(Register reg);

    // 检查是否需要保存的寄存器
    static bool isCalleeSaved(Register reg);

    // 检查是否为调用者保存的寄存器
    static bool isCallerSaved(Register reg);

    // 获取函数返回值寄存器
    static Register getReturnRegister(bool isFloat = false);

    // 获取第二个返回值寄存器 (用于返回复合类型等情况)
    static Register getSecondReturnRegister(bool isFloat = false);

    // 获取指定索引的参数寄存器
    static Register getArgumentRegister(int index, bool isFloat = false);

    // 获取临时寄存器 (通常用于代码生成的临时计算)
    static Register getTemporaryRegister(bool isFloat = false);

private:
    // 寄存器名称映射
    static const std::unordered_map<Register, std::string> regNames;

    // 寄存器类型映射
    static const std::unordered_map<Register, RegisterType> regTypes;

    // 调用约定映射
    static const std::unordered_map<Register, CallingConvention> callingConventions;
};

} // namespace ARM

#endif // ARM_REGISTER_INFO_H
