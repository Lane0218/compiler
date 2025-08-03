/**
 * @file ARMRegisterInfo.h
 * @brief ARM寄存器信息和工具类
 *
 * 本文件定义了ARM架构的寄存器信息类，为代码生成提供寄存器知识库。
 * 主要内容包括：
 * - RegisterType枚举：区分通用寄存器、浮点寄存器和特殊寄存器
 * - CallingConvention枚举：定义调用约定相关属性
 * - RegisterInfo类：提供寄存器相关的工具方法
 *
 * 该文件支持寄存器分配和函数调用约定实现，确保生成的代码符合ARM ABI。
 * 注意：物理寄存器编号统一使用Register.h中的编号系统。
 */

#ifndef ARM_REGISTER_INFO_H
#define ARM_REGISTER_INFO_H

#include <string>
#include <unordered_map>
#include <vector>
#include "Register.h"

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

// 注意：物理寄存器编号统一使用Register.h中的编号系统
// 不再定义ARM::Register枚举，直接使用RegisterManager的接口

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
 * 注意：所有方法现在使用int类型的物理寄存器ID（来自Register.h）
 */
class RegisterInfo
{
public:
    // 获取寄存器名称
    static std::string getName(int regId);

    // 获取寄存器类型
    static RegisterType getType(int regId);

    // 获取调用约定类型
    static CallingConvention getCallingConvention(int regId);

    // 检查是否为参数寄存器
    static bool isParameterRegister(int regId);

    // 检查是否为浮点参数寄存器
    static bool isFloatParameterRegister(int regId);

    // 获取所有参数寄存器
    static std::vector<int> getArgumentRegisters();

    // 获取所有浮点参数寄存器
    static std::vector<int> getFloatArgumentRegisters();

    // 获取所有被调用者保存的寄存器
    static std::vector<int> getCalleeSavedRegisters();

    // 获取所有调用者保存的寄存器
    static std::vector<int> getCallerSavedRegisters();

    // 获取向量化操作支持的寄存器
    static std::vector<int> getVectorRegisters();

    // 获取标量浮点寄存器名称
    static std::string getScalarFloatName(int regId, bool isDouble);

    // 获取向量寄存器名称
    static std::string getVectorName(int regId, VectorArrangement arr);

    // 获取特殊用途寄存器
    static std::vector<int> getSpecialRegisters();

    // 获取链接寄存器 (Link Register)
    static int getLinkRegister();

    // 获取栈指针寄存器 (Stack Pointer)
    static int getStackPointerRegister();

    // 获取帧指针寄存器 (Frame Pointer)
    static int getFramePointerRegister();

    // 检查是否为零寄存器
    static bool isZeroRegister(int regId);

    // 检查是否需要保存的寄存器
    static bool isCalleeSaved(int regId);

    // 检查是否为调用者保存的寄存器
    static bool isCallerSaved(int regId);

    // 获取函数返回值寄存器
    static int getReturnRegister(bool isFloat = false);

    // 获取第二个返回值寄存器 (用于返回复合类型等情况)
    static int getSecondReturnRegister(bool isFloat = false);

    // 获取指定索引的参数寄存器
    static int getArgumentRegister(int index, bool isFloat = false);

    // 获取临时寄存器 (通常用于代码生成的临时计算)
    static int getTemporaryRegister(bool isFloat = false);

    // 注意：不再需要静态映射表，直接使用RegisterManager的接口
};

} // namespace ARM

#endif // ARM_REGISTER_INFO_H
