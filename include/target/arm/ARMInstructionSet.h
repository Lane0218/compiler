/**
 * @file ARMInstructionSet.h
 * @brief ARM指令集定义
 * 
 * 本文件定义了ARM指令集的核心组件，包括操作码、条件码、寻址模式等。
 * 它为ARM后端提供了指令表示的基础，定义了支持的ARM指令及其特性。
 * 
 * 主要内容包括：
 * - Opcode枚举：表示ARM支持的指令操作码
 * - ConditionCode枚举：表示条件分支的条件码
 * - AddressingMode枚举：定义内存操作的寻址模式
 * - InstructionSet类：提供指令相关的工具方法
 * 
 * 该文件为指令选择和代码生成提供了必要的ARM架构信息。
 */

#ifndef ARM_INSTRUCTION_SET_H
#define ARM_INSTRUCTION_SET_H

#include "ARMRegisterInfo.h"
#include <string>
#include <unordered_map>
#include <vector>

namespace ARM
{

/**
 * 条件码枚举，用于条件分支指令
 */
enum class ConditionCode
{
    EQ, // 等于
    NE, // 不等于
    GT, // 有符号大于
    GE, // 有符号大于等于
    LT, // 有符号小于
    LE, // 有符号小于等于
    VS, // 溢出
    VC, // 未溢出
    HI, // 无符号大于
    LS, // 无符号小于等于
    AL // 总是执行
};

/**
 * ARM指令操作码枚举
 */
enum class Opcode
{
    // 1. 核心整数指令
    ADD, // 整数加法
    SUB, // 整数减法
    MUL, // 整数乘法
    MADD, // 乘加指令 (Multiply-Add): Rd = (Rn × Rm) + Ra
    SDIV, // 有符号整数除法
    NEG, // 取负

    // 位运算指令
    AND, // 按位与
    ORR, // 按位或
    EOR, // 按位异或

    MOV, // 加载立即数
    MOVZ, // 加载立即数并清零其他位 (16位一次)
    MOVK, // 加载立即数并保留其他位 (16位一次)
    MOVN, // 加载立即数的按位取反 (用于负数)
    LDR, // 加载
    STR, // 存储
    CMP, // 比较
    CSET, // 条件设置
    CSEL, // 条件选择

    // 2. 控制流指令
    B, // 无条件跳转
    BCOND, // 条件跳转 (通用表示，实际使用时会替换为B.cond)
    CBZ, // 比较为零则跳转
    CBNZ, // 比较不为零则跳转
    BL, // 分支并链接(函数调用)
    RET, // 函数返回

    // 3. 单精度浮点指令
    FADD, // 浮点加法
    FSUB, // 浮点减法
    FMUL, // 浮点乘法
    FDIV, // 浮点除法
    FABS, // 浮点绝对值
    FNEG, // 浮点取负
    FMOV, // 浮点数据移动
    FCMP, // 浮点比较
    FCVT, // 浮点精度转换 (如double到float)
    SCVTF, // 有符号整数转浮点
    FCVTZS, // 浮点转整数(向零舍入)

    // 4. 内存与栈操作
    LDP, // 加载对
    STP, // 存储对
    ADRP, // 计算地址高21位

    // 5. NEON向量指令
    LD1, // 加载向量
    ST1, // 存储向量
    VFADD, // 向量浮点加法
    VFSUB, // 向量浮点减法
    VFMUL, // 向量浮点乘法
    VFDIV // 向量浮点除法
};

/**
 * 指令的寻址模式
 */
enum class AddressingMode
{
    Immediate, // 立即数寻址
    Register, // 寄存器寻址
    RegisterOffset, // 寄存器+偏移寻址：[X1, #8]
    PreIndex, // 预索引寻址：[X1, #8]!
    PostIndex, // 后索引寻址：[X1], #8
    RegisterPair // 寄存器对寻址：用于LDP/STP
};

/**
 * 内存操作指令中偏移量的类型
 */
enum class OffsetType
{
    Immediate, // 立即数偏移
    Register, // 寄存器偏移
    ScaledRegister // 缩放寄存器偏移
};

/**
 * ARM指令信息
 */
class InstructionSet
{
public:
    /**
     * 获取指令的字符串表示
     */
    static std::string getOpcodeName(Opcode op);

    /**
     * 获取条件码的字符串表示
     */
    static std::string getConditionCodeName(ConditionCode cond);

    /**
     * 检查指令是否为浮点指令
     */
    static bool isFloatingPoint(Opcode op);

    /**
     * 检查指令是否为向量指令
     */
    static bool isVector(Opcode op);

    /**
     * 检查指令是否为控制流指令
     */
    static bool isControlFlow(Opcode op);

    /**
     * 检查指令是否为内存操作指令
     */
    static bool isMemoryOperation(Opcode op);

    /**
     * 检查指令是否为算术指令
     */
    static bool isArithmetic(Opcode op);

    /**
     * 检查指令是否为条件分支
     */
    static bool isConditionalBranch(Opcode op);

    /**
     * 获取给定条件码的条件分支指令名称
     */
    static std::string getConditionalBranchName(ConditionCode cond);

    /**
     * 获取支持的寻址模式列表
     */
    static std::vector<AddressingMode> getSupportedAddressingModes(Opcode op);

    /**
     * 获取指令的默认操作数数量
     */
    static int getDefaultOperandCount(Opcode op);

    /**
     * 获取形如"B.cond"的完整条件分支指令名称
     */
    static std::string getBranchWithCondName(ConditionCode cond);

private:
    // 操作码名称映射
    static const std::unordered_map<Opcode, std::string> opcodeNames;

    // 条件码名称映射
    static const std::unordered_map<ConditionCode, std::string> conditionCodeNames;
};

} // namespace ARM

#endif // ARM_INSTRUCTION_SET_H
