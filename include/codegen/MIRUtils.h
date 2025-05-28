#ifndef CODEGEN_MIRUTILS_H
#define CODEGEN_MIRUTILS_H

#include "MIR.h"
#include "ir/IR.h"
#include <sstream>
#include <string>
#include <unordered_map>
#include <vector>

// 前向声明
namespace sysy
{
class Type;
class Value;
class Instruction;
class Function;
class BasicBlock;
}

namespace MIR
{

class InstructionMapper
{
public:
    static MachineOpcode mapIRInstructionToMIROpcode(sysy::Value::Kind irKind);
    static bool          isBinaryOperation(sysy::Value::Kind irKind);
    static bool          isUnaryOperation(sysy::Value::Kind irKind);
    static bool          isCompareOperation(sysy::Value::Kind irKind);
    static bool          isTerminatorOperation(sysy::Value::Kind irKind);
};

// ============================================================================
// 类型转换工具
// ============================================================================

class TypeConverter
{
public:
    // IR类型到MIR虚拟寄存器类型转换
    static VRegType convertIRTypeToVRegType(sysy::Type *irType);

    // 获取类型的大小（字节）
    static size_t getTypeSize(VRegType type);
    static size_t getTypeSize(sysy::Type *irType);

    // 获取类型的对齐要求
    static size_t getTypeAlignment(VRegType type);
    static size_t getTypeAlignment(sysy::Type *irType);

    // 类型兼容性检查
    static bool areTypesCompatible(VRegType type1, VRegType type2);
    static bool canImplicitlyCast(VRegType from, VRegType to);

    // 类型名称转换
    static std::string getTypeName(VRegType type);
    static std::string getIRTypeName(sysy::Type *irType);
};

// ============================================================================
// 操作数创建工具
// ============================================================================

class OperandFactory
{
private:
    static int nextTempRegId;

public:
    // 虚拟寄存器创建
    static MachineOperand createVirtualReg(int regId, VRegType type);
    static MachineOperand createTempVirtualReg(VRegType type);

    // 物理寄存器创建
    static MachineOperand createPhysicalReg(int regId, VRegType type);

    // 立即数创建
    static MachineOperand createImmediate(int32_t value);
    static MachineOperand createImmediate(int64_t value);
    static MachineOperand createFloatImmediate(float value);
    static MachineOperand createDoubleImmediate(double value);

    // 内存操作数创建
    static MachineOperand createMemoryOperand(int baseReg, int offset = 0);
    static MachineOperand createStackSlot(int offset);
    static MachineOperand createGlobalAddress(const std::string &name);

    // 标签操作数创建
    static MachineOperand createBlockLabel(MachineBasicBlock *block);
    static MachineOperand createFunctionLabel(const std::string &funcName);

    // 从IR值创建操作数
    static MachineOperand createFromIRValue(sysy::Value *irValue, const std::unordered_map<sysy::Value *, int> &valueToVReg);

    // 重置临时寄存器计数器
    static void resetTempRegCounter()
    {
        nextTempRegId = 0;
    }
};

// ============================================================================
// 指令创建工具
// ============================================================================

class InstructionFactory
{
public:
    // 算术指令创建
    static std::unique_ptr<MachineInstruction> createAdd(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);
    static std::unique_ptr<MachineInstruction> createSub(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);
    static std::unique_ptr<MachineInstruction> createMul(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);
    static std::unique_ptr<MachineInstruction> createDiv(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);

    // 逻辑指令创建
    static std::unique_ptr<MachineInstruction> createAnd(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);
    static std::unique_ptr<MachineInstruction> createOr(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);
    static std::unique_ptr<MachineInstruction> createXor(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2);

    // 数据移动指令创建
    static std::unique_ptr<MachineInstruction> createMove(const MachineOperand &dst, const MachineOperand &src);
    static std::unique_ptr<MachineInstruction> createLoad(const MachineOperand &dst, const MachineOperand &addr);
    static std::unique_ptr<MachineInstruction> createStore(const MachineOperand &src, const MachineOperand &addr);

    // 比较指令创建
    static std::unique_ptr<MachineInstruction> createCompare(const MachineOperand &src1, const MachineOperand &src2);

    // 控制流指令创建
    static std::unique_ptr<MachineInstruction> createJump(MachineBasicBlock *target);
    // 修改无条件分支方法，提供默认参数版本
    static std::unique_ptr<MachineInstruction> createBranch(MachineBasicBlock *target);
    static std::unique_ptr<MachineInstruction> createBranch(MachineBasicBlock *target, MachineOpcode condition);
    static std::unique_ptr<MachineInstruction> createCall(const std::string &funcName, const std::vector<MachineOperand> &args);
    static std::unique_ptr<MachineInstruction> createReturn(const MachineOperand &value);
    static std::unique_ptr<MachineInstruction> createReturn();

    // 类型转换指令创建
    static std::unique_ptr<MachineInstruction> createIntToFloat(const MachineOperand &dst, const MachineOperand &src);
    static std::unique_ptr<MachineInstruction> createFloatToInt(const MachineOperand &dst, const MachineOperand &src);

    // 带注释的指令创建
    static std::unique_ptr<MachineInstruction> createWithComment(
        MachineOpcode opcode, const std::vector<MachineOperand> &operands, const std::string &comment);

    // 条件分支指令创建方法
    static std::unique_ptr<MachineInstruction> createConditionalBranch(
        const MachineOperand &condition, MachineBasicBlock *trueBlock, MachineBasicBlock *falseBlock);
};

// ============================================================================
// 调试输出工具
// ============================================================================

class DebugPrinter
{
public:
    // MIR结构调试输出
    static void printModule(const MachineModule *module, bool verbose = false);
    static void printFunction(const MachineFunction *function, bool verbose = false);
    static void printBasicBlock(const MachineBasicBlock *block, bool verbose = false);
    static void printInstruction(const MachineInstruction *instruction, bool verbose = false);
    static void printOperand(const MachineOperand &operand, bool verbose = false);

    // 统计信息输出
    static void printModuleStatistics(const MachineModule *module);
    static void printFunctionStatistics(const MachineFunction *function);

    // 虚拟寄存器使用情况
    static void printVirtualRegisterUsage(const MachineFunction *function);

    // 控制流图输出
    static void printControlFlowGraph(const MachineFunction *function);

    // DOT格式输出（用于图形化显示）
    static std::string generateDotGraph(const MachineFunction *function);

    // 格式化输出
    static std::string formatInstruction(const MachineInstruction *instruction, int indentLevel = 0);
    static std::string formatOperand(const MachineOperand &operand);
    static std::string formatBasicBlock(const MachineBasicBlock *block, int indentLevel = 0);
};

// ============================================================================
// 验证工具
// ============================================================================

class MIRValidator
{
public:
    // 验证MIR结构的正确性
    static bool validateModule(const MachineModule *module, std::vector<std::string> &errors);
    static bool validateFunction(const MachineFunction *function, std::vector<std::string> &errors);
    static bool validateBasicBlock(const MachineBasicBlock *block, std::vector<std::string> &errors);
    static bool validateInstruction(const MachineInstruction *instruction, std::vector<std::string> &errors);

    // 验证操作数
    static bool validateOperand(const MachineOperand &operand, std::vector<std::string> &errors);

    // 验证控制流
    static bool validateControlFlow(const MachineFunction *function, std::vector<std::string> &errors);

    // 验证虚拟寄存器使用
    static bool validateVirtualRegisterUsage(const MachineFunction *function, std::vector<std::string> &errors);

    // 验证类型一致性
    static bool validateTypeConsistency(const MachineFunction *function, std::vector<std::string> &errors);
};

// ============================================================================
// 常量定义
// ============================================================================

namespace Constants
{
    // 类型大小常量
    constexpr size_t INT_SIZE = 4;
    constexpr size_t FLOAT_SIZE = 4;
    constexpr size_t POINTER_SIZE = 4; // 假设32位架构

    // 对齐常量
    constexpr size_t INT_ALIGNMENT = 4;
    constexpr size_t FLOAT_ALIGNMENT = 4;
    constexpr size_t POINTER_ALIGNMENT = 4;

    // 虚拟寄存器范围
    constexpr int MIN_VIRTUAL_REG = 0;
    constexpr int MAX_VIRTUAL_REG = 65535;

    // 物理寄存器范围（ARM）
    constexpr int MIN_PHYSICAL_REG = 0;
    constexpr int MAX_PHYSICAL_REG = 15;
}

// ============================================================================
// 工具函数
// ============================================================================

// 字符串工具
std::string              escapeString(const std::string &str);
std::string              unescapeString(const std::string &str);
std::vector<std::string> splitString(const std::string &str, char delimiter);
std::string              joinStrings(const std::vector<std::string> &strings, const std::string &separator);

// 数值工具
bool    isValidImmediate(int64_t value, int bitWidth);
bool    isPowerOfTwo(int64_t value);
int64_t alignTo(int64_t value, int64_t alignment);

// 哈希工具
size_t hashOperand(const MachineOperand &operand);
size_t hashInstruction(const MachineInstruction *instruction);

} // namespace MIR

#endif // CODEGEN_MIRUTILS_H
