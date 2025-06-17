#ifndef ARM_ASM_PRINTER_H
#define ARM_ASM_PRINTER_H

#include "mir/MIR.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include <fstream>
#include <iostream>
#include <map>
#include <string>
#include <unordered_map>

// 前向声明
namespace Target {
namespace ARM {
class ARMInstruction;
}
}

namespace ARM
{

/**
 * ARM汇编打印器 - 将ARM特定指令转换为文本格式的汇编代码
 */
class ARMAsmPrinter
{
public:
    // 构造函数
    ARMAsmPrinter(std::ostream &os);
    ARMAsmPrinter(const std::string &filename);
    ~ARMAsmPrinter();

    // 主要打印函数
    void printModule(const MIR::MachineModule *module);
    void printFunction(const MIR::MachineFunction *func);
    void printBasicBlock(const MIR::MachineBasicBlock *block);
    
    // 添加打印机器指令函数声明
    void printMachineInstruction(const MIR::MachineInstruction *inst);

    // ARM特定指令打印
    void printInstruction(const ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &operands, const std::string &comment = "");
    
    // 新增：打印ARMInstruction对象
    void printInstruction(const Target::ARM::ARMInstruction* inst, const std::string &comment = "");

    // 打印带条件码的分支指令
    void printBranchInstruction(
        ARM::Opcode opcode, ARM::ConditionCode condCode, const std::vector<MIR::MachineOperand> &operands, const std::string &comment = "");

private:
    // 输出流
    std::ostream &os;
    std::ofstream fileStream;
    bool          ownStream;

    // 全局信息
    std::map<std::string, std::string> labelMap;
    int                                tempLabelCounter = 0;

    // 缩进控制
    int       indentLevel = 0;
    const int indentSize = 4;

    // 辅助方法

    // 全局数据打印
    void printGlobalData(const MIR::MachineModule *module);

    // 函数序言和尾声
    void printFunctionPrologue(const MIR::MachineFunction *func);
    void printFunctionEpilogue(const MIR::MachineFunction *func);

    // 不同指令类型的格式化
    void printArithmeticInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops);
    void printMemoryInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops);
    void printControlFlowInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops);
    void printFloatInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops);

    // 操作数格式化
    std::string formatOperand(const MIR::MachineOperand &op);
    std::string formatMemoryOperand(const MIR::MachineOperand &base, const MIR::MachineOperand &offset, ARM::AddressingMode mode);

    // 寄存器名称
    std::string getRegisterName(int regNum, bool isFloat = false);

    // 辅助格式化方法
    void        printIndent();
    void        printLabel(const std::string &label);
    void        printComment(const std::string &comment);
    void        printDirective(const std::string &directive);
    std::string generateTempLabel();

    // 指令字符串对齐
    void alignToColumn(int column);
};

} // namespace ARM

#endif // ARM_ASM_PRINTER_H
