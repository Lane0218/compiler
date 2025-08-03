/**
 * @file ARMAsmPrinter.h
 * @brief ARM汇编代码打印器
 * 
 * 本文件定义了ARMAsmPrinter类，负责将ARM指令输出为可读的汇编代码。
 * 作为代码生成的最后一步，它将内存中的ARM数据结构转换为文本格式的汇编代码。
 * 
 * 主要功能包括：
 * - 打印ARM模块、函数、基本块和指令
 * - 处理函数序言和尾声
 * - 格式化指令操作数
 * - 生成全局数据段
 * - 处理标签和注释
 * 
 * 该类支持输出到文件或流，并提供格式控制选项。
 */

#ifndef ARM_ASM_PRINTER_H
#define ARM_ASM_PRINTER_H

#include "ARM.h"
#include <fstream>
#include <ostream>
#include <string>

// 将ARMAsmPrinter移到Target::ARM命名空间
namespace Target {
namespace ARM {

class ARMFunction;
class ARMBasicBlock;
class ARMInstruction;
class ARMOperand;
class ARMModule;
class ARMGlobalVariable;

// ARMAsmPrinter - Generate ARM assembly code
class ARMAsmPrinter
{
private:
    std::ostream &os;
    std::ofstream fileStream;
    bool ownStream;
    
    // Formatting options
    int indentLevel;
    int indentSize;
    int tempLabelCounter;

    
    // Helper methods for formatting output
    void printIndent();
    void printLabel(const std::string &label);
    void printComment(const std::string &comment);
    void printDirective(const std::string &directive);
    void alignToColumn(int column);
    
    // ARM specific methods
    void printARMFunctionPrologue(const ARMFunction *func);
    void printARMFunctionEpilogue(const ARMFunction *func);
    
    // Operand formatting
    std::string formatARMOperand(const ARMOperand &op);
    std::string formatARMMemoryOperand(const ARMOperand &memOp);
    
    // Label generation
    std::string generateTempLabel();
    
    // Global data printing
    void printARMGlobalData(const ARMModule *module);
    
    // Register naming
    std::string getRegisterName(int regNum, bool isFloat = false);

    // 大立即数处理辅助函数
    void printLargeImmediateLoad(int64_t imm, const std::string& destReg);

    // 寄存器保护函数
    void printCalleeSavedPreservation(ARMFunction* func);
    void printCalleeSavedRestoration(ARMFunction* func);
    void printRegisterSave(int physReg, int stackOffset, bool isFloat);
    void printRegisterRestore(int physReg, int stackOffset, bool isFloat);
    bool isValidOffset(int offset);
    
public:
    ARMModule *cur_module;
    ARMFunction *cur_func;
    // Constructors
    ARMAsmPrinter(std::ostream &os);
    ARMAsmPrinter(const std::string &filename);
    ~ARMAsmPrinter();
    
    // Print ARM code
    void printARMModule(ARMModule *module);
    void printARMFunction(ARMFunction *func);
    void printARMBasicBlock(const ARMBasicBlock *block);
    void printARMBasicBlockWithStackCheck(const ARMBasicBlock *block, int stackFrameSize);
    void printARMInstruction(const ARMInstruction *inst);
    void printARMGlobalVariable(const ARMGlobalVariable *globalVar);
    
    // Formatting options
    void setIndentSize(int size) { indentSize = size; }
    void increaseIndent() { indentLevel++; }
    void decreaseIndent() { if (indentLevel > 0) indentLevel--; }
    
    // No copy constructor or assignment
    ARMAsmPrinter(const ARMAsmPrinter&) = delete;
    ARMAsmPrinter& operator=(const ARMAsmPrinter&) = delete;
};

} // namespace ARM
} // namespace Target

#endif // ARM_ASM_PRINTER_H
