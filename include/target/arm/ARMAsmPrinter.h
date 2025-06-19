#ifndef ARM_ASM_PRINTER_H
#define ARM_ASM_PRINTER_H

#include "target/arm/ARM.h"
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
    
public:
    // Constructors
    ARMAsmPrinter(std::ostream &os);
    ARMAsmPrinter(const std::string &filename);
    ~ARMAsmPrinter();
    
    // Print ARM code
    void printARMModule(const ARMModule *module);
    void printARMFunction(const ARMFunction *func);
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
