/**
 * @file ARMAsmPrinter.cpp
 * @brief ARM汇编代码打印器实现
 * 
 * 本文件实现了ARMAsmPrinter.h中定义的ARM汇编代码打印器。
 * 作为代码生成的最后阶段，它将内存中的ARM指令和数据结构转换为可读的汇编代码文本。
 * 
 * 主要功能包括：
 * - 输出ARM模块、函数、基本块、指令的汇编表示
 * - 生成适当的函数序言和尾声
 * - 格式化指令操作数为汇编语法
 * - 处理全局数据、标签和注释
 * - 确保生成的汇编代码符合ARM规范
 * 
 * 该实现可以输出到文件或流，并支持格式控制。
 */
#include "ARMAsmPrinter.h"
#include "ARM.h"             // 包含ARM基础设施
#include "ARMInstruction.h"  // 包含ARMInstruction和ARMOperand定义
#include "ARMRegisterInfo.h" // 包含寄存器信息
#include "IR.h"                     // 确保基础IR类型可用
#include "MIR.h"                   // 确保MIR类型可用
#include "Debug.h"
#include "VirtualRegister.h"        // 包含虚拟寄存器管理器
#include <iomanip>
#include <algorithm>  // 用于 std::transform

namespace Target {
namespace ARM {

// 构造函数
ARMAsmPrinter::ARMAsmPrinter(std::ostream &os) : os(os), ownStream(false), indentLevel(0), indentSize(4), tempLabelCounter(0)
{
}

ARMAsmPrinter::ARMAsmPrinter(const std::string &filename) : os(fileStream), ownStream(true), indentLevel(0), indentSize(4), tempLabelCounter(0)
{
    fileStream.open(filename);
    if (!fileStream.is_open())
    {
        throw std::runtime_error("Failed to open file: " + filename);
    }
}

ARMAsmPrinter::~ARMAsmPrinter()
{
    if (ownStream && fileStream.is_open())
    {
        fileStream.close();
    }
}

// ARM模块打印
void ARMAsmPrinter::printARMModule(ARMModule *module)
{
    if (!module)
    {
        return;
    }
    cur_module=module;
    os << "// Module: " << module->getName() << "\n\n";
    
    // 打印全局数据部分
    Utils::Debug::debug("生成全局数据段");
    printARMGlobalData(module);
    
    // 打印每个函数
    const auto &functions = module->getFunctions();
    Utils::Debug::info("总共有 " + std::to_string(functions.size()) + " 个函数需要生成");
    
    for (const auto &func : functions)
    {
        if (!func->getExternal())
        {
            Utils::Debug::debug("生成函数: " + func->getName());
            printARMFunction(func.get());
        }
        else
        {
            Utils::Debug::debug("跳过外部函数: " + func->getName());
            os << ".extern " << func->getName() << "\n";
        }
    }
    
    Utils::Debug::info("ARM汇编生成完成");
}

// ARM函数打印
void ARMAsmPrinter::printARMFunction(ARMFunction *func)
{
    cur_func=func;
    if (!func) {
        return;
    }
    
    // 如果是外部函数，只需声明
    if (func->getExternal()) {
        Utils::Debug::verbose("生成外部函数声明: " + func->getName());
        os << ".extern " << func->getName() << "\n";
        return;
    }

    os << ".global " << func->getName() << "\n";
    os << func->getName() << ":\n";
    
    // 打印函数序言
    Utils::Debug::verbose("生成函数序言");
    printARMFunctionPrologue(func);
    
    // 打印每个基本块
    const auto &blocks = func->getBasicBlocks();
    Utils::Debug::verbose("函数 " + func->getName() + " 包含 " + std::to_string(blocks.size()) + " 个基本块");
    
    // 检查函数是否有尾部的返回指令
    bool hasReturnInst = false;
    const ARMBasicBlock* lastBlock = nullptr;
    
    if (!blocks.empty()) {
        lastBlock = blocks.back().get();
        if (lastBlock && !lastBlock->getInstructions().empty()) {
            const auto& lastInst = lastBlock->getInstructions().back();
            if (lastInst && lastInst->getType() == ::ARM::Opcode::RET) {
                hasReturnInst = true;
            }
        }
    }
    
    // 打印所有基本块，除了最后一个（如果有返回指令）
    for (size_t i = 0; i < blocks.size() - (hasReturnInst ? 1 : 0); ++i) {
        const auto &block = blocks[i];
        Utils::Debug::verbose("生成基本块: " + block->getName());
        
        // 检查基本块内的栈指针操作，避免与函数序言重复
        if (i == 0) {
            // 处理第一个基本块：检查并跳过重复的栈指针操作
            printARMBasicBlockWithStackCheck(block.get(), func->getStackFrameSize());
        } else {
            // 正常打印其他基本块
            printARMBasicBlock(block.get());
        }
    }
    
    // 如果最后一个基本块有返回指令，特殊处理
    if (hasReturnInst && lastBlock) {
        Utils::Debug::verbose("生成带返回指令的最后基本块: " + lastBlock->getName());
        
        // 打印基本块标签
        std::string whole_label=lastBlock->getName();
        printLabel(whole_label);
        
        // 打印最后一个基本块中除了返回指令外的所有指令
        indentLevel++;
        const auto& instructions = lastBlock->getInstructions();
        for (size_t i = 0; i < instructions.size() - 1; ++i) {
            if (instructions[i]) {
                printARMInstruction(instructions[i].get());
            }
        }
        
        // 打印函数尾声
        Utils::Debug::verbose("生成函数尾声 (最后一个基本块)");
        printARMFunctionEpilogue(func);
        
        // 最后打印返回指令
        if (!instructions.empty()) {
            printARMInstruction(instructions.back().get());
        }
        
        indentLevel--;
    } else {
        // 如果没有显式的返回指令，先打印函数尾声，然后添加一个ret指令
        Utils::Debug::verbose("生成函数尾声");
        printARMFunctionEpilogue(func);
        
        // 添加返回指令
        printIndent();
        os << "ret\n";
    }
    
    // 打印函数大小指示符
    os << ".size " << func->getName() << ", .-" << func->getName() << "\n";
    
    Utils::Debug::verbose("函数 " + func->getName() + " 生成完成");
}

// 打印基本块但避免栈指针重复操作
void ARMAsmPrinter::printARMBasicBlockWithStackCheck(const ARMBasicBlock *block, int stackFrameSize)
{
    if (!block)
    {
        return;
    }
    
    // 打印基本块标签
    std::string whole_label=block->getParent()->getName()+"_"+block->getName();
    printLabel(whole_label);
    
    // 打印每条指令，跳过重复的栈操作
    indentLevel++;
    
    Utils::Debug::verbose("基本块 " + block->getName() + " 包含 " + 
                     std::to_string(block->getInstructionCount()) + " 条指令");
    
    // 遍历基本块中的所有ARM指令
    const auto& instructions = block->getInstructions();
    for (const auto& armInst : instructions)
    {
        if (!armInst) continue;
        
        // 检查是否为栈指针调整指令，并且与函数序言重复
        bool skipInstruction = false;
        
        // 检查SUB sp, sp, #N指令
        if (armInst->getType() == ::ARM::Opcode::SUB && 
            armInst->getNumOperands() >= 3 && 
            armInst->getOperand(0).isRegister() && 
            armInst->getOperand(0).getValue() == static_cast<int>(::ARM::Register::SP) &&
            armInst->getOperand(1).isRegister() && 
            armInst->getOperand(1).getValue() == static_cast<int>(::ARM::Register::SP) &&
            armInst->getOperand(2).isImmediate() &&
            armInst->getOperand(2).getValue() == stackFrameSize)
        {
            // 这是一个重复的栈帧调整，跳过它
            skipInstruction = true;
            Utils::Debug::verbose("跳过重复的栈指针调整指令");
        }
        
        if (!skipInstruction)
        {
            // 检查是否为RET指令，如果是则先生成函数尾声
            if (armInst->getType() == ::ARM::Opcode::RET) {
                Utils::Debug::info("在基本块 " + block->getName() + " 中发现RET指令，生成函数尾声");
                printARMFunctionEpilogue(block->getParent());
            }
            
            printARMInstruction(armInst.get());
        }
    }
    
    indentLevel--;
    
    Utils::Debug::verbose("基本块 " + block->getName() + " 生成完成");
}

// ARM基本块打印
void ARMAsmPrinter::printARMBasicBlock(const ARMBasicBlock *block)
{
    if (!block)
    {
        return;
    }
    
    // 打印基本块标签
    std::string whole_label=block->getName();
    printLabel(whole_label);
    
    // 打印每条指令
    indentLevel++;
    
    Utils::Debug::verbose("基本块 " + block->getName() + " 包含 " + 
                     std::to_string(block->getInstructionCount()) + " 条指令");
    
    // 遍历基本块中的所有ARM指令
    const auto& instructions = block->getInstructions();
    for (size_t i = 0; i < instructions.size(); ++i)
    {
        const auto& armInst = instructions[i];
        if (!armInst) continue;
        
        // 检查是否为RET指令，如果是则先生成函数尾声
        if (armInst->getType() == ::ARM::Opcode::RET) {
            Utils::Debug::info("在基本块 " + block->getName() + " 中发现RET指令，生成函数尾声");
            printARMFunctionEpilogue(block->getParent());
        }
        
        // 打印当前指令
        printARMInstruction(armInst.get());
    }
    
    indentLevel--;
    
    Utils::Debug::verbose("基本块 " + block->getName() + " 生成完成");
}

// ARM指令打印
void ARMAsmPrinter::printARMInstruction(const ARMInstruction *inst)
{
    if (!inst) {
        return;
    }
    
    printIndent();
    
    // 打印指令的字符串表示
    os << inst->toStringR(cur_module,cur_func) << "\n";
}
// ARMv8 64位全局变量打印
void ARMAsmPrinter::printARMGlobalVariable(const ARMGlobalVariable *globalVar) {
    if (!globalVar) return;

    // 判断是否有初值
    const auto &data = globalVar->getInitialData();
    bool hasInit = !data.empty();
    bool isConst = globalVar->getConstant();

    // 有初值用 .data，无初值用 .bss，常量用 .rodata
    if (isConst) {
        os << ".section .rodata\n";
    } 
    else if (hasInit) {
        os << ".section .data\n";
    } else {
        os << ".section .bss\n";
    }

    // 添加全局声明
    os << ".global " << globalVar->getName() << "\n";
    // 对齐数据
    os << ".align 2\n";
    // 符号名 - 确保标签和指令在同一行
    os << globalVar->getName() << ": ";

    // 数据内容
    if (hasInit) {
        // 按4字节输出 .word
        size_t n = data.size() / 4;
        for (size_t i = 0; i < n; ++i) {
            uint32_t val = 0;
            for (size_t j = 0; j < 4; ++j) {
                val |= (static_cast<uint32_t>(data[i*4+j]) << (j*8));
            }
            if (i == 0) {
                os << ".word\t" << val << "\n";
            } else {
                os << "\t.word\t" << val << "\n";
            }
        }
        // 剩余不足4字节的用 .byte
        size_t rem = data.size() % 4;
        if (rem) {
            if (n == 0) {
                os << ".byte\t";
            } else {
                os << "\t.byte\t";
            }
            for (size_t j = 0; j < rem; ++j) {
                os << static_cast<int>(data[n*4+j]);
                if (j < rem-1) os << ", ";
            }
            os << "\n";
        }
    } else if (globalVar->getSize() > 0) {
        // 未初始化变量使用.space而不是.word 0
        os << ".space\t" << globalVar->getSize() << "\n";
    }

    // 不再使用.type和.size指令，它们在某些版本的GNU汇编器中可能不兼容
    
    // 添加.text段落声明
    os << ".section .text\n";
}

// 打印全局数据部分 - 改进版本
void ARMAsmPrinter::printARMGlobalData(const ARMModule *module) {
    if (!module || module->getGlobalVariableCount() == 0) {
        return;
    }
    
    // 明确指定ARM架构，只需在模块开头指定一次
    os << ".arch armv8-a\n\n";

    for (size_t i = 0; i < module->getGlobalVariableCount(); ++i) {
        const auto& globalVar = module->getGlobalVariables()[i];
        printARMGlobalVariable(globalVar.get());
    }
}


// ARM函数序言
void ARMAsmPrinter::printARMFunctionPrologue(const ARMFunction *func)
{
    // 打印函数序言注释
    printIndent();
    os << "// 函数序言\n";

    // 计算需要保存的callee-saved寄存器数量
    const auto& usedCalleeSaved = func->usedCalleesaved;
    int calleeSavedCount = usedCalleeSaved.size();

    // 计算总的栈帧大小：基础16字节 + callee-saved寄存器空间
    int calleeSavedSpace = ((calleeSavedCount + 1) / 2) * 16; // 每对寄存器16字节，向上取整

    // 不再为caller-saved寄存器分配额外的保护空间，因为addCallerSaved_and_adjustLocalVariable
    // 已经处理了函数调用时的寄存器保存和恢复，而insertCallerSavedPreservationCode
    // 处理跨函数调用存活的寄存器保护（使用自己的栈槽分配）
    int callerSavedProtectionSpace = 0;

    int totalStackSize = 16 + calleeSavedSpace + callerSavedProtectionSpace;

    // 保存帧指针和链接寄存器，同时分配足够的栈空间
    // 处理大立即数：ARM64 STP指令立即数范围是-512到504（8字节对齐）
    printIndent();
    if (totalStackSize <= 504) {
        // 立即数在范围内，直接使用一条STP指令
        os << "stp x29, x30, [sp, #-" << totalStackSize << "]!\n";
    } else {
        // 立即数超出范围，需要分解为多条指令
        // 1. 先调整栈指针
        os << "mov x16, #" << totalStackSize << "\n";
        printIndent();
        os << "sub sp, sp, x16\n";
        printIndent();
        // 2. 再保存寄存器到栈顶
        os << "stp x29, x30, [sp]\n";
    }

    // 设置帧指针
    printIndent();
    os << "mov x29, sp\n";

    // 保存使用的callee-saved寄存器
    if (!usedCalleeSaved.empty()) {
        printIndent();
        os << "// 保存被调用者保存的寄存器\n";

        // 分离整数和浮点寄存器
        std::vector<ARM::Register> intRegsToSave;
        std::vector<ARM::Register> fpRegsToSave;

        for (ARM::Register reg : usedCalleeSaved) {
            if (::ARM::RegisterInfo::getType(reg) == ::ARM::RegisterType::GPR) {
                intRegsToSave.push_back(reg);
            } else if (::ARM::RegisterInfo::getType(reg) == ::ARM::RegisterType::FPR) {
                fpRegsToSave.push_back(reg);
            }
        }

        std::sort(intRegsToSave.begin(), intRegsToSave.end());
        std::sort(fpRegsToSave.begin(), fpRegsToSave.end());

        int offset = 16; // 从x29, x30之后开始

        // 保存整数寄存器
        for (size_t i = 0; i < intRegsToSave.size(); i += 2) {
            printIndent();
            if (i + 1 < intRegsToSave.size()) {
                // 成对保存
                os << "stp x" << static_cast<int>(intRegsToSave[i])
                   << ", x" << static_cast<int>(intRegsToSave[i + 1])
                   << ", [sp, #" << offset << "]\n";
            } else {
                // 单个保存
                os << "str x" << static_cast<int>(intRegsToSave[i])
                   << ", [sp, #" << offset << "]\n";
            }
            offset += 16;
        }

        // 保存浮点寄存器
        for (size_t i = 0; i < fpRegsToSave.size(); i += 2) {
            printIndent();
            if (i + 1 < fpRegsToSave.size()) {
                // 成对保存浮点寄存器
                int reg1 = static_cast<int>(fpRegsToSave[i]) - static_cast<int>(ARM::Register::V0);
                int reg2 = static_cast<int>(fpRegsToSave[i + 1]) - static_cast<int>(ARM::Register::V0);
                os << "stp d" << reg1 << ", d" << reg2
                   << ", [sp, #" << offset << "]\n";
            } else {
                // 单个保存浮点寄存器
                int reg = static_cast<int>(fpRegsToSave[i]) - static_cast<int>(ARM::Register::V0);
                os << "str d" << reg << ", [sp, #" << offset << "]\n";
            }
            offset += 16;
        }
    }

    // 如果有额外的栈帧大小，分配栈空间
    int additionalStackSize = func->getStackFrameSize();
    if (additionalStackSize > 0) {
        // 确保栈对齐到16字节 - ARM64 ABI要求
        if (additionalStackSize % 16 != 0) {
            additionalStackSize = (additionalStackSize + 15) & ~15;
        }

        // 处理大立即数：ARM64 SUB指令立即数范围是0-4095
        if (additionalStackSize <= 4095) {
            // 立即数在范围内，直接使用一条SUB指令
            printIndent();
            os << "sub sp, sp, #" << additionalStackSize << "\n";
        } else {
            // 立即数超出范围，需要分解为多条指令
            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
            // 在函数序言阶段使用x16是安全的，因为此时还没有执行用户代码
            printIndent();
            os << "mov x16, #" << (additionalStackSize & 0xFFFF) << "\n";

            if (additionalStackSize > 0xFFFF) {
                // 如果超过16位，需要使用MOVK指令设置高位
                printIndent();
                os << "movk x16, #" << ((additionalStackSize >> 16) & 0xFFFF) << ", lsl #16\n";
            }

            // 使用寄存器进行栈指针调整
            printIndent();
            os << "sub sp, sp, x16\n";
        }
    }
}

// ARM函数尾声
void ARMAsmPrinter::printARMFunctionEpilogue(const ARMFunction *func)
{
    // 打印函数尾声注释
    printIndent();
    os << "// 函数尾声\n";

    // 如果有额外的栈帧大小，释放栈空间
    int additionalStackSize = func->getStackFrameSize();
    if (additionalStackSize > 0) {
        // 确保栈对齐到16字节 - ARM64 ABI要求
        if (additionalStackSize % 16 != 0) {
            additionalStackSize = (additionalStackSize + 15) & ~15;
        }

        // 处理大立即数：ARM64 ADD指令立即数范围是0-4095
        if (additionalStackSize <= 4095) {
            // 立即数在范围内，直接使用一条ADD指令
            printIndent();
            os << "add sp, sp, #" << additionalStackSize << "\n";
        } else {
            // 立即数超出范围，需要分解为多条指令
            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
            // 在函数尾声阶段使用x16是安全的，因为此时用户代码已经执行完毕
            printIndent();
            os << "mov x16, #" << (additionalStackSize & 0xFFFF) << "\n";

            if (additionalStackSize > 0xFFFF) {
                // 如果超过16位，需要使用MOVK指令设置高位
                printIndent();
                os << "movk x16, #" << ((additionalStackSize >> 16) & 0xFFFF) << ", lsl #16\n";
            }

            // 使用寄存器进行栈指针调整
            printIndent();
            os << "add sp, sp, x16\n";
        }
    }

    // 恢复使用的callee-saved寄存器
    const auto& usedCalleeSaved = func->usedCalleesaved;
    if (!usedCalleeSaved.empty()) {
        printIndent();
        os << "// 恢复被调用者保存的寄存器\n";

        // 分离整数和浮点寄存器
        std::vector<ARM::Register> intRegsToRestore;
        std::vector<ARM::Register> fpRegsToRestore;

        for (ARM::Register reg : usedCalleeSaved) {
            if (::ARM::RegisterInfo::getType(reg) == ::ARM::RegisterType::GPR) {
                intRegsToRestore.push_back(reg);
            } else if (::ARM::RegisterInfo::getType(reg) == ::ARM::RegisterType::FPR) {
                fpRegsToRestore.push_back(reg);
            }
        }

        std::sort(intRegsToRestore.begin(), intRegsToRestore.end());
        std::sort(fpRegsToRestore.begin(), fpRegsToRestore.end());

        int offset = 16; // 从x29, x30之后开始

        // 恢复整数寄存器
        for (size_t i = 0; i < intRegsToRestore.size(); i += 2) {
            printIndent();
            if (i + 1 < intRegsToRestore.size()) {
                // 成对恢复
                os << "ldp x" << static_cast<int>(intRegsToRestore[i])
                   << ", x" << static_cast<int>(intRegsToRestore[i + 1])
                   << ", [sp, #" << offset << "]\n";
            } else {
                // 单个恢复
                os << "ldr x" << static_cast<int>(intRegsToRestore[i])
                   << ", [sp, #" << offset << "]\n";
            }
            offset += 16;
        }

        // 恢复浮点寄存器
        for (size_t i = 0; i < fpRegsToRestore.size(); i += 2) {
            printIndent();
            if (i + 1 < fpRegsToRestore.size()) {
                // 成对恢复浮点寄存器
                int reg1 = static_cast<int>(fpRegsToRestore[i]) - static_cast<int>(ARM::Register::V0);
                int reg2 = static_cast<int>(fpRegsToRestore[i + 1]) - static_cast<int>(ARM::Register::V0);
                os << "ldp d" << reg1 << ", d" << reg2
                   << ", [sp, #" << offset << "]\n";
            } else {
                // 单个恢复浮点寄存器
                int reg = static_cast<int>(fpRegsToRestore[i]) - static_cast<int>(ARM::Register::V0);
                os << "ldr d" << reg << ", [sp, #" << offset << "]\n";
            }
            offset += 16;
        }
    }

    // 计算总的栈帧大小并恢复帧指针和链接寄存器
    int calleeSavedCount = usedCalleeSaved.size();
    int calleeSavedSpace = ((calleeSavedCount + 1) / 2) * 16;

    // 必须与序言中的计算保持一致，不再为caller-saved寄存器分配额外的保护空间
    int callerSavedProtectionSpace = 0;
    int totalStackSize = 16 + calleeSavedSpace + callerSavedProtectionSpace;

    // 恢复帧指针和链接寄存器，同时释放栈空间
    // 处理大立即数：ARM64 LDP指令立即数范围是-512到504（8字节对齐）
    printIndent();
    if (totalStackSize <= 504) {
        // 立即数在范围内，直接使用一条LDP指令
        os << "ldp x29, x30, [sp], #" << totalStackSize << "\n";
    } else {
        // 立即数超出范围，需要分解为多条指令
        // 1. 先恢复寄存器
        os << "ldp x29, x30, [sp]\n";
        printIndent();
        // 2. 再调整栈指针
        os << "mov x16, #" << totalStackSize << "\n";
        printIndent();
        os << "add sp, sp, x16\n";
    }

    // 注意：不再在这里添加ret指令，它会在返回指令的位置单独处理
}

// 格式化ARM操作数
std::string ARMAsmPrinter::formatARMOperand(const ARMOperand &op)
{
    // 使用正确的字符串化方法，传入当前模块和函数上下文
    return op.toStringR(cur_module, cur_func);
}

// 格式化ARM内存操作数
std::string ARMAsmPrinter::formatARMMemoryOperand(const ARMOperand &memOp)
{
    // 确保这是一个内存操作数
    if (!memOp.isMemory()) {
        return "INVALID_MEMORY_OPERAND";
    }

    // 使用正确的字符串化方法
    return memOp.toStringR(cur_module, cur_func);
}

// 寄存器名称
std::string ARMAsmPrinter::getRegisterName(int regNum, bool isFloat)
{
    // 如果是虚拟寄存器，直接输出而不警告
    ::ARM::Register reg = static_cast<::ARM::Register>(regNum);
    
    if (isFloat)
    {
        // 浮点寄存器，使用s前缀
        if (reg >= ::ARM::Register::V0 && reg <= ::ARM::Register::V31) {
            // 从V0-V31转换为s0-s31
            int index = static_cast<int>(reg) - static_cast<int>(::ARM::Register::V0);
            return "s" + std::to_string(index);
        }
        return "s" + std::to_string(regNum);
    }
    else
    {
        // 整数寄存器
        return ::ARM::RegisterInfo::getName(reg);
    }
}

// 辅助格式化方法
void ARMAsmPrinter::printIndent()
{
    for (int i = 0; i < indentLevel * indentSize; ++i)
    {
        os << " ";
    }
}

void ARMAsmPrinter::printLabel(const std::string &label)
{
    os << label << ":\n";
}

void ARMAsmPrinter::printComment(const std::string &comment)
{
    os << "// " << comment << "\n";
}

void ARMAsmPrinter::printDirective(const std::string &directive)
{
    printIndent();
    os << directive << "\n";
}

std::string ARMAsmPrinter::generateTempLabel()
{
    return ".L" + std::to_string(tempLabelCounter++);
}

// 指令字符串对齐
void ARMAsmPrinter::alignToColumn(int column)
{
    int currentColumn = 0;
    // 计算当前列位置
    // 简化处理，假设每个缩进是indentSize个空格
    currentColumn = indentLevel * indentSize;
    
    // 如果当前列已经超过目标列，至少添加一个空格
    if (currentColumn >= column)
    {
        os << " ";
    }
    else
    {
        // 添加空格直到达到目标列
        for (int i = currentColumn; i < column; ++i)
        {
            os << " ";
        }
    }
}

} // namespace ARM
} // namespace Target
