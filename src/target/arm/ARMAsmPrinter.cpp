#include "target/arm/ARMAsmPrinter.h"
#include "target/arm/ARMInstruction.h"
#include "utils/Debug.h"
#include <iomanip>
#include <algorithm>  // 添加 algorithm 头文件，用于 std::transform

namespace ARM
{

// 构造函数
ARMAsmPrinter::ARMAsmPrinter(std::ostream &os) : os(os), ownStream(false)
{
}

ARMAsmPrinter::ARMAsmPrinter(const std::string &filename) : os(fileStream), ownStream(true)
{
    fileStream.open(filename);
    if (!fileStream)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::ASM_PRINT, "Could not open output file: " + filename);
        throw std::runtime_error("Failed to open output file");
    }
}

ARMAsmPrinter::~ARMAsmPrinter()
{
    if (ownStream && fileStream.is_open())
    {
        fileStream.close();
    }
}

// 主要打印函数
void ARMAsmPrinter::printModule(const MIR::MachineModule *module)
{
    DEBUG_INFO_CAT(Utils::DebugCategory::ASM_PRINT, "开始生成ARM汇编: " + module->getName());
    
    // 打印汇编头部
    os << "// Generated ARM Assembly for: " << module->getName() << "\n\n";
    
    // 打印全局数据部分
    DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, "生成全局数据段");
    printGlobalData(module);
    
    // 打印每个函数
    // 使用MachineModule提供的const方法访问函数列表
    const auto &functions = module->getFunctions();
    DEBUG_INFO_CAT(Utils::DebugCategory::ASM_PRINT, "总共有 " + std::to_string(functions.size()) + " 个函数需要生成");
    
    for (const auto &func : functions)
    {
        if (!func->getExternal())
        {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, "生成函数: " + func->getName());
            printFunction(func.get());
        }
        else
        {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, "跳过外部函数: " + func->getName());
        }
    }
    
    DEBUG_INFO_CAT(Utils::DebugCategory::ASM_PRINT, "ARM汇编生成完成");
}

void ARMAsmPrinter::printFunction(const MIR::MachineFunction *func)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "开始生成函数: " + func->getName());
    
    os << "\n";
    os << ".global " << func->getName() << "\n";
    os << ".type " << func->getName() << ", %function\n";
    os << func->getName() << ":\n";
    
    // 打印函数序言
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "生成函数序言");
    printFunctionPrologue(func);
    
    // 打印每个基本块
    // 使用MachineFunction提供的const方法访问基本块列表
    const auto &blocks = func->getBasicBlocks();
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, 
                     "函数 " + func->getName() + " 包含 " + std::to_string(blocks.size()) + " 个基本块");
    
    for (const auto &block : blocks)
    {
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "生成基本块: " + block->getName());
        printBasicBlock(block.get());
    }
    
    // 打印函数尾声
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "生成函数尾声");
    printFunctionEpilogue(func);
    
    // 打印函数大小指示符，但只打印一次
    os << ".size " << func->getName() << ", .-" << func->getName() << "\n";
    
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "函数 " + func->getName() + " 生成完成");
}

void ARMAsmPrinter::printBasicBlock(const MIR::MachineBasicBlock *block)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "开始生成基本块: " + block->getName());
    
    // 打印基本块标签
    os << "." << block->getName() << ":\n";
    
    // 打印每条指令
    indentLevel++;
    
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, 
                     "基本块 " + block->getName() + " 包含 " + 
                     std::to_string(block->getInstructionCount()) + " 条指令");
    
    // 遍历基本块中的每条MIR指令
    const auto& instructions = block->getInstructions();
    for (const auto& mirInst : instructions)
    {
        // 将MIR指令转换为ARM指令
        auto armInstrs = Target::ARM::ARMInstruction::fromMIR(mirInst.get());
        
        if (armInstrs.empty()) {
            // 如果转换失败，直接打印MIR指令作为注释
            printIndent();
            os << "// 未实现的MIR指令: " << mirInst->toString() << "\n";
        } else {
            // 打印每条转换后的ARM指令
            for (const auto& armInst : armInstrs)
            {
                // 使用指令的字符串表示作为注释
                std::string comment = "MIR: " + mirInst->toString();
                printInstruction(armInst.get(), comment);
            }
        }
    }
    
    indentLevel--;
    
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "基本块 " + block->getName() + " 生成完成");
}

// 新增：打印ARMInstruction对象
void ARMAsmPrinter::printInstruction(const Target::ARM::ARMInstruction* inst, const std::string &comment)
{
    printIndent();
    
    // 获取指令类型和条件码
    auto type = inst->getType();
    auto condition = inst->getCondition();
    
    Utils::Debug::verbose("打印指令: 类型=" + std::to_string(static_cast<int>(type)) + 
                       ", 操作数数量=" + std::to_string(inst->getNumOperands()));
    
    // 打印每个操作数的调试信息
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        const auto& op = inst->getOperand(i);
        Utils::Debug::verbose("  操作数[" + std::to_string(i) + "]: " + op.toString() + 
                           ", 类型=" + std::to_string(static_cast<int>(op.getType())) + 
                           ", 值=" + std::to_string(op.getValue()));
    }
    
    // 根据指令类型打印
    switch (type) {
        case Target::ARM::ARMInstrType::ADD:
        case Target::ARM::ARMInstrType::SUB:
        case Target::ARM::ARMInstrType::MUL:
        case Target::ARM::ARMInstrType::SDIV: {
            // 打印算术指令：add dst, src1, src2 (小写指令名)
            std::string opName = ::ARM::InstructionSet::getOpcodeName(static_cast<::ARM::Opcode>(type));
            // 转换为小写
            std::transform(opName.begin(), opName.end(), opName.begin(), ::tolower);
            os << opName << " ";
            
            // 打印三个操作数
            if (inst->getNumOperands() >= 3) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString() << ", ";
                os << inst->getOperand(2).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("算术指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点算术指令
        case Target::ARM::ARMInstrType::FADD:
        case Target::ARM::ARMInstrType::FSUB:
        case Target::ARM::ARMInstrType::FMUL:
        case Target::ARM::ARMInstrType::FDIV: {
            // 打印浮点算术指令：fadd dst, src1, src2 (小写指令名)
            std::string opName = ::ARM::InstructionSet::getOpcodeName(static_cast<::ARM::Opcode>(type));
            // 转换为小写
            std::transform(opName.begin(), opName.end(), opName.begin(), ::tolower);
            os << opName << " ";
            
            // 打印三个操作数
            if (inst->getNumOperands() >= 3) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString() << ", ";
                os << inst->getOperand(2).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("浮点算术指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点比较指令
        case Target::ARM::ARMInstrType::FCMP: {
            // 打印FCMP指令：fcmp src1, src2 (小写指令名)
            os << "fcmp ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FCMP指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点移动指令
        case Target::ARM::ARMInstrType::FMOV: {
            // 打印FMOV指令：fmov dst, src (小写指令名)
            os << "fmov ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FMOV指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点绝对值指令
        case Target::ARM::ARMInstrType::FABS: {
            // 打印FABS指令：fabs dst, src (小写指令名)
            os << "fabs ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FABS指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点取负指令
        case Target::ARM::ARMInstrType::FNEG: {
            // 打印FNEG指令：fneg dst, src (小写指令名)
            os << "fneg ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FNEG指令操作数不足");
            }
            break;
        }
        
        // 新增：整数转浮点指令
        case Target::ARM::ARMInstrType::FCVT: {
            // 打印FCVT指令：scvtf dst, src (小写指令名)
            os << "scvtf ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FCVT指令操作数不足");
            }
            break;
        }
        
        // 新增：浮点转整数指令
        case Target::ARM::ARMInstrType::FCVTZS: {
            // 打印FCVTZS指令：fcvtzs dst, src (小写指令名)
            os << "fcvtzs ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("FCVTZS指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::MOV: {
            // 打印MOV指令：mov dst, src (小写指令名)
            os << "mov ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("MOV指令操作数不足");
            }
            break;
        }
        
        // 添加MOVZ指令处理
        case Target::ARM::ARMInstrType::MOVZ: {
            // 打印MOVZ指令：movz dst, #imm {, lsl #shift} (小写指令名)
            os << "movz ";
            
            // 打印操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
                
                // 如果有第三个操作数，它是移位量
                if (inst->getNumOperands() >= 3) {
                    os << ", lsl #" << inst->getOperand(2).getValue();
                    Utils::Debug::info("MOVZ指令包含移位: LSL #" + std::to_string(inst->getOperand(2).getValue()));
                }
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("MOVZ指令操作数不足");
            }
            break;
        }
        
        // 添加MOVK指令处理
        case Target::ARM::ARMInstrType::MOVK: {
            // 打印MOVK指令：movk dst, #imm {, lsl #shift} (小写指令名)
            os << "movk ";
            
            // 打印操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
                
                // 如果有第三个操作数，它是移位量
                if (inst->getNumOperands() >= 3) {
                    os << ", lsl #" << inst->getOperand(2).getValue();
                    Utils::Debug::info("MOVK指令包含移位: LSL #" + std::to_string(inst->getOperand(2).getValue()));
                }
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("MOVK指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::LDR: {
            // 打印LDR指令：ldr dst, [addr] 或 ldr dst, [addr, #offset] (小写指令名)
            os << "ldr ";
            
            // 打印目标寄存器
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("LDR指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::STR: {
            // 打印STR指令：str src, [addr] 或 str src, [addr, #offset] (小写指令名)
            os << "str ";
            
            // 打印源寄存器和地址
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("STR指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::CMP: {
            // 打印CMP指令：cmp src1, src2 (小写指令名)
            os << "cmp ";
            
            // 打印两个操作数
            if (inst->getNumOperands() >= 2) {
                os << inst->getOperand(0).toString() << ", ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("CMP指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::B: {
            // 打印B指令：b label (小写指令名)
            os << "b ";
            
            // 打印标签
            if (inst->getNumOperands() >= 1) {
                os << inst->getOperand(0).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("B指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::BCOND: {
            // 打印条件分支指令：b.cond label (小写指令名)
            std::string condName = ::ARM::InstructionSet::getConditionCodeName(condition);
            std::transform(condName.begin(), condName.end(), condName.begin(), ::tolower);
            os << "b." << condName << " ";
            
            // 打印标签
            if (inst->getNumOperands() >= 1) {
                os << inst->getOperand(0).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("BCOND指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::BL: {
            // 打印BL指令：bl label (小写指令名)
            os << "bl ";
            
            // 打印标签
            if (inst->getNumOperands() >= 1) {
                os << inst->getOperand(0).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("BL指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::RET: {
            // 打印RET指令：ret (小写指令名)
            os << "ret";
            break;
        }
        
        // 处理NEON向量指令
        case Target::ARM::ARMInstrType::LD1: {
            // 打印LD1指令：ld1 {vt.4s}, [xn] (小写指令名)
            os << "ld1 ";
            
            // 打印操作数
            if (inst->getNumOperands() >= 2) {
                os << "{" << inst->getOperand(0).toString() << ".4s}, ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("LD1指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::ST1: {
            // 打印ST1指令：st1 {vt.4s}, [xn] (小写指令名)
            os << "st1 ";
            
            // 打印操作数
            if (inst->getNumOperands() >= 2) {
                os << "{" << inst->getOperand(0).toString() << ".4s}, ";
                os << inst->getOperand(1).toString();
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("ST1指令操作数不足");
            }
            break;
        }
        
        case Target::ARM::ARMInstrType::VFADD:
        case Target::ARM::ARMInstrType::VFSUB:
        case Target::ARM::ARMInstrType::VFMUL:
        case Target::ARM::ARMInstrType::VFDIV: {
            // 打印向量浮点算术指令：fadd vd.4s, vn.4s, vm.4s (小写指令名)
            std::string opName = ::ARM::InstructionSet::getOpcodeName(static_cast<::ARM::Opcode>(type));
            // 转换为小写，并去掉前缀"V"
            std::string actualName = opName.substr(1);
            std::transform(actualName.begin(), actualName.end(), actualName.begin(), ::tolower);
            os << actualName << " ";
            
            // 打印三个操作数
            if (inst->getNumOperands() >= 3) {
                os << inst->getOperand(0).toString() << ".4s, ";
                os << inst->getOperand(1).toString() << ".4s, ";
                os << inst->getOperand(2).toString() << ".4s";
            } else {
                os << "INVALID_OPERANDS";
                Utils::Debug::warn("向量浮点算术指令操作数不足");
            }
            break;
        }
        
        default: {
            Utils::Debug::warn("未处理的指令类型: " + std::to_string(static_cast<int>(type)));
            os << "// 未实现的指令: " << static_cast<int>(type);
            break;
        }
    }
    
    // 如果有注释，添加注释
    if (!comment.empty()) {
        os << " // " << comment;
    }
    
    os << "\n";
}

// ARM特定指令打印
void ARMAsmPrinter::printInstruction(const ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &operands, const std::string &comment)
{
    printIndent();
    
    // 根据指令类型选择不同的格式化函数
    if (InstructionSet::isArithmetic(opcode))
    {
        printArithmeticInst(opcode, operands);
    }
    else if (InstructionSet::isMemoryOperation(opcode))
    {
        printMemoryInst(opcode, operands);
    }
    else if (InstructionSet::isControlFlow(opcode))
    {
        printControlFlowInst(opcode, operands);
    }
    else if (InstructionSet::isFloatingPoint(opcode))
    {
        printFloatInst(opcode, operands);
    }
    else
    {
        // 默认情况下，打印指令名和所有操作数
        os << InstructionSet::getOpcodeName(opcode);
        
        for (size_t i = 0; i < operands.size(); ++i)
        {
            os << (i == 0 ? " " : ", ") << formatOperand(operands[i]);
        }
    }
    
    // 添加注释
    if (!comment.empty())
    {
        alignToColumn(40);
        printComment(comment);
    }
    else
    {
        os << "\n";
    }
}

// 打印带条件码的分支指令
void ARMAsmPrinter::printBranchInstruction(
    ARM::Opcode opcode, ARM::ConditionCode condCode, const std::vector<MIR::MachineOperand> &operands, const std::string &comment)
{
    printIndent();
    
    // 获取带有条件码的指令名
    std::string instrName;
    if (opcode == Opcode::BCOND)
    {
        instrName = InstructionSet::getBranchWithCondName(condCode);
    }
    else
    {
        instrName = InstructionSet::getOpcodeName(opcode) + "." + InstructionSet::getConditionCodeName(condCode);
    }
    
    os << instrName;
    
    // 打印操作数
    for (size_t i = 0; i < operands.size(); ++i)
    {
        os << (i == 0 ? " " : ", ") << formatOperand(operands[i]);
    }
    
    // 添加注释
    if (!comment.empty())
    {
        alignToColumn(40);
        printComment(comment);
    }
    else
    {
        os << "\n";
    }
}

// 全局数据打印
void ARMAsmPrinter::printGlobalData(const MIR::MachineModule *module)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, "开始生成全局数据段");
    
    os << ".data\n";
    
    // 打印全局变量
    // 使用MachineModule提供的const方法访问全局变量列表
    const auto &globalVars = module->getGlobalVariables();
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::ASM_PRINT, 
                   "模块包含 " + std::to_string(globalVars.size()) + " 个全局变量");
    
    for (const auto &globalVar : globalVars)
    {
        const std::string &name = globalVar->getName();
        
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::ASM_PRINT, "生成全局变量: " + name);
        
        os << ".global " << name << "\n";
        os << ".align " << globalVar->getAlignment() << "\n";
        os << name << ":\n";
        
        // 如果是常量
        if (globalVar->getConstant())
        {
            printDirective(".section .rodata");
        }
        
        // 根据变量类型打印相应的数据指令
        const std::vector<uint8_t> &data = globalVar->getInitialData();
        
        if (data.empty())
        {
            // 未初始化的数据
            os << "    .zero " << globalVar->getSize() << "\n";
        }
        else
        {
            // 已初始化的数据
            os << "    .byte ";
            for (size_t j = 0; j < data.size(); ++j)
            {
                if (j > 0)
                {
                    os << ", ";
                }
                os << static_cast<int>(data[j]);
            }
            os << "\n";
        }
    }
    
    os << "\n.text\n";
}

// 函数序言和尾声
void ARMAsmPrinter::printFunctionPrologue(const MIR::MachineFunction *func)
{
    // 不重复打印函数标签，因为已经在printFunction中打印过了
    
    // 打印函数序言注释
    printIndent();
    os << "// 函数序言\n";
    
    // 保存帧指针和链接寄存器
    printIndent();
    os << "stp x29, x30, [sp, #-16]!\n";
    
    // 设置帧指针
    printIndent();
    os << "mov x29, sp\n";
    
    // 添加被调用者保存寄存器注释
    printIndent();
    os << "// 保存被调用者保存的寄存器\n";
}

void ARMAsmPrinter::printFunctionEpilogue(const MIR::MachineFunction *func)
{
    // 打印函数尾声注释
    printIndent();
    os << "// 函数尾声\n";
    
    // 添加恢复被调用者保存寄存器注释
    printIndent();
    os << "// 恢复被调用者保存的寄存器\n";
    
    // 恢复帧指针和链接寄存器
    printIndent();
    os << "ldp x29, x30, [sp], #16\n";
    
    // 返回指令 - 注意：ret指令应该只在确实需要时生成，避免重复
    // 如果基本块中已经有RETURN指令生成了ret，则可能不需要在这里生成
    // 不过为安全起见，此处保留一个ret指令
    printIndent();
    os << "ret\n";
    
    // 不要在这里重复打印函数大小指示，因为已经在printFunction中打印过了
}

// 不同指令类型的格式化
void ARMAsmPrinter::printArithmeticInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops)
{
    os << InstructionSet::getOpcodeName(opcode);
    
    switch (opcode)
    {
    case Opcode::ADD:
    case Opcode::SUB:
    case Opcode::MUL:
    case Opcode::SDIV:
        // 标准三操作数格式: ADD dst, src1, src2
        if (ops.size() >= 3)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]) << ", " << formatOperand(ops[2]);
        }
        break;
        
    case Opcode::MOV:
        // 两操作数格式: MOV dst, src
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    case Opcode::CMP:
        // 两操作数格式: CMP src1, src2
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    default:
        // 默认情况下，打印所有操作数
        for (size_t i = 0; i < ops.size(); ++i)
        {
            os << (i == 0 ? " " : ", ") << formatOperand(ops[i]);
        }
    }
    
    os << "\n";
}

void ARMAsmPrinter::printMemoryInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops)
{
    os << InstructionSet::getOpcodeName(opcode);
    
    switch (opcode)
    {
    case Opcode::LDR:
    case Opcode::STR:
        // 内存访问格式: LDR dst, [base, offset]
        if (ops.size() >= 3)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatMemoryOperand(ops[1], ops[2], AddressingMode::RegisterOffset);
        }
        else if (ops.size() >= 2)
        {
            // 简单内存地址: LDR dst, [base]
            os << " " << formatOperand(ops[0]) << ", [" << formatOperand(ops[1]) << "]";
        }
        break;
        
    case Opcode::LDP:
    case Opcode::STP:
        // 对寄存器格式: STP x0, x1, [sp, #16]
        if (ops.size() >= 4)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]) << ", ";
            os << formatMemoryOperand(ops[2], ops[3], AddressingMode::RegisterOffset);
        }
        break;
        
    case Opcode::ADRP:
        // 地址计算: ADRP dst, symbol
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    default:
        // 默认情况下，打印所有操作数
        for (size_t i = 0; i < ops.size(); ++i)
        {
            os << (i == 0 ? " " : ", ") << formatOperand(ops[i]);
        }
    }
    
    os << "\n";
}

void ARMAsmPrinter::printControlFlowInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops)
{
    os << InstructionSet::getOpcodeName(opcode);
    
    switch (opcode)
    {
    case Opcode::B:
    case Opcode::BL:
        // 无条件跳转: B label
        if (ops.size() >= 1)
        {
            os << " " << formatOperand(ops[0]);
        }
        break;
        
    case Opcode::CBZ:
    case Opcode::CBNZ:
        // 比较跳转: CBZ reg, label
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    case Opcode::RET:
        // 返回指令: RET [lr]
        if (ops.size() >= 1)
        {
            os << " " << formatOperand(ops[0]);
        }
        break;
        
    default:
        // 默认情况下，打印所有操作数
        for (size_t i = 0; i < ops.size(); ++i)
        {
            os << (i == 0 ? " " : ", ") << formatOperand(ops[i]);
        }
    }
    
    os << "\n";
}

void ARMAsmPrinter::printFloatInst(ARM::Opcode opcode, const std::vector<MIR::MachineOperand> &ops)
{
    std::string opName = InstructionSet::getOpcodeName(opcode);
    // 转换为小写
    std::transform(opName.begin(), opName.end(), opName.begin(), ::tolower);
    os << opName;
    
    switch (opcode)
    {
    case Opcode::FADD:
    case Opcode::FSUB:
    case Opcode::FMUL:
    case Opcode::FDIV:
        // 标准三操作数格式: FADD dst, src1, src2
        if (ops.size() >= 3)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]) << ", " << formatOperand(ops[2]);
        }
        break;
        
    case Opcode::FMOV:
    case Opcode::FABS:
    case Opcode::FNEG:
    case Opcode::FCVT:
    case Opcode::FCVTZS:
        // 两操作数格式: FMOV dst, src
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    case Opcode::FCMP:
        // 两操作数格式: FCMP src1, src2
        if (ops.size() >= 2)
        {
            os << " " << formatOperand(ops[0]) << ", " << formatOperand(ops[1]);
        }
        break;
        
    default:
        // 默认情况下，打印所有操作数
        for (size_t i = 0; i < ops.size(); ++i)
        {
            os << (i == 0 ? " " : ", ") << formatOperand(ops[i]);
        }
    }
    
    os << "\n";
}

// 操作数格式化
std::string ARMAsmPrinter::formatOperand(const MIR::MachineOperand &op)
{
    std::string result;
    
    switch (op.getType())
    {
    case MIR::OperandType::VirtualRegister:
        {
            int regId = op.getVirtualReg();
            bool isFloat = (op.getRegType() == MIR::VRegType::Float);
            if (isFloat) {
                result = "s" + std::to_string(regId);
            } else {
                result = "v" + std::to_string(regId);
            }
        }
        break;
        
    case MIR::OperandType::PhysicalRegister:
        {
            int regId = op.getPhysicalReg();
            bool isFloat = (op.getRegType() == MIR::VRegType::Float);
            result = getRegisterName(regId, isFloat);
        }
        break;
        
    case MIR::OperandType::Immediate:
        result = "#" + std::to_string(op.getImmediate());
        break;
        
    case MIR::OperandType::GlobalSymbol:
        result = op.getSymbolName();
        break;
        
    case MIR::OperandType::BasicBlock:
    case MIR::OperandType::BasicBlockLabel:
        if (op.getTargetBlock())
        {
            result = "." + op.getTargetBlock()->getName();
        }
        else
        {
            result = "<invalid_block>";
        }
        break;
        
    case MIR::OperandType::MemoryAddress:
        result = "[fp, #" + std::to_string(op.getMemoryOffset()) + "]";
        break;
        
    default:
        result = "<unknown_operand>";
    }
    
    return result;
}

std::string ARMAsmPrinter::formatMemoryOperand(const MIR::MachineOperand &base, const MIR::MachineOperand &offset, ARM::AddressingMode mode)
{
    std::string result;
    
    switch (mode)
    {
    case AddressingMode::RegisterOffset:
        result = "[" + formatOperand(base) + ", " + formatOperand(offset) + "]";
        break;
        
    case AddressingMode::PreIndex:
        result = "[" + formatOperand(base) + ", " + formatOperand(offset) + "]!";
        break;
        
    case AddressingMode::PostIndex:
        result = "[" + formatOperand(base) + "], " + formatOperand(offset);
        break;
        
    default:
        result = "[" + formatOperand(base) + "]";
    }
    
    return result;
}

// 寄存器名称
std::string ARMAsmPrinter::getRegisterName(int regNum, bool isFloat)
{
    Register reg = static_cast<Register>(regNum);
    
    if (isFloat)
    {
        // 浮点寄存器，使用s前缀
        if (reg >= Register::V0 && reg <= Register::V31) {
            // 从V0-V31转换为s0-s31
            int index = static_cast<int>(reg) - static_cast<int>(Register::V0);
            return "s" + std::to_string(index);
        }
        return "s" + std::to_string(regNum);
    }
    else
    {
        // 整数寄存器
        return RegisterInfo::getName(reg);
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
