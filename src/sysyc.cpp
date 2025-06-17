#include "SysYLexer.h"
#include "SysYParser.h"
#include "antlr4-runtime.h"
#include "backend/Backend.h"
#include "mir/MIR.h"
#include "mir/MIRBuilder.h"
#include "mir/MIRUtils.h"
#include "ir/IROptimizer.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "target/arm/ARMInstruction.h"
#include "target/arm/ARMInstrSelect.h"
#include "target/arm/ARMAsmPrinter.h"
#include "utils/Debug.h"
#include "visitor/SysYIRGenerator.h"
#include <cstdlib>
#include <fstream>
#include <getopt.h>
#include <iostream>
#include <unistd.h>
#include <sstream>

using namespace std;
using namespace antlr4;
using namespace sysy;

static string argStopAfter;
static string argInputFile;
static string argOutputFile;
static string argLogFile;
static bool   argFormat = false;
static bool   argDebug = false;
static bool   argVerbose = false;
static bool   argEnableOptimization = true; // 新增：默认启用优化
static bool   argDisableOptimization = false; // 新增：禁用优化选项

void usage(int code = EXIT_FAILURE)
{
    const char *msg = "Usage: sysyc [options] inputfile\n\n"
                      "Supported options:\n"
                      "  -h, --help\t\tprint help message and exit\n"
                      "  -f \t\t\tpretty-format the input file\n"
                      "  -s {ast,ir,opt-ir,mir,asm}\tstop after generating AST/IR/Optimized-IR/MIR/Assembly\n"
                      "  -o <file>\t\toutput file (default: stdout)\n"
                      "  -d \t\t\tenable debug output\n"
                      "  -v \t\t\tenable verbose debug output\n"
                      "  -l <file>\t\tlog debug output to file\n"
                      "  --emit-mir\t\temit MIR representation\n"
                      "  --emit-ir\t\temit IR representation\n"
                      "  --emit-opt-ir\t\temit optimized IR representation\n"
                      "  --disable-opt\t\tdisable IR optimization\n"
                      "  --enable-opt\t\tenable IR optimization (default)\n";
    cerr << msg;
    exit(code);
}

void parseArgs(int argc, char **argv)
{
    // 定义长选项
    static struct option long_options[] = { { "help", no_argument, 0, 'h' }, { "emit-mir", no_argument, 0, 1000 },
        { "emit-ir", no_argument, 0, 1001 }, { "emit-opt-ir", no_argument, 0, 1002 }, { "disable-opt", no_argument, 0, 1003 },
        { "enable-opt", no_argument, 0, 1004 }, { 0, 0, 0, 0 } };

    const char *optstr = "hfs:o:dvl:";
    int         opt = 0;
    int         option_index = 0;

    while ((opt = getopt_long(argc, argv, optstr, long_options, &option_index)) != -1)
    {
        switch (opt)
        {
        case 'h':
            usage(EXIT_SUCCESS);
            break;
        case 'f':
            argFormat = true;
            break;
        case 's':
            argStopAfter = optarg;
            break;
        case 'o':
            argOutputFile = optarg;
            break;
        case 'd':
            argDebug = true;
            break;
        case 'v':
            argVerbose = true;
            break;
        case 'l':
            argLogFile = optarg;
            break;
        case 1000: // --emit-mir
            argStopAfter = "mir";
            break;
        case 1001: // --emit-ir
            argStopAfter = "ir";
            break;
        case 1002: // --emit-opt-ir
            argStopAfter = "opt-ir";
            break;
        case 1003: // --disable-opt
            argDisableOptimization = true;
            argEnableOptimization = false;
            break;
        case 1004: // --enable-opt
            argEnableOptimization = true;
            argDisableOptimization = false;
            break;
        case '?':
            // getopt_long 已经打印了错误信息
            usage();
            break;
        default:
            usage();
        }
    }

    if (optind >= argc)
    {
        cerr << "Error: No input file specified\n";
        usage();
    }
    argInputFile = argv[optind];
}

void setupDebug()
{
    // 设置调试级别
    if (argVerbose)
    {
        Utils::Debug::setDebugLevel(Utils::DebugLevel::VERBOSE);
    }
    else if (argDebug)
    {
        Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    }
    else
    {
        Utils::Debug::setDebugLevel(Utils::DebugLevel::INFO);
    }

    // 设置日志文件
    if (!argLogFile.empty())
    {
        Utils::Debug::setLogFile(argLogFile);
    }

    // 如果有输出文件，禁用控制台调试输出（避免混淆）
    if (!argOutputFile.empty())
    {
        Utils::Debug::enableConsoleOutput(false);
    }
}

void writeOutput(const string &content)
{
    if (argOutputFile.empty())
    {
        cout << content << endl;
    }
    else
    {
        ofstream fout(argOutputFile);
        if (!fout)
        {
            Utils::Debug::error("Failed to open output file: " + argOutputFile);
            exit(EXIT_FAILURE);
        }
        fout << content << endl;
        Utils::Debug::info("Output written to: " + argOutputFile);
    }
}

// 测试MIR数据结构
void testMIRBasicStructure()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);

    // 创建模块
    auto module = std::make_unique<MIR::MachineModule>("test_module");

    // 创建函数
    auto func = std::make_unique<MIR::MachineFunction>("main");
    func->setReturnType(MIR::VRegType::Integer);

    // 创建基本块
    auto entryBlock = std::make_unique<MIR::MachineBasicBlock>("entry");

    // 创建虚拟寄存器
    int vreg1 = func->createVirtualRegister(MIR::VRegType::Integer);
    int vreg2 = func->createVirtualRegister(MIR::VRegType::Integer);

    // 创建指令：vreg1 = 3
    auto moveInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::MOVE);
    moveInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    moveInstr->addOperand(MIR::MachineOperand::createImmediate(3));
    moveInstr->setComment("load constant 3");

    // 创建返回指令：return vreg1
    auto retInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::RETURN);
    retInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));

    // 添加指令到基本块
    entryBlock->addInstruction(std::move(moveInstr));
    entryBlock->addInstruction(std::move(retInstr));

    // 添加基本块到函数
    func->addBasicBlock(std::move(entryBlock));

    // 添加函数到模块
    module->addFunction(std::move(func));

    // 输出MIR
    std::cout << "Generated MIR:\n";
    std::cout << module->toString() << std::endl;
}

// 测试MIR工具函数
void testMIRUtils()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);

    Utils::Debug::info("Starting MIRUtils test...");

    // 测试类型转换
    auto intType = sysy::Type::getI32Type();
    auto floatType = sysy::Type::getFloatType();
    auto ptrType = sysy::Type::getPointerType(intType);

    MIR::VRegType vregType = MIR::TypeConverter::convertIRTypeToVRegType(intType);
    Utils::Debug::info("Converted IR int type to MIR vreg type: " + MIR::TypeConverter::getTypeName(vregType));

    vregType = MIR::TypeConverter::convertIRTypeToVRegType(floatType);
    Utils::Debug::info("Converted IR float type to MIR vreg type: " + MIR::TypeConverter::getTypeName(vregType));

    vregType = MIR::TypeConverter::convertIRTypeToVRegType(ptrType);
    Utils::Debug::info("Converted IR pointer type to MIR vreg type: " + MIR::TypeConverter::getTypeName(vregType));

    // 测试操作数创建
    auto vreg1 = MIR::OperandFactory::createVirtualReg(1, MIR::VRegType::Integer);
    auto vreg2 = MIR::OperandFactory::createVirtualReg(2, MIR::VRegType::Integer);
    auto imm = MIR::OperandFactory::createImmediate(42);

    Utils::Debug::info("Created operands:");
    Utils::Debug::info("Operand 1: " + vreg1.toString());
    Utils::Debug::info("Operand 2: " + vreg2.toString());
    Utils::Debug::info("Operand 3: " + imm.toString());

    // 测试指令创建
    auto addInstr = MIR::InstructionFactory::createAdd(vreg1, vreg2, imm);
    addInstr->setComment("Test ADD instruction");

    Utils::Debug::info("Created instruction: " + addInstr->toString());

    // 测试类型转换
    /*
    Utils::Debug::info("Type sizes:");
    Utils::Debug::info("  Integer: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Integer)) + " bytes");
    Utils::Debug::info("  Float: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Float)) + " bytes");
    Utils::Debug::info("  Pointer: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Pointer)) + " bytes");

    */
    
    // 测试验证器
    std::vector<std::string> errors;
    bool                     valid = MIR::MIRValidator::validateInstruction(addInstr.get(), errors);
    Utils::Debug::info("Instruction validation: " + std::string(valid ? "PASS" : "FAIL"));
    for (const auto &error : errors)
    {
        Utils::Debug::warn("Validation error: " + error);
    }

    // 创建一个简单的MIR模块
    auto module = std::make_unique<MIR::MachineModule>("test_module");
    auto func = std::make_unique<MIR::MachineFunction>("main");
    auto block = std::make_unique<MIR::MachineBasicBlock>("entry");

    // 添加指令到基本块
    auto moveInstr = MIR::InstructionFactory::createMove(vreg1, imm);
    auto retInstr = MIR::InstructionFactory::createReturn(vreg1);

    block->addInstruction(std::move(moveInstr));
    block->addInstruction(std::move(retInstr));

    // 添加基本块到函数
    func->addBasicBlock(std::move(block));

    // 添加函数到模块
    module->addFunction(std::move(func));

    // 打印MIR模块
    Utils::Debug::info("Generated MIR Module:\n" + module->toString());

    Utils::Debug::info("MIRUtils test completed");
}

// 测试ARM寄存器信息类
void testARMRegisterInfo()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    Utils::Debug::info("Starting ARM RegisterInfo test...");

    // 测试获取寄存器名称
    Utils::Debug::info("1. 测试寄存器名称:");
    Utils::Debug::info("  X0: " + ARM::RegisterInfo::getName(ARM::Register::X0));
    Utils::Debug::info("  X29 (FP): " + ARM::RegisterInfo::getName(ARM::Register::X29));
    Utils::Debug::info("  SP: " + ARM::RegisterInfo::getName(ARM::Register::SP));
    Utils::Debug::info("  V8: " + ARM::RegisterInfo::getName(ARM::Register::V8));

    // 测试寄存器类型
    Utils::Debug::info("\n2. 测试寄存器类型:");
    Utils::Debug::info("  X0 类型: " + std::to_string(static_cast<int>(ARM::RegisterInfo::getType(ARM::Register::X0))));
    Utils::Debug::info("  V0 类型: " + std::to_string(static_cast<int>(ARM::RegisterInfo::getType(ARM::Register::V0))));
    Utils::Debug::info("  SP 类型: " + std::to_string(static_cast<int>(ARM::RegisterInfo::getType(ARM::Register::SP))));

    // 测试调用约定
    Utils::Debug::info("\n3. 测试调用约定:");
    Utils::Debug::info("  X0 约定: " + std::to_string(static_cast<int>(ARM::RegisterInfo::getCallingConvention(ARM::Register::X0))));
    Utils::Debug::info("  X19 约定: " + std::to_string(static_cast<int>(ARM::RegisterInfo::getCallingConvention(ARM::Register::X19))));

    // 测试参数寄存器
    Utils::Debug::info("\n4. 测试参数寄存器:");
    Utils::Debug::info("  X0 是参数寄存器: " + std::string(ARM::RegisterInfo::isParameterRegister(ARM::Register::X0) ? "是" : "否"));
    Utils::Debug::info("  X8 是参数寄存器: " + std::string(ARM::RegisterInfo::isParameterRegister(ARM::Register::X8) ? "是" : "否"));
    Utils::Debug::info("  V0 是浮点参数寄存器: " + std::string(ARM::RegisterInfo::isFloatParameterRegister(ARM::Register::V0) ? "是" : "否"));

    // 测试获取所有参数寄存器
    auto argRegs = ARM::RegisterInfo::getArgumentRegisters();
    Utils::Debug::info("\n5. 所有参数寄存器:");
    std::string regList = "  ";
    for (auto reg : argRegs)
    {
        regList += ARM::RegisterInfo::getName(reg) + ", ";
    }
    Utils::Debug::info(regList);

    // 测试被调用者保存寄存器
    auto calleeSavedRegs = ARM::RegisterInfo::getCalleeSavedRegisters();
    Utils::Debug::info("\n6. 被调用者保存寄存器:");
    regList = "  ";
    for (auto reg : calleeSavedRegs)
    {
        regList += ARM::RegisterInfo::getName(reg) + ", ";
    }
    Utils::Debug::info(regList);

    // 测试特殊寄存器功能
    Utils::Debug::info("\n7. 特殊寄存器功能:");
    Utils::Debug::info("  链接寄存器: " + ARM::RegisterInfo::getName(ARM::RegisterInfo::getLinkRegister()));
    Utils::Debug::info("  栈指针寄存器: " + ARM::RegisterInfo::getName(ARM::RegisterInfo::getStackPointerRegister()));
    Utils::Debug::info("  帧指针寄存器: " + ARM::RegisterInfo::getName(ARM::RegisterInfo::getFramePointerRegister()));
    Utils::Debug::info("  X0 是零寄存器: " + std::string(ARM::RegisterInfo::isZeroRegister(ARM::Register::X0) ? "是" : "否"));
    Utils::Debug::info("  XZR 是零寄存器: " + std::string(ARM::RegisterInfo::isZeroRegister(ARM::Register::XZR) ? "是" : "否"));

    // 测试获取函数返回值寄存器
    Utils::Debug::info("\n8. 函数返回值寄存器:");
    Utils::Debug::info("  整数返回值寄存器: " + ARM::RegisterInfo::getName(ARM::RegisterInfo::getReturnRegister(false)));
    Utils::Debug::info("  浮点返回值寄存器: " + ARM::RegisterInfo::getName(ARM::RegisterInfo::getReturnRegister(true)));

    // 测试向量寄存器名称
    Utils::Debug::info("\n9. 向量寄存器名称:");
    Utils::Debug::info("  V0 (4S): " + ARM::RegisterInfo::getVectorName(ARM::Register::V0, ARM::VectorArrangement::S));
    Utils::Debug::info("  V1 (2D): " + ARM::RegisterInfo::getVectorName(ARM::Register::V1, ARM::VectorArrangement::D));
    Utils::Debug::info("  V2 (8H): " + ARM::RegisterInfo::getVectorName(ARM::Register::V2, ARM::VectorArrangement::H));

    // 测试标量浮点名称
    Utils::Debug::info("\n10. 标量浮点寄存器名称:");
    Utils::Debug::info("  V0 (单精度): " + ARM::RegisterInfo::getScalarFloatName(ARM::Register::V0, false));
    Utils::Debug::info("  V1 (双精度): " + ARM::RegisterInfo::getScalarFloatName(ARM::Register::V1, true));

    Utils::Debug::info("\nARM RegisterInfo 测试完成");
}

// 测试ARM指令集信息类
void testARMInstructionSet()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    Utils::Debug::info("Starting ARM InstructionSet test...");

    // 1. 测试操作码名称获取
    Utils::Debug::info("\n1. 测试操作码名称:");
    Utils::Debug::info("  ADD: " + ARM::InstructionSet::getOpcodeName(ARM::Opcode::ADD));
    Utils::Debug::info("  LDR: " + ARM::InstructionSet::getOpcodeName(ARM::Opcode::LDR));
    Utils::Debug::info("  BL: " + ARM::InstructionSet::getOpcodeName(ARM::Opcode::BL));
    Utils::Debug::info("  FADD: " + ARM::InstructionSet::getOpcodeName(ARM::Opcode::FADD));
    Utils::Debug::info("  VFADD: " + ARM::InstructionSet::getOpcodeName(ARM::Opcode::VFADD));

    // 2. 测试条件码名称
    Utils::Debug::info("\n2. 测试条件码名称:");
    Utils::Debug::info("  EQ: " + ARM::InstructionSet::getConditionCodeName(ARM::ConditionCode::EQ));
    Utils::Debug::info("  NE: " + ARM::InstructionSet::getConditionCodeName(ARM::ConditionCode::NE));
    Utils::Debug::info("  GT: " + ARM::InstructionSet::getConditionCodeName(ARM::ConditionCode::GT));
    Utils::Debug::info("  LE: " + ARM::InstructionSet::getConditionCodeName(ARM::ConditionCode::LE));

    // 3. 测试条件分支指令名称
    Utils::Debug::info("\n3. 测试条件分支指令名称:");
    Utils::Debug::info("  B.eq: " + ARM::InstructionSet::getBranchWithCondName(ARM::ConditionCode::EQ));
    Utils::Debug::info("  B.ne: " + ARM::InstructionSet::getBranchWithCondName(ARM::ConditionCode::NE));
    Utils::Debug::info("  B.gt: " + ARM::InstructionSet::getBranchWithCondName(ARM::ConditionCode::GT));

    // 4. 测试指令类型判断
    Utils::Debug::info("\n4. 测试指令类型判断:");
    Utils::Debug::info("  ADD 是浮点指令: " + std::string(ARM::InstructionSet::isFloatingPoint(ARM::Opcode::ADD) ? "是" : "否"));
    Utils::Debug::info("  FADD 是浮点指令: " + std::string(ARM::InstructionSet::isFloatingPoint(ARM::Opcode::FADD) ? "是" : "否"));
    Utils::Debug::info("  VFADD 是向量指令: " + std::string(ARM::InstructionSet::isVector(ARM::Opcode::VFADD) ? "是" : "否"));
    Utils::Debug::info("  B 是控制流指令: " + std::string(ARM::InstructionSet::isControlFlow(ARM::Opcode::B) ? "是" : "否"));
    Utils::Debug::info("  LDR 是内存操作指令: " + std::string(ARM::InstructionSet::isMemoryOperation(ARM::Opcode::LDR) ? "是" : "否"));
    Utils::Debug::info("  SUB 是算术指令: " + std::string(ARM::InstructionSet::isArithmetic(ARM::Opcode::SUB) ? "是" : "否"));
    Utils::Debug::info("  BCOND 是条件分支: " + std::string(ARM::InstructionSet::isConditionalBranch(ARM::Opcode::BCOND) ? "是" : "否"));

    // 5. 测试获取支持的寻址模式
    Utils::Debug::info("\n5. 测试获取支持的寻址模式:");
    auto ldrAddressingModes = ARM::InstructionSet::getSupportedAddressingModes(ARM::Opcode::LDR);
    Utils::Debug::info("  LDR 支持的寻址模式数量: " + std::to_string(ldrAddressingModes.size()));

    auto ldpAddressingModes = ARM::InstructionSet::getSupportedAddressingModes(ARM::Opcode::LDP);
    Utils::Debug::info("  LDP 支持的寻址模式数量: " + std::to_string(ldpAddressingModes.size()));

    auto addAddressingModes = ARM::InstructionSet::getSupportedAddressingModes(ARM::Opcode::ADD);
    Utils::Debug::info("  ADD 支持的寻址模式数量: " + std::to_string(addAddressingModes.size()));

    // 6. 测试获取指令的默认操作数数量
    Utils::Debug::info("\n6. 测试指令的默认操作数数量:");
    Utils::Debug::info("  ADD 的操作数数量: " + std::to_string(ARM::InstructionSet::getDefaultOperandCount(ARM::Opcode::ADD)));
    Utils::Debug::info("  MOV 的操作数数量: " + std::to_string(ARM::InstructionSet::getDefaultOperandCount(ARM::Opcode::MOV)));
    Utils::Debug::info("  B 的操作数数量: " + std::to_string(ARM::InstructionSet::getDefaultOperandCount(ARM::Opcode::B)));
    Utils::Debug::info("  LDR 的操作数数量: " + std::to_string(ARM::InstructionSet::getDefaultOperandCount(ARM::Opcode::LDR)));
    Utils::Debug::info("  LDP 的操作数数量: " + std::to_string(ARM::InstructionSet::getDefaultOperandCount(ARM::Opcode::LDP)));

    Utils::Debug::info("\nARM InstructionSet 测试完成");
}

// 测试ARM指令和汇编打印器
void testARMInstruction()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    Utils::Debug::info("开始测试ARM指令和汇编打印器...");

    // 创建一个字符串流用于输出
    std::stringstream ss;
    ARM::ARMAsmPrinter printer(ss);

    Utils::Debug::info("1. 创建基本ARM指令并打印");

    // 创建ADD指令: add x0, x1, x2
    auto addInst = std::make_unique<Target::ARM::ARMInstruction>(Target::ARM::ARMInstrType::ADD);
    addInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X0)));
    addInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X1)));
    addInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X2)));
    
    // 打印ADD指令
    printer.printInstruction(addInst.get(), "简单的ADD指令");
    
    // 创建SUB指令: sub x3, x4, #42
    auto subInst = std::make_unique<Target::ARM::ARMInstruction>(Target::ARM::ARMInstrType::SUB);
    subInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X3)));
    subInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X4)));
    subInst->addOperand(Target::ARM::ARMOperand::createImmediate(42));
    
    // 打印SUB指令
    printer.printInstruction(subInst.get(), "带立即数的SUB指令");
    
    // 创建LDR指令: ldr x5, [x6, #16]
    auto ldrInst = std::make_unique<Target::ARM::ARMInstruction>(Target::ARM::ARMInstrType::LDR);
    ldrInst->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(ARM::Register::X5)));
    ldrInst->addOperand(Target::ARM::ARMOperand::createMemory(static_cast<int>(ARM::Register::X6), 16));
    
    // 打印LDR指令
    printer.printInstruction(ldrInst.get(), "内存加载指令");
    
    // 创建条件分支指令: b.eq label1
    auto branchInst = std::make_unique<Target::ARM::ARMInstruction>(Target::ARM::ARMInstrType::BCOND);
    branchInst->setCondition(ARM::ConditionCode::EQ);
    branchInst->addOperand(Target::ARM::ARMOperand::createLabel(".label1"));
    
    // 打印条件分支指令
    printer.printInstruction(branchInst.get(), "条件分支指令");
    
    Utils::Debug::info("2. 从MIR指令创建ARM指令");
    
    // 创建一个MIR ADD指令
    auto mirAddInst = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::ADD);
    mirAddInst->addOperand(MIR::MachineOperand::createVReg(1, MIR::VRegType::Integer)); // 目标寄存器
    mirAddInst->addOperand(MIR::MachineOperand::createVReg(2, MIR::VRegType::Integer)); // 源寄存器1
    mirAddInst->addOperand(MIR::MachineOperand::createImmediate(123)); // 源操作数2（立即数）
    
    // 将MIR指令转换为ARM指令
    auto armInsts = Target::ARM::ARMInstruction::fromMIR(mirAddInst.get());
    
    Utils::Debug::info("MIR ADD指令转换为" + std::to_string(armInsts.size()) + "条ARM指令");
    
    // 打印转换后的ARM指令
    for (const auto& armInst : armInsts) {
        printer.printInstruction(armInst.get(), "从MIR转换: " + mirAddInst->toString());
    }
    
    // 创建一个MIR SUB指令
    auto mirSubInst = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::SUB);
    mirSubInst->addOperand(MIR::MachineOperand::createVReg(3, MIR::VRegType::Integer)); // 目标寄存器
    mirSubInst->addOperand(MIR::MachineOperand::createVReg(4, MIR::VRegType::Integer)); // 源寄存器1
    mirSubInst->addOperand(MIR::MachineOperand::createVReg(5, MIR::VRegType::Integer)); // 源寄存器2
    
    // 将MIR指令转换为ARM指令
    armInsts = Target::ARM::ARMInstruction::fromMIR(mirSubInst.get());
    
    Utils::Debug::info("MIR SUB指令转换为" + std::to_string(armInsts.size()) + "条ARM指令");
    
    // 打印转换后的ARM指令
    for (const auto& armInst : armInsts) {
        printer.printInstruction(armInst.get(), "从MIR转换: " + mirSubInst->toString());
    }
    
    // 输出生成的汇编代码
    Utils::Debug::info("\n生成的ARM汇编代码:\n" + ss.str());
    
    Utils::Debug::info("ARM指令和汇编打印器测试完成");
}

// 测试MIR->汇编码流程
void testMIRToAssembly() {
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    Utils::Debug::info("开始测试MIR->汇编码流程");

    // 创建模块
    auto module = std::make_unique<MIR::MachineModule>("test_module");

    // 创建函数
    auto func = std::make_unique<MIR::MachineFunction>("main");
    func->setReturnType(MIR::VRegType::Integer);

    // 创建基本块
    auto entryBlock = std::make_unique<MIR::MachineBasicBlock>("entry");

    // 创建整数虚拟寄存器
    int vreg1 = func->createVirtualRegister(MIR::VRegType::Integer);
    int vreg2 = func->createVirtualRegister(MIR::VRegType::Integer);
    
    // 创建浮点虚拟寄存器
    int fvreg1 = func->createVirtualRegister(MIR::VRegType::Float);
    int fvreg2 = func->createVirtualRegister(MIR::VRegType::Float);
    int fvreg3 = func->createVirtualRegister(MIR::VRegType::Float);
    int fvreg4 = func->createVirtualRegister(MIR::VRegType::Float);
    int fvreg5 = func->createVirtualRegister(MIR::VRegType::Float);
    int fvreg6 = func->createVirtualRegister(MIR::VRegType::Float);

    // 创建指令：vreg1 = 5
    auto moveInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::MOVE);
    moveInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    moveInstr->addOperand(MIR::MachineOperand::createImmediate(5));
    moveInstr->setComment("load constant 5");
    Utils::Debug::info("创建MOVE指令: " + moveInstr->toString());

    // 创建ADD指令：vreg2 = vreg1 + 7
    auto addInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::ADD);
    addInstr->addOperand(MIR::MachineOperand::createVReg(vreg2, MIR::VRegType::Integer));
    addInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    addInstr->addOperand(MIR::MachineOperand::createImmediate(7));
    addInstr->setComment("add vreg1 + 7");
    Utils::Debug::info("创建ADD指令: " + addInstr->toString());

    // 测试FMOV指令：fvreg1 = 3.14
    auto fmovInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FMOV);
    fmovInstr->addOperand(MIR::MachineOperand::createVReg(fvreg1, MIR::VRegType::Float));
    
    // 创建浮点立即数 3.14
    union {
        float f;
        int32_t i;
    } converter;
    converter.f = 3.14f;
    
    fmovInstr->addOperand(MIR::MachineOperand::createImmediate(converter.i));
    fmovInstr->setComment("load float constant 3.14");
    Utils::Debug::info("创建FMOV指令: " + fmovInstr->toString());

    // 测试FCVT指令：fvreg2 = (float)vreg1
    auto fcvtInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FCVT);
    fcvtInstr->addOperand(MIR::MachineOperand::createVReg(fvreg2, MIR::VRegType::Float));
    fcvtInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    fcvtInstr->setComment("convert int to float");
    Utils::Debug::info("创建FCVT指令: " + fcvtInstr->toString());

    // 测试FADD指令：fvreg3 = fvreg1 + fvreg2
    auto faddInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FADD);
    faddInstr->addOperand(MIR::MachineOperand::createVReg(fvreg3, MIR::VRegType::Float));
    faddInstr->addOperand(MIR::MachineOperand::createVReg(fvreg1, MIR::VRegType::Float));
    faddInstr->addOperand(MIR::MachineOperand::createVReg(fvreg2, MIR::VRegType::Float));
    faddInstr->setComment("float add");
    Utils::Debug::info("创建FADD指令: " + faddInstr->toString());

    // 测试FABS指令：fvreg4 = |fvreg3|
    auto fabsInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FABS);
    fabsInstr->addOperand(MIR::MachineOperand::createVReg(fvreg4, MIR::VRegType::Float));
    fabsInstr->addOperand(MIR::MachineOperand::createVReg(fvreg3, MIR::VRegType::Float));
    fabsInstr->setComment("float abs");
    Utils::Debug::info("创建FABS指令: " + fabsInstr->toString());

    // 测试FNEG指令：fvreg5 = -fvreg4
    auto fnegInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FNEG);
    fnegInstr->addOperand(MIR::MachineOperand::createVReg(fvreg5, MIR::VRegType::Float));
    fnegInstr->addOperand(MIR::MachineOperand::createVReg(fvreg4, MIR::VRegType::Float));
    fnegInstr->setComment("float negate");
    Utils::Debug::info("创建FNEG指令: " + fnegInstr->toString());

    // 测试FCVTZS指令：vreg2 = (int)fvreg5
    auto fcvtzsInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::FCVTZS);
    fcvtzsInstr->addOperand(MIR::MachineOperand::createVReg(vreg2, MIR::VRegType::Integer));
    fcvtzsInstr->addOperand(MIR::MachineOperand::createVReg(fvreg5, MIR::VRegType::Float));
    fcvtzsInstr->setComment("convert float to int");
    Utils::Debug::info("创建FCVTZS指令: " + fcvtzsInstr->toString());

    // 创建返回指令：return vreg2
    auto retInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::RETURN);
    retInstr->addOperand(MIR::MachineOperand::createVReg(vreg2, MIR::VRegType::Integer));
    Utils::Debug::info("创建RETURN指令: " + retInstr->toString());

    // 将指令添加到基本块
    entryBlock->addInstruction(std::move(moveInstr));
    entryBlock->addInstruction(std::move(addInstr));
    entryBlock->addInstruction(std::move(fmovInstr));
    entryBlock->addInstruction(std::move(fcvtInstr));
    entryBlock->addInstruction(std::move(faddInstr));
    entryBlock->addInstruction(std::move(fabsInstr));
    entryBlock->addInstruction(std::move(fnegInstr));
    entryBlock->addInstruction(std::move(fcvtzsInstr));
    entryBlock->addInstruction(std::move(retInstr));

    // 将基本块添加到函数
    func->addBasicBlock(std::move(entryBlock));

    // 将函数添加到模块
    module->addFunction(std::move(func));
    
    Utils::Debug::info("MIR模块创建完成: \n" + module->toString());

    // 创建ARM指令选择器
    Target::ARM::ARMInstrSelect instrSelect;
    Utils::Debug::info("开始执行ARM指令选择...");

    // 执行指令选择
    bool changed = instrSelect.runOnModule(module.get());
    Utils::Debug::info("指令选择完成，changed = " + std::to_string(changed));
    Utils::Debug::info("指令选择后的MIR模块: \n" + module->toString());

    // 创建ARM汇编打印器
    std::stringstream ss;
    ARM::ARMAsmPrinter printer(ss);
    Utils::Debug::info("开始生成ARM汇编代码...");

    // 打印汇编代码
    printer.printModule(module.get());
    std::string asmCode = ss.str();
    Utils::Debug::info("生成的汇编代码：\n" + asmCode);

    // 输出到文件
    std::ofstream fout("test_output.s");
    if (fout) {
        fout << asmCode;
        fout.close();
        Utils::Debug::info("汇编代码已写入 test_output.s");
    } else {
        Utils::Debug::error("无法打开输出文件 test_output.s");
    }
}

int main(int argc, char **argv)
{
    parseArgs(argc, argv);
    setupDebug();

    // Utils::Debug::info("Running MIRUtils test...");
    // testMIRUtils();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    // Utils::Debug::info("Running ARM RegisterInfo test...");
    // testARMRegisterInfo();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    // Utils::Debug::info("Running ARM InstructionSet test...");
    // testARMInstructionSet();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    // 运行ARM指令和汇编打印器测试
    // Utils::Debug::info("Running ARM Instruction and AsmPrinter test...");
    // testARMInstruction();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    //Utils::Debug::info("Running MIR to Assembly test...[BEGIN]");
    //testMIRToAssembly();
    //Utils::Debug::cleanup();
    //Utils::Debug::info("Running MIR to Assembly test...[END]");
    //return EXIT_SUCCESS;

    // 原始编译器代码从这里开始
    Utils::Debug::info("SysY Compiler started");
    Utils::Debug::info("Input file: " + argInputFile);
    if (!argStopAfter.empty())
    {
        Utils::Debug::info("Stop after: " + argStopAfter);
    }
    Utils::Debug::info("IR optimization: " + string(argEnableOptimization ? "enabled" : "disabled"));

    // open the input file
    ifstream fin(argInputFile);
    if (!fin)
    {
        Utils::Debug::error("Failed to open file: " + argInputFile);
        return EXIT_FAILURE;
    }
    Utils::Debug::debug("Input file opened successfully");

    try
    {
        // parse sysy source to AST
        Utils::Debug::info("Starting lexical and syntax analysis...");
        ANTLRInputStream  input(fin);
        SysYLexer         lexer(&input);
        CommonTokenStream tokens(&lexer);
        SysYParser        parser(&tokens);
        auto              moduleAST = parser.module();
        Utils::Debug::info("AST generation completed");

        if (argStopAfter == "ast")
        {
            Utils::Debug::info("Stopping after AST generation");
            writeOutput(moduleAST->toStringTree(true));
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // visit AST to generate IR
        Utils::Debug::info("Starting IR generation...");
        SysYIRGenerator generator;
        generator.visitModule(moduleAST);
        auto moduleIR = generator.get();
        Utils::Debug::info("IR generation completed");

        if (argStopAfter == "ir")
        {
            argEnableOptimization = false;  // 明确禁用优化
            argDisableOptimization = true;
            Utils::Debug::info("Stopping after IR generation");
            ostringstream oss;
            moduleIR->print(oss);
            writeOutput(oss.str());
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // IR optimization (新增)
        if (argEnableOptimization)
        {
            Utils::Debug::info("Starting IR optimization...");
            // 实现以后再启用
            pass::IROptimizer optimizer;
            bool            optimized = optimizer.optimize(moduleIR);
            if (optimized)
            {
                 Utils::Debug::info("IR optimization completed - transformations applied");
            
            }
            else
            {
                 Utils::Debug::info("IR optimization completed - no transformations needed");
            }
        }
        else
        {
            Utils::Debug::info("IR optimization skipped (disabled)");
        }

        // emit optimized IR (新增)
        if (argStopAfter == "opt-ir")
        {
            Utils::Debug::info("Stopping after IR optimization");
            ostringstream oss;
            moduleIR->print(oss);
            writeOutput(oss.str());
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // generate MIR (Machine IR)
        if (argStopAfter == "mir")
        {
            // 🔍 添加 IR 内容验证
            DEBUG_INFO_CAT(Utils::DebugCategory::IR_TO_MIR, "验证生成的 IR 内容:");

            // ✅ 正确的遍历方式
            for (auto &funcPair : *moduleIR->getFunctions())
            {
                auto *func = funcPair.second;
                auto  basicBlocks = func->getBasicBlocks();

                DEBUG_INFO_CAT(Utils::DebugCategory::IR_TO_MIR, "函数: " + func->getName() + " 包含基本块");

                // 替换第431行附近的代码
                for (const auto &bb : basicBlocks)
                {
                    const auto &instructions = bb->getInstructions();
                    DEBUG_INFO_CAT(
                        Utils::DebugCategory::IR_TO_MIR, "  基本块: " + bb->getName() + " 有 " + std::to_string(instructions.size()) + " 条指令");

                    // ✅ 使用迭代器和计数器
                    size_t i = 1;
                    for (const auto &inst : instructions)
                    {
                        std::ostringstream oss;
                        inst->print(oss);
                        DEBUG_VERBOSE_CAT(Utils::DebugCategory::IR_TO_MIR, "    指令[" + std::to_string(i) + "]: " + oss.str());
                        ++i;
                    }
                }
            }

            // 创建MIR构建器并转换IR到MIR
            MIR::MIRBuilder builder;
            auto            machineModule = builder.lowerModule(moduleIR);

            Utils::Debug::info("MIR generation completed successfully");

            // 输出MIR表示
            writeOutput(machineModule->toString());

            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // generate assembly
        Utils::Debug::info("Starting assembly generation...");

        // 使用新的后端代码生成流程
        // 步骤1：使用MIRBuilder将IR转换为MIR
        MIR::MIRBuilder mirBuilder;
        auto machineModule = mirBuilder.lowerModule(moduleIR);
        
        if (!machineModule) {
            Utils::Debug::error("Failed to convert IR to Machine IR");
            throw std::runtime_error("MIR generation failed");
        }
        
        // 步骤2：使用ARMInstrSelect选择ARM指令
        Target::ARM::ARMInstrSelect instrSelect;
        bool changed = instrSelect.runOnModule(machineModule.get());
        Utils::Debug::info("Instruction selection " + std::string(changed ? "applied transformations" : "made no changes"));
        
        // 步骤3：使用ARMAsmPrinter生成ARM汇编代码
        std::stringstream asmStream;
        ARM::ARMAsmPrinter asmPrinter(asmStream);
        asmPrinter.printModule(machineModule.get());
        std::string asmCode = asmStream.str();
        
        // 将汇编代码写入输出文件
        std::ofstream asmOut("test_output.s");
        if (asmOut.is_open()) {
            asmOut << asmCode;
            asmOut.close();
            Utils::Debug::info("Assembly code written to test_output.s");
        } else {
            Utils::Debug::error("Failed to write assembly code to test_output.s");
        }

        Utils::Debug::info("Assembly generation completed");

        if (argStopAfter == "asm" || argStopAfter.empty())
        {
            writeOutput(asmCode);
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
    }
    catch (const exception &e)
    {
        Utils::Debug::error("Compilation failed: " + string(e.what()));
        Utils::Debug::cleanup();
        return EXIT_FAILURE;
    }
    catch (...)
    {
        Utils::Debug::error("Unknown error occurred during compilation");
        Utils::Debug::cleanup();
        return EXIT_FAILURE;
    }

    Utils::Debug::info("Compilation completed successfully");
    Utils::Debug::cleanup();
    return EXIT_SUCCESS;
}
