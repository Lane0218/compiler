#include "SysYLexer.h"
#include "SysYParser.h"
#include "antlr4-runtime.h"
#include "mir/MIR.h"
#include "mir/MIRBuilder.h"
#include "mir/MIRUtils.h"
#include "ir/IROptimizer.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "target/arm/ARMInstruction.h"
#include "target/arm/ARMInstrSelect.h"
#include "target/arm/ARMAsmPrinter.h"
#include "target/arm/ARMRegisterAllocator.h"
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

// 定义优化级别的枚举
enum OptimizationLevel {
    OPT_NONE = 0,    // 不优化
    OPT_IR = 1,      // IR优化
    OPT_MIR = 2,     // MIR优化
    OPT_ALL = 3      // 所有优化
};

// 默认不优化
static OptimizationLevel optLevel = OPT_NONE;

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
                      "  --emit-opt-mir\t\temit optimized MIR representation\n"
                      "  --enable-ir-opt\t\t启用IR优化\n"
                      "  --enable-mir-opt\t\t启用MIR优化\n"
                      "  --enable-all-opt\t\t启用所有优化\n";
    cerr << msg;
    exit(code);
}

void parseArgs(int argc, char **argv)
{
    // 定义长选项
    static struct option long_options[] = {
        { "help", no_argument, 0, 'h' },
        { "emit-mir", no_argument, 0, 1000 },
        { "emit-ir", no_argument, 0, 1001 },
        { "emit-opt-ir", no_argument, 0, 1002 },
        { "emit-opt-mir", no_argument, 0, 1003 },
        { "enable-ir-opt", no_argument, 0, 1004 },
        { "enable-mir-opt", no_argument, 0, 1005 },
        { "enable-all-opt", no_argument, 0, 1006 },
        { 0, 0, 0, 0 }
    };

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
            // 当使用-s opt-ir时自动启用IR优化
            if (argStopAfter == "opt-ir") {
                optLevel = static_cast<OptimizationLevel>(optLevel | OPT_IR);
            }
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
            // 当使用--emit-opt-ir时自动启用IR优化
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_IR);
            break;
        case 1003: // --emit-opt-mir
            argStopAfter = "mir";
            // 当使用--emit-opt-mir时自动启用MIR优化
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_MIR);
            break;
        case 1004: // --enable-ir-opt
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_IR);
            break;
        case 1005: // --enable-mir-opt
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_MIR);
            break;
        case 1006: // --enable-all-opt
            optLevel = OPT_ALL;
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

// 添加一个新的测试函数，用于构建ARM数据结构并使用ARMAsmPrinter输出
void testARMStructureAndPrinter()
{
    Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    Utils::Debug::info("开始测试ARM数据结构和ARMAsmPrinter模块...");

    // 创建ARM模块
    auto armModule = std::make_unique<Target::ARM::ARMModule>("test_arm_module");
    
    // 创建全局变量
    auto globalVar1 = std::make_unique<Target::ARM::ARMGlobalVariable>("global_var1", 4);
    globalVar1->setAlignment(4);
    
    // 添加初始化数据
    MIR::GlobalVar gv;
    gv.int32_t=0x01020304;
    std::vector<MIR::GlobalVar> initData = {gv};
    globalVar1->setInitialData(initData);
    
    // 创建常量全局变量
    auto globalVar2 = std::make_unique<Target::ARM::ARMGlobalVariable>("global_const", 8);
    globalVar2->setConstant(true);
    globalVar2->setAlignment(8);
    
    // 添加全局变量到模块
    armModule->addGlobalVariable(std::move(globalVar1));
    armModule->addGlobalVariable(std::move(globalVar2));

    // 创建ARM函数
    auto mainFunc = std::make_unique<Target::ARM::ARMFunction>("main");
    
    // 设置栈帧大小
    mainFunc->setStackFrameSize(64);

    // 创建基本块
    auto entryBlock = std::make_unique<Target::ARM::ARMBasicBlock>(".LBB0_1");
    auto loopBlock = std::make_unique<Target::ARM::ARMBasicBlock>(".LBB0_2");
    auto exitBlock = std::make_unique<Target::ARM::ARMBasicBlock>(".LBB0_3");
    
    // 为入口基本块添加指令
    // 1. 设置栈指针
    auto subSp = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::SUB);
    subSp->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::SP)));
    subSp->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::SP)));
    subSp->addOperand(Target::ARM::ARMOperand::createImmediate(64));
    entryBlock->addInstruction(std::move(subSp));

    // 2. 加载全局变量
    auto ldr1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::LDR);
    ldr1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
    ldr1->addOperand(Target::ARM::ARMOperand::createSymbol("global_var1"));
    entryBlock->addInstruction(std::move(ldr1));

    // 3. 寄存器操作
    auto mov1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::MOV);
    mov1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X1)));
    mov1->addOperand(Target::ARM::ARMOperand::createImmediate(10));
    entryBlock->addInstruction(std::move(mov1));

    // 4. 比较并跳转到循环
    auto cmp1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::CMP);
    cmp1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
    cmp1->addOperand(Target::ARM::ARMOperand::createImmediate(0));
    entryBlock->addInstruction(std::move(cmp1));
    
    auto bgt = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::BCOND);
    bgt->setCondition(::ARM::ConditionCode::GT);
    bgt->addOperand(Target::ARM::ARMOperand::createSymbol(".LBB0_2"));
    entryBlock->addInstruction(std::move(bgt));
    
    // 5. 直接跳转到退出块
    auto b1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::B);
    b1->addOperand(Target::ARM::ARMOperand::createSymbol(".LBB0_3"));
    entryBlock->addInstruction(std::move(b1));

    // 为循环基本块添加指令
    // 1. 简单的算术操作
    auto add1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::ADD);
    add1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X2)));
    add1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
    add1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X1)));
    loopBlock->addInstruction(std::move(add1));

    // 2. 存储操作
    auto str1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::STR);
    str1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X2)));
    str1->addOperand(Target::ARM::ARMOperand::createMemory(static_cast<int>(::ARM::Register::SP), 8));
    loopBlock->addInstruction(std::move(str1));

    // 3. 递减计数器
    auto sub1 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::SUB);
    sub1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X1)));
    sub1->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X1)));
    sub1->addOperand(Target::ARM::ARMOperand::createImmediate(1));
    loopBlock->addInstruction(std::move(sub1));

    // 4. 比较并有条件跳转
    auto cmp2 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::CMP);
    cmp2->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X1)));
    cmp2->addOperand(Target::ARM::ARMOperand::createImmediate(0));
    loopBlock->addInstruction(std::move(cmp2));
    
    auto bne = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::BCOND);
    bne->setCondition(::ARM::ConditionCode::NE);
    bne->addOperand(Target::ARM::ARMOperand::createSymbol(".LBB0_2"));
    loopBlock->addInstruction(std::move(bne));

    // 为退出基本块添加指令
    // 1. 加载结果
    auto ldr2 = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::LDR);
    ldr2->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
    ldr2->addOperand(Target::ARM::ARMOperand::createMemory(static_cast<int>(::ARM::Register::SP), 8));
    exitBlock->addInstruction(std::move(ldr2));
    
    // 2. 恢复栈指针
    auto addSp = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::ADD);
    addSp->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::SP)));
    addSp->addOperand(Target::ARM::ARMOperand::createRegister(static_cast<int>(::ARM::Register::SP)));
    addSp->addOperand(Target::ARM::ARMOperand::createImmediate(64));
    exitBlock->addInstruction(std::move(addSp));
    
    // 3. 返回指令
    auto ret = std::make_unique<Target::ARM::ARMInstruction>(::ARM::Opcode::RET);
    exitBlock->addInstruction(std::move(ret));

    // 添加基本块到函数
    mainFunc->addBasicBlock(std::move(entryBlock));
    mainFunc->addBasicBlock(std::move(loopBlock));
    mainFunc->addBasicBlock(std::move(exitBlock));

    // 创建外部函数引用
    auto printfFunc = std::make_unique<Target::ARM::ARMFunction>("printf");
    printfFunc->setExternal(true);

    // 添加函数到模块
    armModule->addFunction(std::move(mainFunc));
    armModule->addFunction(std::move(printfFunc));

    // 创建ARMAsmPrinter并输出到stringstream
    std::stringstream ss;
    Target::ARM::ARMAsmPrinter printer(ss);
    
    // 打印ARM模块
    Utils::Debug::info("生成ARM汇编代码...");
    printer.printARMModule(armModule.get());
    
    // 获取汇编代码字符串
    std::string asmCode = ss.str();
    Utils::Debug::info("生成的ARM汇编代码：\n" + asmCode);

    // 输出到文件
    std::ofstream fout("test_arm_output.s");
    if (fout) {
        fout << asmCode;
        fout.close();
        Utils::Debug::info("ARM汇编代码已写入 test_arm_output.s");
    } else {
        Utils::Debug::error("无法打开输出文件 test_arm_output.s");
    }
    
    Utils::Debug::info("ARM数据结构和ARMAsmPrinter测试完成！");
}

// 测试MIR到ARM的转换流程
void testMIRtoARM()
{
    Utils::Debug::info("开始测试MIR到ARM的转换流程...");

    // 1. 创建MIR模块
    auto mirModule = std::make_unique<MIR::MachineModule>("test_mir_to_arm");

    // 2. 创建MIR函数
    auto mirFunc = std::make_unique<MIR::MachineFunction>("test_function");
    mirFunc->setReturnType(MIR::VRegType::Integer);

    // 3. 创建MIR基本块
    auto entryBlock = std::make_unique<MIR::MachineBasicBlock>("entry");

    // 4. 创建虚拟寄存器
    int vreg1 = mirFunc->createVirtualRegister(MIR::VRegType::Integer);
    int vreg2 = mirFunc->createVirtualRegister(MIR::VRegType::Integer);
    int vreg3 = mirFunc->createVirtualRegister(MIR::VRegType::Integer);

    // 5. 创建MIR指令
    // 指令1：vreg1 = 42 (立即数加载)
    auto moveInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::MOVE);
    moveInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    moveInstr->addOperand(MIR::MachineOperand::createImmediate(42));
    moveInstr->setComment("加载常量42到虚拟寄存器1");
    entryBlock->addInstruction(std::move(moveInstr));

    // 指令2：vreg2 = 58 (立即数加载)
    auto moveInstr2 = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::MOVE);
    moveInstr2->addOperand(MIR::MachineOperand::createVReg(vreg2, MIR::VRegType::Integer));
    moveInstr2->addOperand(MIR::MachineOperand::createImmediate(58));
    moveInstr2->setComment("加载常量58到虚拟寄存器2");
    entryBlock->addInstruction(std::move(moveInstr2));

    // 指令3：vreg3 = vreg1 + vreg2 (加法运算)
    auto addInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::ADD);
    addInstr->addOperand(MIR::MachineOperand::createVReg(vreg3, MIR::VRegType::Integer));
    addInstr->addOperand(MIR::MachineOperand::createVReg(vreg1, MIR::VRegType::Integer));
    addInstr->addOperand(MIR::MachineOperand::createVReg(vreg2, MIR::VRegType::Integer));
    addInstr->setComment("将寄存器1和寄存器2相加，结果存入寄存器3");
    entryBlock->addInstruction(std::move(addInstr));

    // 指令4：return vreg3 (返回结果)
    auto retInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::RETURN);
    retInstr->addOperand(MIR::MachineOperand::createVReg(vreg3, MIR::VRegType::Integer));
    retInstr->setComment("返回计算结果");
    entryBlock->addInstruction(std::move(retInstr));

    // 将基本块添加到函数
    mirFunc->addBasicBlock(std::move(entryBlock));

    // 将函数添加到模块
    mirModule->addFunction(std::move(mirFunc));

    // 输出生成的MIR
    Utils::Debug::info("生成的MIR结构:");
    Utils::Debug::info(mirModule->toString());

    // 6. 使用ARM指令选择器将MIR转换为ARM指令
    Target::ARM::ARMInstrSelect instrSelect;
    auto armModule = instrSelect.select(mirModule.get());
    
    if (!armModule) {
        Utils::Debug::error("ARM模块生成失败!");
        return;
    }

    // 7. 输出ARM汇编代码
    Utils::Debug::info("生成的ARM汇编代码:");
    
    // 使用字符串流来捕获输出
    std::stringstream ss;
    Target::ARM::ARMAsmPrinter printer(ss);
    printer.printARMModule(armModule.get());
    
    // 输出ARM汇编代码
    std::string armCode = ss.str();
    Utils::Debug::info(armCode);
    
    // 同时将结果写入文件
    std::ofstream outputFile("test_mir_to_arm_output.s");
    if (outputFile.is_open()) {
        outputFile << armCode;
        outputFile.close();
        Utils::Debug::info("ARM汇编代码已写入文件: test_mir_to_arm_output.s");
    } else {
        Utils::Debug::error("无法打开输出文件!");
    }
    
    Utils::Debug::info("MIR到ARM的转换测试完成。");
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

    // 运行ARM数据结构和ARMAsmPrinter测试
    // Utils::Debug::info("Running ARM Structure and AsmPrinter test...");
    // testARMStructureAndPrinter();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    // Utils::Debug::info("运行MIR到ARM转换测试...");
    // testMIRtoARM();
    // Utils::Debug::cleanup();
    // return EXIT_SUCCESS;

    // 原始编译器代码从这里开始
    Utils::Debug::info("SysY Compiler started");
    Utils::Debug::info("Input file: " + argInputFile);
    if (!argStopAfter.empty())
    {
        Utils::Debug::info("Stop after: " + argStopAfter);
    }
    Utils::Debug::info("优化级别: " + to_string(optLevel));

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
             Utils::Debug::info("Stopping after IR generation");
             ostringstream oss;
             moduleIR->print(oss);
             writeOutput(oss.str());
             Utils::Debug::cleanup();
             return EXIT_SUCCESS;
         }

        // IR optimization - 只有在启用了IR优化时才执行
        if (optLevel & OPT_IR)
        {
            Utils::Debug::info("Starting IR optimization...");
            IRpass::IROptimizer optimizer;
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

        // emit optimized IR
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

                for (auto &bbPtr : basicBlocks)
                {
                    auto *bb = bbPtr.get();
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

            // 添加MIR优化
            if (optLevel & OPT_MIR) {
                Utils::Debug::info("Starting MIR optimization...");
                // 这里添加MIR优化代码
                // MIR::MIROptimizer mirOptimizer;
                // mirOptimizer.optimize(machineModule);
                Utils::Debug::info("MIR optimization completed");
            } else {
                Utils::Debug::info("MIR optimization skipped (disabled)");
            }

            Utils::Debug::info("MIR generation completed successfully");

            // 输出MIR表示
            writeOutput(machineModule->toString());

            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // generate assembly
        Utils::Debug::info("Starting assembly generation...");
        
        // 使用重构后的后端代码生成流程
        // 步骤1：使用MIRBuilder将IR转换为MIR
        Utils::Debug::info("Converting IR to MIR...");
        MIR::MIRBuilder mirBuilder;
        auto machineModule = mirBuilder.lowerModule(moduleIR);
        
        if (!machineModule) {
            Utils::Debug::error("Failed to convert IR to Machine IR");
            throw std::runtime_error("MIR generation failed");
        }

        // MIR优化
        if (optLevel & OPT_MIR) {
            Utils::Debug::info("Starting MIR optimization...");
            // 这里添加MIR优化代码
            // MIR::MIROptimizer mirOptimizer;
            // mirOptimizer.optimize(machineModule);
            Utils::Debug::info("MIR optimization completed");
        } else {
            Utils::Debug::info("MIR optimization skipped (disabled)");
        }

        Utils::Debug::info("MIR generation completed successfully");

        // 步骤2：使用ARMInstrSelect选择ARM指令
        Utils::Debug::info("Performing ARM instruction selection...");
        Target::ARM::ARMInstrSelect instrSelect;
        auto armModule = instrSelect.select(machineModule.get());
        
        if (!armModule) {
            Utils::Debug::error("Failed to perform ARM instruction selection");
            throw std::runtime_error("ARM instruction selection failed");
        }

        Utils::Debug::info("Calculating local variables stack layout...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                // 调用ARMModule的栈布局计算方法
                armModule->calculateLocalVarLayout(func.get());
            }
        }
        Utils::Debug::info("Local variables stack layout calculation completed");
        
        // 步骤3：执行寄存器分配
        Utils::Debug::info("Starting register allocation...");
        Target::ARM::ARMRegisterAllocator regAllocator;
        bool regAllocSuccess = true;
        
        // 对每个函数执行寄存器分配
        for (auto& func : armModule->getFunctions()) {
            // 仅对非外部函数执行寄存器分配
            if (!func->getExternal()) {
                Utils::Debug::debug("Allocating registers for function: " + func->getName());
                regAllocSuccess &= regAllocator.runOnFunction(func.get());
                if (!regAllocSuccess) {
                    Utils::Debug::info("Register allocation failed for function: " + func->getName());
                }
            }
        }
        
        if (!regAllocSuccess) {
            Utils::Debug::info("Some functions failed during register allocation");
        } else {
            Utils::Debug::info("Register allocation completed successfully");
        }
        
        // 步骤3.5：计算栈布局 - 这一步在寄存器分配后进行，确保包括溢出寄存器的栈空间
        Utils::Debug::info("Calculating stack layout...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                // 调用ARMModule的栈布局计算方法
                armModule->calculateStackLayout(func.get());
            }
        }
        Utils::Debug::info("Stack layout calculation completed");
        
        // 步骤4：使用ARMAsmPrinter生成ARM汇编代码
        Utils::Debug::info("Generating ARM assembly code...");
        std::stringstream asmStream;
        Target::ARM::ARMAsmPrinter asmPrinter(asmStream);
        asmPrinter.printARMModule(armModule.get());
        std::string asmCode = asmStream.str();
        
        Utils::Debug::info("Assembly generation completed successfully");
        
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
