#include "SysYLexer.h"
#include "SysYParser.h"
#include "antlr4-runtime.h"
#include "backend/Backend.h"
#include "codegen/MIR.h"
#include "codegen/MIRBuilder.h"
#include "codegen/MIRUtils.h"
#include "ir/IROptimizer.h"
#include "target/arm/ARMInstructionSet.h"
#include "utils/Debug.h"
#include "visitor/SysYIRGenerator.h"
#include <cstdlib>
#include <fstream>
#include <getopt.h>
#include <iostream>
#include <unistd.h>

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
    Utils::Debug::info("Type sizes:");
    Utils::Debug::info("  Integer: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Integer)) + " bytes");
    Utils::Debug::info("  Float: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Float)) + " bytes");
    Utils::Debug::info("  Pointer: " + std::to_string(MIR::TypeConverter::getTypeSize(MIR::VRegType::Pointer)) + " bytes");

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

void testARMInstructionSet()
{
    // 初始化指令集
    ARM::ARMInstructionSet::initialize();

    // 创建一些指令示例

    // 1. 数据处理指令：add r0, r1, #10
    auto addInst = ARM::ARMInstructionSet::createDataProcessing(
        ARM::InstructionType::ADD, ARM::Register::R0, ARM::Register::R1, std::make_unique<ARM::ImmediateOperand>(10));
    std::cout << addInst->toString() << std::endl;

    // 2. 内存访问指令：ldr r2, [r3, #4]
    auto memOp = std::make_unique<ARM::MemoryOperand>(ARM::Register::R3, std::make_unique<ARM::ImmediateOperand>(4));
    auto ldrInst = ARM::ARMInstructionSet::createMemoryAccess(ARM::InstructionType::LDR, ARM::Register::R2, std::move(memOp));
    std::cout << ldrInst->toString() << std::endl;

    // 3. 条件分支指令：beq loop_start
    auto branchInst = ARM::ARMInstructionSet::createBranch(ARM::InstructionType::B, "loop_start", ARM::ConditionCode::EQ);
    std::cout << branchInst->toString() << std::endl;

    // 4. 带移位的指令：add r0, r1, r2, lsl #2
    auto shiftOp = std::make_unique<ARM::ShiftOperand>(ARM::Register::R2, ARM::ShiftType::LSL, std::make_unique<ARM::ImmediateOperand>(2));
    auto shiftInst
        = ARM::ARMInstructionSet::createDataProcessing(ARM::InstructionType::ADD, ARM::Register::R0, ARM::Register::R1, std::move(shiftOp));
    std::cout << shiftInst->toString() << std::endl;

    // 5. 寄存器列表指令：stm r13!, {r0-r3, r12, lr}
    std::vector<ARM::Register> regList
        = { ARM::Register::R0, ARM::Register::R1, ARM::Register::R2, ARM::Register::R3, ARM::Register::R12, ARM::Register::LR };
    auto stmInst = std::make_unique<ARM::Instruction>(ARM::InstructionType::STM);
    auto memOpWB = std::make_unique<ARM::MemoryOperand>(ARM::Register::SP, nullptr, true, true);
    stmInst->addOperand(std::move(memOpWB));
    stmInst->addOperand(std::make_unique<ARM::RegisterListOperand>(regList));
    std::cout << stmInst->toString() << std::endl;

    // 6. 多寄存器加载指令：ldm r13!, {r0-r3, r12, lr}
    auto ldmInst = std::make_unique<ARM::Instruction>(ARM::InstructionType::LDM);
    auto memOpWB2 = std::make_unique<ARM::MemoryOperand>(ARM::Register::SP, nullptr, true, true);
    ldmInst->addOperand(std::move(memOpWB2));
    ldmInst->addOperand(std::make_unique<ARM::RegisterListOperand>(regList));
    std::cout << ldmInst->toString() << std::endl;

    // 7. 乘法指令：mul r0, r1, r2
    auto mulInst = ARM::ARMInstructionSet::createDataProcessing(
        ARM::InstructionType::MUL, ARM::Register::R0, ARM::Register::R1, std::make_unique<ARM::RegisterOperand>(ARM::Register::R2));
    std::cout << mulInst->toString() << std::endl;

    // 8. 比较指令：cmp r0, #5
    auto cmpInst = ARM::ARMInstructionSet::createDataProcessing(ARM::InstructionType::CMP,
        ARM::Register::INVALID_REG, // CMP指令不需要目标寄存器
        ARM::Register::R0, std::make_unique<ARM::ImmediateOperand>(5));
    std::cout << cmpInst->toString() << std::endl;

    // 9. 函数调用：bl function_name
    auto callInst = ARM::ARMInstructionSet::createBranch(ARM::InstructionType::BL, "function_name", ARM::ConditionCode::AL);
    std::cout << callInst->toString() << std::endl;

    // 10. 字节加载指令：ldrb r0, [r1, #1]
    auto byteMemOp = std::make_unique<ARM::MemoryOperand>(ARM::Register::R1, std::make_unique<ARM::ImmediateOperand>(1));
    auto ldrbInst = ARM::ARMInstructionSet::createMemoryAccess(ARM::InstructionType::LDR, ARM::Register::R0, std::move(byteMemOp));
    std::cout << ldrbInst->toString() << std::endl;
}

int main(int argc, char **argv)
{
    parseArgs(argc, argv);
    setupDebug();
    /*
        Utils::Debug::info("Running MIRUtils test...");
        testMIRUtils();
        Utils::Debug::cleanup();
        return EXIT_SUCCESS;
    */

    /*Utils::Debug::info("Running ARMInstructionSet test...");
    testARMInstructionSet();
    Utils::Debug::cleanup();
    Utils::Debug::info("Running ARMInstructionSet test completed");
    return EXIT_SUCCESS;*/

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
            // IR::IROptimizer optimizer;
            // bool            optimized = optimizer.optimize(moduleIR);
            // if (optimized)
            // {
            //     Utils::Debug::info("IR optimization completed - transformations applied");
            // }
            // else
            // {
            //     Utils::Debug::info("IR optimization completed - no transformations needed");
            // }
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

        // 暂时使用原来的代码生成器，直到新后端实现
        CodeGen codegen(moduleIR);
        string  asmCode = codegen.code_gen();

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
