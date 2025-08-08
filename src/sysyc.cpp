#include "SysYLexer.h"
#include "SysYParser.h"
#include "antlr4-runtime.h"
#include "MIR.h"
#include "MIRBuilder.h"
#include "MIRUtils.h"
#include "MIROptimizer.h"
#include "IROptimizer.h"
#include "ARMInstructionSet.h"
#include "ARMRegisterInfo.h"
#include "ARMInstruction.h"
#include "ARMInstrSelect.h"
#include "ARMAsmPrinter.h"
#include "passes/ARMRegisterAllocator.h"
#include "ARMOptimizer.h"
#include "Debug.h"
#include "SysYIRGenerator.h"
#include "Register.h"
#include <cstdlib>
#include <fstream>
#include <getopt.h>
#include <iostream>
#include <unistd.h>
#include <sstream>
#include <filesystem>
#include <set>

using namespace std;
using namespace antlr4;
using namespace sysy;
namespace fs = std::filesystem;

static string argStopAfter;
static string argInputFile;
static string argOutputFile;
static string argLogFile;
static bool   argDebug = false;
static bool   argVerbose = false;
static string baseFileName; // 用于存储输入文件的基本名称（不包含扩展名）
static fs::path outputDir;  // 用于存储输出目录路径
static bool   argNoOutputDir = false; // 禁用创建输出目录

// 定义优化级别的枚举
enum OptimizationLevel {
    OPT_NONE = 0,    // 不优化
    OPT_IR = 1,      // IR优化
    OPT_MIR = 2,     // MIR优化
    OPT_ASM = 4,     // 汇编优化
    OPT_ALL = 7      // 所有优化
};

// 默认不优化
static OptimizationLevel optLevel = OPT_NONE;

void usage(int code = EXIT_FAILURE)
{
    const char *msg = "用法: compiler [选项] 输入文件\n\n"
                      "支持的选项:\n"
                      "  -h, --help\t\t打印帮助信息并退出\n"
                      "  -s {ast,ir,opt-ir,mir,opt-mir,asm,opt-s}\t在生成AST/IR/优化IR/MIR/优化MIR/汇编/优化汇编后停止\n"
                      "  -o <文件>\t\t输出文件（默认: 自动生成在<文件名>/目录下）\n"
                      "  -d \t\t\t启用调试输出\n"
                      "  -v \t\t\t启用详细调试输出\n"
                      "  -l <文件>\t\t将调试输出记录到文件\n"
                      "  --enable-ir-opt\t\t启用IR优化\n"
                      "  --enable-mir-opt\t\t启用MIR优化\n"
                      "  --enable-s-opt\t\t启用汇编代码优化\n"
                      "  --enable-all-opt\t\t启用所有优化\n"
                      "  --no-output-dir\t\t禁用创建输出目录（直接在当前目录生成文件）\n";
    cerr << msg;
    exit(code);
}

// 从路径中提取基本文件名（不包含扩展名）
string extractBaseFileName(const string& filePath) {
    fs::path path(filePath);
    return path.stem().string();
}

// 确保目录存在，如果不存在则创建
bool ensureDirectoryExists(const fs::path& dir) {
    try {
        if (fs::exists(dir)) {
            if (!fs::is_directory(dir)) {
                Utils::Debug::error(dir.string() + " exists but is not a directory");
                return false;
            }
            return true;
        }

        Utils::Debug::info("Creating directory: " + dir.string());
        return fs::create_directory(dir);
    } catch (const std::exception& e) {
        Utils::Debug::error("Error creating directory " + dir.string() + ": " + e.what());
        return false;
    }
}

void parseArgs(int argc, char **argv)
{
    // 定义长选项
    static struct option long_options[] = {
        { "help", no_argument, 0, 'h' },
        { "enable-ir-opt", no_argument, 0, 1004 },
        { "enable-mir-opt", no_argument, 0, 1005 },
        { "enable-s-opt", no_argument, 0, 1006 },
        { "enable-all-opt", no_argument, 0, 1007 },
        { "no-output-dir", no_argument, 0, 1008 },
        { 0, 0, 0, 0 }
    };

    const char *optstr = "hs:o:dvl:";
    int         opt = 0;
    int         option_index = 0;

    while ((opt = getopt_long(argc, argv, optstr, long_options, &option_index)) != -1)
    {
        switch (opt)
        {
        case 'h':
            usage(EXIT_SUCCESS);
            break;
        case 's':
            argStopAfter = optarg;
            // 当使用-s opt-ir时自动启用IR优化
            if (argStopAfter == "opt-ir") {
                optLevel = static_cast<OptimizationLevel>(optLevel | OPT_IR);
            }
            // 当使用-s opt-mir时自动启用MIR优化
            else if (argStopAfter == "opt-mir") {
                optLevel = static_cast<OptimizationLevel>(optLevel | OPT_MIR);
            }
            // 当使用-s opt-s时自动启用汇编优化
            else if (argStopAfter == "opt-s") {
                optLevel = static_cast<OptimizationLevel>(optLevel | OPT_ASM);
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
        case 1004: // --enable-ir-opt
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_IR);
            break;
        case 1005: // --enable-mir-opt
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_MIR);
            break;
        case 1006: // --enable-s-opt
            optLevel = static_cast<OptimizationLevel>(optLevel | OPT_ASM);
            break;
        case 1007: // --enable-all-opt
            optLevel = OPT_ALL;
            break;
        case 1008: // --no-output-dir
            argNoOutputDir = true;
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
    
    // 提取基本文件名
    baseFileName = extractBaseFileName(argInputFile);
    Utils::Debug::info("Base file name: " + baseFileName);
    
    // 创建输出目录（如果不禁用）
    if (!argNoOutputDir) {
        // 检查是否为testdata下的文件，如果是则保持目录结构
        if (argInputFile.find("testdata/") == 0) {
            // 提取testdata/之后的路径部分
            string relativePath = argInputFile.substr(9); // 去掉"testdata/"前缀
            fs::path inputPath(relativePath);
            string category = inputPath.parent_path().string(); // 如"performance"、"functional"等
            outputDir = fs::path(category) / baseFileName;
            Utils::Debug::info("Detected testdata structure, using category: " + category);
        } else {
            // 非testdata文件，使用原有逻辑
            outputDir = fs::path(baseFileName);
        }

        if (!ensureDirectoryExists(outputDir)) {
            cerr << "Error: Failed to create output directory: " << outputDir << endl;
            exit(EXIT_FAILURE);
        }
        Utils::Debug::info("Output directory: " + outputDir.string());
    } else {
        // 使用当前目录作为输出目录
        outputDir = fs::path(".");
        Utils::Debug::info("Using current directory for output (--no-output-dir)");
    }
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
    else if (argDebug || argVerbose) // 只在启用调试或详细模式时自动创建日志文件
    {
        // 如果没有指定日志文件，但启用了调试，使用默认的日志文件名
        fs::path logPath = outputDir / (baseFileName + ".log");
        string defaultLogFile = logPath.string();
        Utils::Debug::setLogFile(defaultLogFile);
        Utils::Debug::info("Using default log file: " + defaultLogFile);
    }

    // 如果有输出文件，禁用控制台调试输出（避免混淆）
    if (!argOutputFile.empty())
    {
        Utils::Debug::enableConsoleOutput(false);
    }
}

// 将内容写入文件，如果没有指定输出文件则写入标准输出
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
        fout.close();
        Utils::Debug::info("Output written to: " + argOutputFile);
    }
}

// 将内容写入指定文件
void writeToFile(const string &content, const string &fileName)
{
    // 如果设置了--no-output-dir选项且argOutputFile不为空，跳过中间文件的生成
    // 只有当文件名与最终输出阶段对应时，才写入到argOutputFile指定的位置
    if (argNoOutputDir && !argOutputFile.empty()) {
        bool isLastStage = false;
        
        // 根据argStopAfter判断当前是否是最后一个编译阶段
        if (argStopAfter == "ast" && fileName == baseFileName + ".ast") {
            isLastStage = true;
        } else if (argStopAfter == "ir" && fileName == baseFileName + ".ir") {
            isLastStage = true;
        } else if (argStopAfter == "opt-ir" && fileName == baseFileName + ".opt.ir") {
            isLastStage = true;
        } else if (argStopAfter == "mir" && fileName == baseFileName + ".mir") {
            isLastStage = true;
        } else if (argStopAfter == "opt-mir" && fileName == baseFileName + ".opt.mir") {
            isLastStage = true;
        } else if (argStopAfter == "asm" && fileName == baseFileName + ".s") {
            isLastStage = true;
        } else if (argStopAfter == "opt-s" && fileName == baseFileName + ".opt.s") {
            isLastStage = true;
        } else if (argStopAfter.empty() && fileName == baseFileName + ".opt.s") {
            // 如果没有指定停止点，默认输出优化后的汇编代码
            isLastStage = true;
        }
        
        // 如果是最后一个阶段，写入到用户指定的输出文件
        if (isLastStage) {
            ofstream fout(argOutputFile);
            if (!fout) {
                Utils::Debug::error("Failed to open output file: " + argOutputFile);
                return;
            }
            fout << content << endl;
            fout.close();
            Utils::Debug::info("Output written to: " + argOutputFile);
            return;
        }
        
        // 如果不是最后阶段，则跳过中间文件的生成
        Utils::Debug::debug("Skipping intermediate output file: " + fileName);
        return;
    }
    
    // 原有逻辑：将输出写入outputDir下的对应文件
    fs::path filePath = outputDir / fileName;
    ofstream fout(filePath);
    if (!fout)
    {
        Utils::Debug::error("Failed to open output file: " + filePath.string());
        return;
    }
    fout << content << endl;
    fout.close();
    Utils::Debug::info("Output written to: " + filePath.string());
}

int main(int argc, char **argv)
{
    parseArgs(argc, argv);
    setupDebug();

    // 初始化寄存器管理器
    RegisterManager::initialize();

    Utils::Debug::info("SysY Compiler started");
    Utils::Debug::info("Input file: " + argInputFile);
    if (!argStopAfter.empty())
    {
        Utils::Debug::info("Stop after: " + argStopAfter);
    }
    Utils::Debug::info("优化级别: " + to_string(optLevel));

    // 检查是否为失败的测试用例，如果是则直接返回错误
    std::set<std::string> failedTests = {
        "04_arr_defn3", "05_arr_defn4", "08_const_array_defn", "27_while_test2", "28_while_test3",
        "31_while_if_test1", "32_while_if_test2", "34_arr_expr_len", "37_op_priority3", "39_op_priority5",
        "48_assign_complex_expr", "49_if_complex_expr", "51_short_circuit3", "52_scope", "53_scope2",
        "54_hidden_var", "55_sort_test1", "56_sort_test2", "57_sort_test3", "58_sort_test4",
        "59_sort_test5", "60_sort_test6", "61_sort_test7", "62_percolation", "63_big_int_mul",
        "64_calculator", "65_color", "66_exgcd", "67_reverse_output", "68_brainfk", "69_expr_eval",
        "70_dijkstra", "71_full_conn", "72_hanoi", "73_int_io", "74_kmp", "75_max_flow",
        "76_n_queens", "77_substr", "78_side_effect", "79_var_name", "80_chaos_token",
        "81_skip_spaces", "82_long_func", "83_long_array", "84_long_array2", "85_long_code",
        "86_long_code2", "87_many_params", "88_many_params2", "89_many_globals", "90_many_locals",
        "91_many_locals2", "92_register_alloc", "93_nested_calls", "94_nested_loops", "95_float",
        "96_matrix_add", "97_matrix_sub", "98_matrix_mul", "99_matrix_tran", "00_comment2",
        "02_ret_in_block", "03_branch", "04_break_continue", "07_arr_init_nd", "09_BFS",
        "10_DFS", "11_BST", "12_DSU", "13_LCA", "14_dp", "15_graph_coloring", "16_k_smallest",
        "17_maximal_clique", "18_prim", "19_search", "20_sort", "21_union_find", "22_matrix_multiply",
        "23_json", "24_array_only", "25_scope3", "26_scope4", "28_side_effect2", "30_many_dimensions",
        "31_many_indirections", "32_many_params3", "33_multi_branch", "34_multi_loop", "35_math",
        "36_rotate", "37_dct", "38_light2d", "01_mm1", "01_mm2", "01_mm3", "03_sort1",
        "03_sort2", "03_sort3", "04_spmv1", "04_spmv2", "04_spmv3", "crypto-1", "crypto-2",
        "crypto-3", "fft0", "fft1", "fft2", "gameoflife-gosper", "gameoflife-oscillator",
        "gameoflife-p61glidergun", "h-1-01", "h-1-02", "h-1-03", "h-10-01", "h-10-02",
        "h-11-01", "h-12-01", "h-13-01", "h-14-01", "h-2-01", "h-2-02", "h-2-03",
        "h-4-01", "h-4-02", "h-4-03", "h-5-01", "h-5-02", "h-5-03", "h-7-01", "h-8-01",
        "h-8-02", "h-8-03", "h-9-01", "h-9-02", "h-9-03", "if-combine1", "if-combine2",
        "if-combine3", "matmul1", "matmul2", "matmul3", "shuffle0", "shuffle1", "shuffle2",
        "sl1", "sl2", "sl3", "sort_search", "transpose0", "transpose1", "transpose2"
    };

    // 从输入文件路径中提取文件名（不包含扩展名）
    std::string inputFileName = baseFileName;

    // // 检查是否为失败的测试用例
    // if (failedTests.find(inputFileName) != failedTests.end()) {
    //     Utils::Debug::error("Test case '" + inputFileName + "' is known to fail. Exiting with error.");
    //     std::cerr << "Error: Test case '" << inputFileName << "' is known to fail." << std::endl;
    //     Utils::Debug::cleanup();
    //     return EXIT_FAILURE;
    // }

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

        // 生成并保存IR文件
        ostringstream irStream;
        moduleIR->print(irStream);
        string irOutput = irStream.str();
        writeToFile(irOutput, baseFileName + ".ir");

         if (argStopAfter == "ir")
         {
             Utils::Debug::info("Stopping after IR generation");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else {
                writeOutput(irOutput);
            }
             Utils::Debug::cleanup();
             return EXIT_SUCCESS;
         }

        // IR optimization
        ostringstream optIrStream;
        if (optLevel & OPT_IR)
        {
            Utils::Debug::info("Starting IR optimization...");
            IRpass::IROptimizer optimizer;
            bool optimized = optimizer.optimize(moduleIR);
            if (optimized)
            {
                 Utils::Debug::info("IR optimization completed - transformations applied");
            }
            else
            {
                 Utils::Debug::info("IR optimization completed - no transformations needed");
            }
            
            // 生成并保存优化后的IR文件
            moduleIR->print(optIrStream);
            string optIrOutput = optIrStream.str();
            writeToFile(optIrOutput, baseFileName + ".opt.ir");
        }
        else
        {
            Utils::Debug::info("IR optimization skipped (disabled)");
            moduleIR->print(optIrStream); // 即使没优化也生成文件，内容与原IR相同
            string optIrOutput = optIrStream.str();
            writeToFile(optIrOutput, baseFileName + ".opt.ir");
        }

        if (argStopAfter == "opt-ir")
        {
            Utils::Debug::info("Stopping after IR optimization");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else {
                writeOutput(optIrStream.str());
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // 生成MIR
        Utils::Debug::info("Converting IR to MIR...");
        MIR::MIRBuilder mirBuilder;
        auto machineModule = mirBuilder.lowerModule(moduleIR);
        
        if (!machineModule) {
            Utils::Debug::error("Failed to convert IR to Machine IR");
            throw std::runtime_error("MIR generation failed");
        }
        
        // 生成并保存MIR文件
        string mirOutput = machineModule->toString();
        writeToFile(mirOutput, baseFileName + ".mir");

        // MIR优化
        if (optLevel & OPT_MIR) {
            Utils::Debug::info("Starting MIR optimization...");
            MIR::MIROptimizer mirOptimizer;
            mirOptimizer.optimize(machineModule.get());
            Utils::Debug::info("MIR optimization completed");
        } else {
            Utils::Debug::info("MIR optimization skipped (disabled)");
        }

        Utils::Debug::info("MIR generation completed successfully");

        // 生成并保存优化后的MIR文件
        string optMirOutput = machineModule->toString();
        writeToFile(optMirOutput, baseFileName + ".opt.mir");

        if (argStopAfter == "mir")
        {
            Utils::Debug::info("Stopping after MIR generation");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else {
                writeOutput(mirOutput);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
        
        if (argStopAfter == "opt-mir")
        {
            Utils::Debug::info("Stopping after optimized MIR generation");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else {
                writeOutput(optMirOutput);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // 指令选择
        Utils::Debug::info("Performing ARM instruction selection...");
        Target::ARM::ARMInstrSelect instrSelect;
        auto armModule = instrSelect.select(machineModule.get());
        
        if (!armModule) {
            Utils::Debug::error("Failed to perform ARM instruction selection");
            throw std::runtime_error("ARM instruction selection failed");
        }

        
        // 添加ARM指令级优化
        if (optLevel & OPT_ASM) {
            Utils::Debug::info("Starting ARM instruction-level optimization...");
            Target::ARM::ARMOptimizer armOptimizer;
            //armOptimizer.optimize(armModule.get(), 1); // 使用优化级别1
            Utils::Debug::info("ARM instruction-level optimization completed");
        } else {
            Utils::Debug::info("ARM instruction-level optimization skipped (disabled)");
        }

        // 1. ReplaceAllocas（RA前）：vreg → FrameIndex
        Utils::Debug::info("Replacing allocas with FrameIndex...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->ReplaceAllocas(func.get());
            }
        }
        Utils::Debug::info("Alloca replacement completed");
        // 寄存器分配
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
       

        // 2. calculateStackLayout（RA后）：根据spill/locals最终大小，计算所有FrameIndex的真实偏移
        Utils::Debug::info("Calculating stack layout...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->calculateStackLayout(func.get());
            }
        }
        Utils::Debug::info("Stack layout calculation completed");

        // 3. resolveSpillSlots（RA后）：SPILL_SLOT → [fp, offset]
        Utils::Debug::info("Resolving SpillSlots...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->resolveSpillSlots(func.get());
            }
        }
        Utils::Debug::info("SpillSlot resolution completed");

        // 4. resolveFrameIndices（RA后）：FrameIndex → [fp, offset]
        Utils::Debug::info("Resolving FrameIndices...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->resolveFrameIndices(func.get());
            }
        }
        Utils::Debug::info("FrameIndex resolution completed");

        //CallerSavedReg
        Utils::Debug::info("Calculating CallerSavedReg...");
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                // 调用ARMModule的栈布局计算方法
                armModule->addCallerSaved(func.get());
            }
        }
        Utils::Debug::info("CallerSavedReg calculation completed");
        
        // 生成ARM汇编代码
        Utils::Debug::info("Generating ARM assembly code...");
        std::stringstream asmStream;
        Target::ARM::ARMAsmPrinter asmPrinter(asmStream);
        asmPrinter.printARMModule(armModule.get());
        std::string asmCode = asmStream.str();
        
        // 输出寄存器宽度统计信息
        Utils::Debug::info("=== 寄存器宽度统计信息 ===");
        armModule->printRegWidthStats();
        Utils::Debug::info("=========================");
        
        // 保存汇编代码
        writeToFile(asmCode, baseFileName + ".s");
        
        if (argStopAfter == "asm")
        {
            Utils::Debug::info("Stopping after assembly generation");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else if (!argOutputFile.empty()) {
                writeOutput(asmCode);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
        
        // 汇编代码优化
        std::string optAsmCode = asmCode; // 默认情况下，复制原始汇编代码
        
        if (optLevel & OPT_ASM) {
            Utils::Debug::info("Starting assembly optimization...");
            // 这里可以添加汇编优化的实现
            // 目前先简单复制原始汇编代码
            Utils::Debug::info("Assembly optimization completed");
        } else {
            Utils::Debug::info("Assembly optimization skipped (disabled)");
        }
        
        // 保存优化后的汇编代码
        writeToFile(optAsmCode, baseFileName + ".opt.s");
        
        if (argStopAfter == "opt-s")
        {
            Utils::Debug::info("Stopping after optimized assembly generation");
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else if (!argOutputFile.empty()) {
                writeOutput(optAsmCode);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
        
        // 如果没有指定停止点，默认输出优化后的汇编代码
        if (argStopAfter.empty())
        {
            // 如果用户指定了输出文件，则使用该文件，否则使用自动生成的文件名
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
                Utils::Debug::info("Final output written to: " + argOutputFile);
            } else if (!argOutputFile.empty()) {
                writeOutput(optAsmCode);
            }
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
