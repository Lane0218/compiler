#include "SysYLexer.h"
#include "SysYParser.h"
#include "antlr4-runtime.h"
#include "MIR.h"
#include "MIRBuilder.h"
#include "MIRUtils.h"
#include "MIROptimizer.h"
#include "IROptimizer.h"
#include "ARMInstructionSet.h"
#include "ARMInstruction.h"
#include "ARMInstrSelect.h"
#include "ARMAsmPrinter.h"
#include "passes/ARMRegisterAllocator.h"
#include "ARMOptimizationManager.h"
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
        case 'v':
            argDebug = true;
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
    
    // 创建输出目录（如果不禁用）
    if (!argNoOutputDir) {
        // 检查是否为testdata下的文件，如果是则保持目录结构
        if (argInputFile.find("testdata/") == 0) {
            // 提取testdata/之后的路径部分
            string relativePath = argInputFile.substr(9); // 去掉"testdata/"前缀
            fs::path inputPath(relativePath);
            string category = inputPath.parent_path().string(); // 如"performance"、"functional"等
            outputDir = fs::path(category) / baseFileName;
        } else {
            // 非testdata文件，使用原有逻辑
            outputDir = fs::path(baseFileName);
        }

        if (!ensureDirectoryExists(outputDir)) {
            cerr << "Error: Failed to create output directory: " << outputDir << endl;
            exit(EXIT_FAILURE);
        }
    } else {
        // 使用当前目录作为输出目录
        outputDir = fs::path(".");
    }
}

void setupDebug()
{
    if (argDebug)
    {
        Utils::Debug::setDebugLevel(Utils::DebugLevel::DEBUG);
    }

    // 设置日志文件
    if (!argLogFile.empty())
    {
        Utils::Debug::setLogFile(argLogFile);
    }
    else if (argDebug) // 只在启用调试或详细模式时自动创建日志文件
    {
        // 如果没有指定日志文件，但启用了调试，使用默认的日志文件名
        fs::path logPath = outputDir / (baseFileName + ".log");
        string defaultLogFile = logPath.string();
        Utils::Debug::setLogFile(defaultLogFile);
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
            return;
        }
        
        // 如果不是最后阶段，则跳过中间文件的生成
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
}

int main(int argc, char **argv)
{
    parseArgs(argc, argv);
    setupDebug();

    // 初始化寄存器管理器
    RegisterManager::initialize();

    if (!argStopAfter.empty())
    {
    }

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

    try
    {
        // parse sysy source to AST
        ANTLRInputStream  input(fin);
        SysYLexer         lexer(&input);
        CommonTokenStream tokens(&lexer);
        SysYParser        parser(&tokens);
        auto              moduleAST = parser.module();

        if (argStopAfter == "ast")
        {
            writeOutput(moduleAST->toStringTree(true));
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // visit AST to generate IR
        SysYIRGenerator generator;
        generator.visitModule(moduleAST);
        auto moduleIR = generator.get();

        // 生成并保存IR文件
        ostringstream irStream;
        moduleIR->print(irStream);
        string irOutput = irStream.str();
        writeToFile(irOutput, baseFileName + ".ir");

         if (argStopAfter == "ir")
         {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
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
            IRpass::IROptimizer optimizer;
            bool optimized = optimizer.optimize(moduleIR);
            if (optimized)
            {
            }
            else
            {
            }
            
            // 生成并保存优化后的IR文件
            // moduleIR->print(optIrStream);
            // string optIrOutput = optIrStream.str();
            // writeToFile(optIrOutput, baseFileName + ".opt.ir");
        }
        else
        {
            moduleIR->print(optIrStream); // 即使没优化也生成文件，内容与原IR相同
            string optIrOutput = optIrStream.str();
            writeToFile(optIrOutput, baseFileName + ".opt.ir");
        }

        if (argStopAfter == "opt-ir")
        {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
            } else {
                writeOutput(optIrStream.str());
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // 生成MIR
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
            MIR::MIROptimizer mirOptimizer;
            mirOptimizer.setStatisticsEnabled(true);  // 启用统计信息
            mirOptimizer.optimize(machineModule.get());
        }


        // 生成并保存优化后的MIR文件
        string optMirOutput = machineModule->toString();
        writeToFile(optMirOutput, baseFileName + ".opt.mir");

        if (argStopAfter == "mir")
        {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
            } else {
                writeOutput(mirOutput);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
        
        if (argStopAfter == "opt-mir")
        {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
            } else {
                writeOutput(optMirOutput);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }

        // 指令选择
        Target::ARM::ARMInstrSelect instrSelect;
        auto armModule = instrSelect.select(machineModule.get());
        
        if (!armModule) {
            Utils::Debug::error("Failed to perform ARM instruction selection");
            throw std::runtime_error("ARM instruction selection failed");
        }


        // 创建ARM优化管理器
        Target::ARM::ARMOptimizationManager armOptManager;

        // 生成指令调度前的ARM汇编代码（指令选择后，包含虚拟寄存器）
        std::stringstream preScheduleAsmStream;
        Target::ARM::ARMAsmPrinter preScheduleAsmPrinter(preScheduleAsmStream);
        preScheduleAsmPrinter.printARMModule(armModule.get());
        std::string preScheduleAsmCode = preScheduleAsmStream.str();

        // 保存指令调度前的汇编代码
        writeToFile(preScheduleAsmCode, baseFileName + ".pre-schedule.s");

        // 1. 寄存器分配前优化（包括指令调度）
        if (optLevel & OPT_ASM) {
            Utils::Debug::debug("开始ARM寄存器分配前优化");
            bool preOptSuccess=false;
            preOptSuccess = armOptManager.runPreRegAllocOptimization(armModule.get(), 1);
            if (!preOptSuccess) {
                Utils::Debug::warn("ARM寄存器分配前优化部分失败，继续执行");
            }
        }

        // 生成指令调度后的ARM汇编代码（寄存器分配前，包含虚拟寄存器）
        std::stringstream postScheduleAsmStream;
        Target::ARM::ARMAsmPrinter postScheduleAsmPrinter(postScheduleAsmStream);
        postScheduleAsmPrinter.printARMModule(armModule.get());
        std::string postScheduleAsmCode = postScheduleAsmStream.str();

        // 保存指令调度后的汇编代码
        writeToFile(postScheduleAsmCode, baseFileName + ".post-schedule.s");

        {
        // 2. ReplaceAllocas（RA前）：vreg → FrameIndex
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->ReplaceAllocas(func.get());
            }
        }
        // 寄存器分配
        Target::ARM::ARMRegisterAllocator regAllocator;
        bool regAllocSuccess = true;
        
        // 对每个函数执行寄存器分配
        for (auto& func : armModule->getFunctions()) {
            // 仅对非外部函数执行寄存器分配
            if (!func->getExternal()) {
                regAllocSuccess &= regAllocator.runOnFunction(func.get());
                if (!regAllocSuccess) {
                }
            }
        }
        
        if (!regAllocSuccess) {
        }
       

        // 2. calculateStackLayout（RA后）：根据spill/locals最终大小，计算所有FrameIndex的真实偏移
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->calculateStackLayout(func.get());
            }
        }

        // 3. resolveSpillSlots（RA后）：SPILL_SLOT → [fp, offset]
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->resolveSpillSlots(func.get());
            }
        }

        // 4. resolveFrameIndices（RA后）：FrameIndex → [fp, offset]
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                armModule->resolveFrameIndices(func.get());
            }
        }

        //CallerSavedReg
        for (auto& func : armModule->getFunctions()) {
            if (!func->getExternal()) {
                // 调用ARMModule的栈布局计算方法
                armModule->addCallerSaved(func.get());
            }
        }
        }

        // 3. 寄存器分配后优化
        if (optLevel & OPT_ASM) {
            Utils::Debug::debug("开始ARM寄存器分配后优化");
            bool postOptSuccess = armOptManager.runPostRegAllocOptimization(armModule.get(), 1);
            if (!postOptSuccess) {
                Utils::Debug::warn("ARM寄存器分配后优化部分失败，继续执行");
            }

            // 输出优化统计信息
            if (optLevel >= 2) {
                Utils::Debug::debug(armOptManager.getOptimizationStats());
            }
        }

        // 生成指令调度后的ARM汇编代码（物理寄存器）
        std::stringstream asmStream;
        Target::ARM::ARMAsmPrinter asmPrinter(asmStream);
        asmPrinter.printARMModule(armModule.get());
        std::string asmCode = asmStream.str();

        // 输出寄存器宽度统计信息
        armModule->printRegWidthStats();

        // 保存指令调度后的汇编代码
        writeToFile(asmCode, baseFileName + ".s");
        
        if (argStopAfter == "asm")
        {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
            } else if (!argOutputFile.empty()) {
                writeOutput(asmCode);
            }
            Utils::Debug::cleanup();
            return EXIT_SUCCESS;
        }
        
        // 汇编代码优化
        std::stringstream asmOptStream;
        Target::ARM::ARMAsmPrinter asmOptPrinter(asmOptStream);
        asmOptPrinter.printARMModule(armModule.get());
        std::string optAsmCode = asmOptStream.str();
        
        if (optLevel & OPT_ASM) {
            // 这里可以添加汇编优化的实现
            // 目前先简单复制原始汇编代码
        }
        
        // 保存优化后的汇编代码
        writeToFile(optAsmCode, baseFileName + ".opt.s");
        
        if (argStopAfter == "opt-s")
        {
            if (!argOutputFile.empty() && argNoOutputDir) {
                // 在--no-output-dir模式下，如果指定了-o参数，则已通过writeToFile写入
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

    Utils::Debug::cleanup();
    return EXIT_SUCCESS;
}
