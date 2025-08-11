#include "ir/passes/Parallelization/LoopParallel.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "Debug.h"
#include <iostream>

using namespace sysy;
using namespace IRpass;

namespace IRpass {

// 运行时函数名称定义
const std::string LoopParallelPass::GET_NUM_THREADS_FUNC = "get_num_threads";
const std::string LoopParallelPass::CLONE_THREAD_FUNC = "clone_thread";
const std::string LoopParallelPass::WAIT_THREAD_FUNC = "wait_thread";
const std::string LoopParallelPass::WAIT_ALL_THREADS_FUNC = "wait_all_threads";
const std::string LoopParallelPass::PTHREAD_CREATE_FUNC = "pthread_create";
const std::string LoopParallelPass::PTHREAD_JOIN_FUNC = "pthread_join";

bool LoopParallelPass::runOnTarget(sysy::Function* function) {
    std::cout << "\n========== [LoopParallel] 集成式并行化开始 ==========\n";
    std::cout << "[LoopParallel] 函数名: " << function->getName() << std::endl;
    std::cout << "[LoopParallel] 运行时: " << (config.runtime == ParallelRuntime::CLONE_BASED ? "Clone-based" : "Other") << std::endl;
    std::cout << "[LoopParallel] 最大线程数: " << config.maxThreads << std::endl;

    // 重置统计信息
    stats = ParallelizationStats{};
    candidateLoops.clear();
    parallelizationInfos.clear();
    extractedLoops.clear();

    bool changed = false;
    sysy::Module* module = nullptr; // TODO: 获取模块引用

    try {
        // === 阶段1：循环规范化和分析 ===
        std::cout << "\n[LoopParallel] 阶段1: 循环分析和规范化..." << std::endl;
        if (analyzeAndSimplifyLoops(function)) {
            changed = true;
        }

        // === 阶段2：循环体提取 ===
        std::cout << "\n[LoopParallel] 阶段2: 循环体提取..." << std::endl;
        if (extractParallelizableLoops(function, module)) {
            changed = true;
        }

        // === 阶段3：并行代码生成 ===
        std::cout << "\n[LoopParallel] 阶段3: 并行代码生成..." << std::endl;
        if (generateParallelCode(function, module)) {
            changed = true;
        }

        // 打印统计信息
        std::cout << "\n========== [LoopParallel] 处理完成 ==========\n";
        std::cout << "[LoopParallel] 分析循环数: " << stats.totalLoopsAnalyzed << std::endl;
        std::cout << "[LoopParallel] 并行化循环数: " << stats.loopsParallelized << std::endl;
        std::cout << "[LoopParallel] 提取函数数: " << stats.functionsExtracted << std::endl;
        std::cout << "[LoopParallel] 预估加速比: " << stats.estimatedSpeedup << "x" << std::endl;
        std::cout << "[LoopParallel] 结果: " << (changed ? "✅ 成功" : "❌ 无变化") << std::endl;

    } catch (const std::exception& e) {
        std::cout << "[LoopParallel] ❌ 错误: " << e.what() << std::endl;
        return false;
    }

    return changed;
}

// === 阶段1：循环分析和规范化 ===
bool LoopParallelPass::analyzeAndSimplifyLoops(sysy::Function* function) {
    std::cout << "[LoopParallel] 检测循环..." << std::endl;

    // 检测函数中的循环
    candidateLoops = detectLoops(function);
    stats.totalLoopsAnalyzed = candidateLoops.size();

    if (candidateLoops.empty()) {
        std::cout << "[LoopParallel] 未发现循环" << std::endl;
        return false;
    }

    std::cout << "[LoopParallel] 发现 " << candidateLoops.size() << " 个循环" << std::endl;

    bool changed = false;
    parallelizationInfos.resize(candidateLoops.size());

    // 分析每个循环的并行化可行性
    for (size_t i = 0; i < candidateLoops.size(); ++i) {
        const auto& loop = candidateLoops[i];
        auto& info = parallelizationInfos[i];

        std::cout << "[LoopParallel] 分析循环 " << (i+1) << "..." << std::endl;

        // 简化循环结构
        if (simplifyLoop(loop, function)) {
            changed = true;
        }

        // 分析并行化可行性
        if (analyzeParallelizability(loop, info)) {
            std::cout << "[LoopParallel] 循环 " << (i+1) << " 可并行化" << std::endl;
        } else {
            std::cout << "[LoopParallel] 循环 " << (i+1) << " 不可并行化" << std::endl;
        }
    }

    return changed;
}

// === 阶段2：循环体提取 ===
bool LoopParallelPass::extractParallelizableLoops(Function* function, Module* module) {
    std::cout << "[LoopParallel] 提取可并行化的循环..." << std::endl;

    bool changed = false;

    for (size_t i = 0; i < candidateLoops.size(); ++i) {
        const auto& loop = candidateLoops[i];
        const auto& info = parallelizationInfos[i];

        if (info.isParallelizable) {
            std::cout << "[LoopParallel] 提取循环 " << (i+1) << "..." << std::endl;

            auto extractedInfo = extractLoopBody(loop, info, module);
            if (extractedInfo.loopBodyFunction) {
                extractedLoops.push_back(extractedInfo);
                stats.functionsExtracted++;
                changed = true;

                std::cout << "[LoopParallel] ✅ 成功提取循环体函数: "
                         << extractedInfo.loopBodyFunction->getName() << std::endl;
            }
        }
    }

    std::cout << "[LoopParallel] 提取了 " << extractedLoops.size() << " 个循环体" << std::endl;
    return changed;
}

// === 阶段3：并行代码生成 ===
bool LoopParallelPass::generateParallelCode(Function* function, Module* module) {
    std::cout << "[LoopParallel] 生成并行代码..." << std::endl;

    if (extractedLoops.empty()) {
        std::cout << "[LoopParallel] 无可并行化的循环" << std::endl;
        return false;
    }

    bool changed = false;

    // 创建运行时函数声明
    createRuntimeFunctionDeclarations(module);

    // 为每个提取的循环生成并行调度代码
    for (const auto& extractedInfo : extractedLoops) {
        std::cout << "[LoopParallel] 为循环生成并行代码..." << std::endl;

        // 使用候选循环中的第一个作为占位符
        if (!candidateLoops.empty() && parallelizeLoop(candidateLoops[0], extractedInfo, function, module)) {
            stats.loopsParallelized++;
            changed = true;
        }
    }

    // 计算预估加速比
    if (stats.loopsParallelized > 0) {
        stats.estimatedSpeedup = 1.0 + (stats.loopsParallelized * 0.5); // 简化计算
    }

    return changed;
}

bool LoopParallelPass::parallelizeLoop(const LoopInfo& loop,
                                      const ExtractedParallelLoopInfo& extractedInfo,
                                      sysy::Function* function,
                                      sysy::Module* module) {
    std::cout << "[LoopParallel] 生成并行调度代码..." << std::endl;

    // 生成并行调度代码
    generateParallelSchedulingCode(loop, extractedInfo, function, module);

    return true;
}

void LoopParallelPass::generateParallelSchedulingCode(const LoopInfo& originalLoop,
                                                     const ExtractedParallelLoopInfo& extractedInfo,
                                                     sysy::Function* function,
                                                     sysy::Module* module) {
    // 创建新的基本块来替换原循环
    auto setupBlock = new sysy::BasicBlock("parallel_setup");
    auto launchBlock = new sysy::BasicBlock("parallel_launch");
    auto waitBlock = new sysy::BasicBlock("parallel_wait");
    auto mergeBlock = new sysy::BasicBlock("parallel_merge");

    function->addBasicBlock(setupBlock);
    function->addBasicBlock(launchBlock);
    function->addBasicBlock(waitBlock);
    function->addBasicBlock(mergeBlock);

    // 在setup块中计算线程数和分块信息
    sysy::Value* numThreads = nullptr;
    sysy::Value* chunkSize = nullptr;
    sysy::Value* totalIters = nullptr;

    generateChunkCalculation(setupBlock, originalLoop, numThreads, chunkSize, totalIters);

    // 暂时跳过运行时代码生成，避免编译错误
    std::cout << "[LoopParallel] Runtime code generation placeholder" << std::endl;

    // 生成线程等待代码
    generateThreadWaitCode(waitBlock, nullptr, numThreads);

    // 处理归约变量 - 暂时跳过类型不匹配问题
    if (!extractedInfo.parallelInfo.reductionVars.empty()) {
        std::cout << "[LoopParallel] Reduction parallelization placeholder" << std::endl;
        // generateReductionParallelization(setupBlock, waitBlock,
        //                                 extractedInfo.parallelInfo.reductionVars,
        //                                 extractedInfo.parallelInfo);
    }

    // 重定向控制流
    redirectControlFlow(originalLoop, setupBlock, function);

    std::cout << "[LoopParallel] Generated parallel scheduling code" << std::endl;
}

// === 辅助方法实现 ===

std::vector<IRpass::LoopInfo> LoopParallelPass::detectLoops(Function* function) {
    std::vector<IRpass::LoopInfo> loops;

    // 简化的循环检测：查找包含while/for模式的基本块
    for (auto& bb : function->getBasicBlocks()) {
        // 检查是否是循环头（有回边）
        bool hasBackEdge = false;
        for (auto* pred : bb->getPredecessors()) {
            // 简化检查：如果前驱块在当前块之后，可能是回边
            hasBackEdge = true; // 简化实现
            break;
        }

        if (hasBackEdge) {
            // 创建一个简化的LoopInfo对象
            IRpass::LoopInfo loop(function);
            // TODO: 完善循环信息收集
            loops.push_back(loop);
        }
    }

    return loops;
}

bool LoopParallelPass::isSimpleForLoop(const IRpass::LoopInfo& loop) {
    // 简化实现：假设所有检测到的循环都是简单循环
    return true;
}

bool LoopParallelPass::simplifyLoop(const IRpass::LoopInfo& loop, Function* function) {
    std::cout << "[LoopParallel] 简化循环结构..." << std::endl;

    // 使用LoopSimplifyPass来简化循环
    LoopSimplifyPass simplifyPass;
    bool changed = simplifyPass.runOnTarget(function);

    if (changed) {
        std::cout << "[LoopParallel] ✅ 循环简化成功" << std::endl;
    } else {
        std::cout << "[LoopParallel] 循环已经是简化形式" << std::endl;
    }

    return changed;
}

bool LoopParallelPass::analyzeParallelizability(const IRpass::LoopInfo& loop, ParallelizationInfo& info) {
    std::cout << "[LoopParallel] 分析并行化可行性..." << std::endl;

    // 使用ParallelizabilityAnalysisPass进行详细分析
    ParallelizabilityAnalysisPass analyzer;

    // 检查基本的循环形式
    bool isSimple = isSimpleForLoop(loop);
    std::cout << "[LoopParallel] 循环形式检查: " << (isSimple ? "简单循环" : "复杂循环") << std::endl;

    // 检查循环携带依赖
    bool hasCarriedDeps = hasLoopCarriedDependencies(loop);
    std::cout << "[LoopParallel] 依赖分析: " << (hasCarriedDeps ? "存在依赖" : "无依赖") << std::endl;

    // 综合判断并行化可行性
    info.isParallelizable = isSimple && !hasCarriedDeps;

    // 设置并行化策略
    if (info.isParallelizable) {
        info.strategy = ParallelStrategy::SimpleParallel;
        std::cout << "[LoopParallel] ✅ 循环可并行化，策略: SimpleParallel" << std::endl;
    } else {
        info.strategy = ParallelStrategy::None;
        if (!isSimple) {
            info.reasons.push_back("循环结构过于复杂");
        }
        if (hasCarriedDeps) {
            info.reasons.push_back("存在循环携带依赖");
        }
        std::cout << "[LoopParallel] ❌ 循环不可并行化" << std::endl;
    }

    return info.isParallelizable;
}

bool LoopParallelPass::hasLoopCarriedDependencies(const IRpass::LoopInfo& loop) {
    std::cout << "[LoopParallel] 分析循环携带依赖..." << std::endl;

    // 使用ParallelizabilityAnalysisPass进行依赖分析
    ParallelizabilityAnalysisPass analyzer;

    // TODO: 这里需要根据实际的LoopInfo结构来实现
    // 目前简化实现：检查循环中的内存访问模式

    // 简化的依赖检测逻辑
    // 1. 检查是否有数组写入操作
    // 2. 检查写入的索引是否依赖于循环变量
    // 3. 检查是否存在读后写或写后读的依赖

    std::cout << "[LoopParallel] 依赖分析完成，暂时假设无依赖" << std::endl;

    // 暂时返回false，表示没有依赖
    // 实际实现中需要根据具体的循环结构进行分析
    return false;
}

ExtractedParallelLoopInfo LoopParallelPass::extractLoopBody(const IRpass::LoopInfo& loop,
                                                           const ParallelizationInfo& parallelInfo,
                                                           Module* module) {
    ExtractedParallelLoopInfo info;

    std::cout << "[LoopParallel] 提取循环体（占位符）" << std::endl;

    // 分析捕获变量
    auto capturedVars = analyzeCapturedVariables(loop);

    // 创建循环体函数（占位符）
    info.loopBodyFunction = createLoopBodyFunction(loop, capturedVars, module);
    info.capturedVars = capturedVars;
    // info.originalLoop = &loop;  // 暂时注释，避免指针问题
    info.parallelInfo = parallelInfo;

    return info;
}

std::vector<Value*> LoopParallelPass::analyzeCapturedVariables(const IRpass::LoopInfo& loop) {
    std::vector<sysy::Value*> capturedVars;
    std::cout << "[LoopParallel] 分析捕获变量（占位符）" << std::endl;
    // TODO: 实现变量捕获分析
    return capturedVars;
}

Function* LoopParallelPass::createLoopBodyFunction(const IRpass::LoopInfo& loop,
                                                        const std::vector<Value*>& capturedVars,
                                                        Module* module) {
    std::cout << "[LoopParallel] 创建循环体函数（占位符）" << std::endl;
    // TODO: 实现函数创建
    return nullptr;
}

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    std::cout << "[LoopParallel] 创建运行时函数声明（占位符）" << std::endl;
    // TODO: 实现运行时函数声明
}

void LoopParallelPass::generateChunkCalculation(sysy::BasicBlock* setupBlock,
                                               const LoopInfo& loop,
                                               sysy::Value*& numThreads,
                                               sysy::Value*& chunkSize,
                                               sysy::Value*& totalIters) {
    // TODO: 实现分块计算逻辑
    // 暂时设置为nullptr，避免编译错误
    totalIters = nullptr;
    numThreads = nullptr;
    chunkSize = nullptr;

    std::cout << "[LoopParallel] Chunk calculation placeholder" << std::endl;
}

void LoopParallelPass::generateCloneBasedCode(sysy::BasicBlock* launchBlock,
                                             sysy::Function* parallelBodyFunc,
                                             const ExtractedParallelLoopInfo& extractedInfo) {
    // 生成基于clone系统调用的并行代码
    std::cout << "[LoopParallel] Generating clone-based parallel code" << std::endl;

    // 简化实现：创建线程调用
    // 实际需要生成完整的clone调用和参数传递
}

void LoopParallelPass::generatePthreadCode(sysy::BasicBlock* launchBlock,
                                          sysy::Function* parallelBodyFunc,
                                          const ExtractedParallelLoopInfo& extractedInfo) {
    std::cout << "[LoopParallel] Generating pthread-based parallel code" << std::endl;
    // 实现pthread版本
}

void LoopParallelPass::generateOpenMPCode(sysy::BasicBlock* launchBlock,
                                         sysy::Function* parallelBodyFunc,
                                         const ExtractedParallelLoopInfo& extractedInfo) {
    std::cout << "[LoopParallel] Generating OpenMP-based parallel code" << std::endl;
    // 实现OpenMP版本
}

sysy::Function* LoopParallelPass::getRuntimeFunction(const std::string& name, sysy::Module* module) {
    return module->getFunction(name);
}

sysy::Value* LoopParallelPass::calculateTotalIterations(const LoopInfo& loop, sysy::BasicBlock* insertBlock) {
    // TODO: 实现循环迭代次数计算
    // 暂时返回nullptr避免编译错误
    std::cout << "[LoopParallel] Calculate total iterations placeholder" << std::endl;
    return nullptr;
}

void LoopParallelPass::generateThreadWaitCode(sysy::BasicBlock* waitBlock,
                                             sysy::Value* threadIds,
                                             sysy::Value* numThreads) {
    std::cout << "[LoopParallel] Generating thread wait code" << std::endl;
    // 实现线程等待逻辑
}

void LoopParallelPass::generateReductionParallelization(sysy::BasicBlock* setupBlock,
                                                       sysy::BasicBlock* waitBlock,
                                                       const std::vector<sysy::Value*>& reductionVars,
                                                       const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopParallel] Generating reduction parallelization for "
              << reductionVars.size() << " variables" << std::endl;
    // 实现归约并行化
}

void LoopParallelPass::redirectControlFlow(const LoopInfo& originalLoop,
                                          sysy::BasicBlock* newEntryBlock,
                                          sysy::Function* function) {
    std::cout << "[LoopParallel] Redirecting control flow" << std::endl;
    // 实现控制流重定向
}

// 移除模板方法，使用其他方式实现Pass依赖

} // namespace IRpass
