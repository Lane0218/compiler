#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include <vector>
#include <map>

namespace IRpass {

// 并行运行时接口
enum class ParallelRuntime {
    CLONE_BASED,    // 基于clone系统调用
    PTHREAD,        // 基于pthread
    OPENMP,         // 基于OpenMP
    CUSTOM          // 自定义运行时
};

// 线程调度策略
enum class SchedulingStrategy {
    STATIC,         // 静态分块
    DYNAMIC,        // 动态分块
    GUIDED,         // 引导式调度
    AUTO            // 自动选择
};

// 并行化配置
struct ParallelConfig {
    ParallelRuntime runtime = ParallelRuntime::CLONE_BASED;
    SchedulingStrategy scheduling = SchedulingStrategy::STATIC;
    int maxThreads = 4;
    int chunkSize = -1;  // -1表示自动计算
    bool enableLoadBalancing = true;
    bool enableNUMA = false;
};

// 集成式循环并行化Pass - 包含所有并行化阶段
class LoopParallelPass : public GenericPass<sysy::Function> {
public:
    LoopParallelPass(const ParallelConfig& config = ParallelConfig{})
        : GenericPass<sysy::Function>("LoopParallel"), config(config) {}

    bool runOnTarget(sysy::Function* function) override;

    void setParallelConfig(const ParallelConfig& newConfig) { config = newConfig; }

    // 获取并行化统计信息
    struct ParallelizationStats {
        int totalLoopsAnalyzed = 0;
        int loopsParallelized = 0;
        int functionsExtracted = 0;
        double estimatedSpeedup = 1.0;
    };

    const ParallelizationStats& getStats() const { return stats; }
    
private:
    ParallelConfig config;
    ParallelizationStats stats;

    // === 阶段1：循环规范化和分析 ===
    bool analyzeAndSimplifyLoops(sysy::Function* function);
    bool simplifyLoop(const LoopInfo& loop, sysy::Function* function);
    bool analyzeParallelizability(const LoopInfo& loop, ParallelizationInfo& info);

    // === 阶段2：循环体提取 ===
    bool extractParallelizableLoops(sysy::Function* function, sysy::Module* module);
    ExtractedParallelLoopInfo extractLoopBody(const LoopInfo& loop,
                                             const ParallelizationInfo& parallelInfo,
                                             sysy::Module* module);

    // === 阶段3：并行代码生成 ===
    bool generateParallelCode(sysy::Function* function, sysy::Module* module);
    bool parallelizeLoop(const LoopInfo& loop, const ExtractedParallelLoopInfo& extractedInfo,
                        sysy::Function* function, sysy::Module* module);

    // 生成并行调度代码
    void generateParallelSchedulingCode(const LoopInfo& originalLoop,
                                       const ExtractedParallelLoopInfo& extractedInfo,
                                       sysy::Function* function,
                                       sysy::Module* module);
    
    // 创建运行时函数声明
    void createRuntimeFunctionDeclarations(sysy::Module* module);
    
    // 生成线程创建代码
    void generateThreadCreationCode(sysy::BasicBlock* setupBlock,
                                   sysy::Function* parallelBodyFunc,
                                   const ExtractedParallelLoopInfo& extractedInfo);
    
    // 生成线程等待代码
    void generateThreadWaitCode(sysy::BasicBlock* waitBlock,
                               sysy::Value* threadIds,
                               sysy::Value* numThreads);
    
    // 计算线程数和分块大小
    void generateChunkCalculation(sysy::BasicBlock* setupBlock,
                                 const LoopInfo& loop,
                                 sysy::Value*& numThreads,
                                 sysy::Value*& chunkSize,
                                 sysy::Value*& totalIters);
    
    // 处理归约变量的并行化
    void generateReductionParallelization(sysy::BasicBlock* setupBlock,
                                         sysy::BasicBlock* waitBlock,
                                         const std::vector<sysy::Value*>& reductionVars,
                                         const ParallelizationInfo& parallelInfo);
    
    // 生成不同运行时的代码
    void generateCloneBasedCode(sysy::BasicBlock* launchBlock,
                               sysy::Function* parallelBodyFunc,
                               const ExtractedParallelLoopInfo& extractedInfo);
    
    void generatePthreadCode(sysy::BasicBlock* launchBlock,
                            sysy::Function* parallelBodyFunc,
                            const ExtractedParallelLoopInfo& extractedInfo);
    
    void generateOpenMPCode(sysy::BasicBlock* launchBlock,
                           sysy::Function* parallelBodyFunc,
                           const ExtractedParallelLoopInfo& extractedInfo);
    
    // 辅助函数
    sysy::Function* getRuntimeFunction(const std::string& name, sysy::Module* module);
    sysy::Value* calculateTotalIterations(const LoopInfo& loop, sysy::BasicBlock* insertBlock);

    void redirectControlFlow(const LoopInfo& originalLoop, sysy::BasicBlock* newEntryBlock,
                            sysy::Function* function);

    void removeOriginalLoop(const LoopInfo& loop, sysy::Function* function);
    
    // === 内部数据结构 ===
    std::vector<LoopInfo> candidateLoops;                    // 候选循环
    std::vector<ParallelizationInfo> parallelizationInfos;   // 并行化分析结果
    std::vector<ExtractedParallelLoopInfo> extractedLoops;   // 提取的循环信息

    // === 辅助方法 ===
    // 循环检测和分析
    std::vector<LoopInfo> detectLoops(sysy::Function* function);
    bool isSimpleForLoop(const LoopInfo& loop);
    bool hasLoopCarriedDependencies(const LoopInfo& loop);

    // 变量分析
    std::vector<sysy::Value*> findInductionVariables(const LoopInfo& loop);
    std::vector<sysy::Value*> findReductionVariables(const LoopInfo& loop);
    std::vector<sysy::Value*> analyzeCapturedVariables(const LoopInfo& loop);

    // 函数创建
    sysy::Function* createLoopBodyFunction(const LoopInfo& loop,
                                          const std::vector<sysy::Value*>& capturedVars,
                                          sysy::Module* module);
    sysy::Function* createParallelBodyFunction(sysy::Function* loopBodyFunc,
                                              const LoopInfo& originalLoop,
                                              const ParallelizationInfo& parallelInfo,
                                              sysy::Module* module);

    // 运行时函数名称
    static const std::string GET_NUM_THREADS_FUNC;
    static const std::string CLONE_THREAD_FUNC;
    static const std::string WAIT_THREAD_FUNC;
    static const std::string WAIT_ALL_THREADS_FUNC;
    static const std::string PTHREAD_CREATE_FUNC;
    static const std::string PTHREAD_JOIN_FUNC;
};

// 循环交换优化Pass
class LoopInterchangePass : public GenericPass<sysy::Function> {
public:
    LoopInterchangePass() : GenericPass<sysy::Function>("LoopInterchange") {}

    bool runOnTarget(sysy::Function* function) override;

private:
    // 分析是否应该进行循环交换
    bool shouldInterchange(const LoopInfo& outerLoop, const LoopInfo& innerLoop);

    // 执行循环交换
    bool interchangeLoops(LoopInfo& outerLoop, LoopInfo& innerLoop, sysy::Function* function);
    
    // 分析内存访问模式
    struct AccessPattern {
        std::vector<sysy::Value*> indices;
        bool isSequential;
        int stride;
    };

    AccessPattern analyzeMemoryAccessPattern(const LoopInfo& loop);

    // 估算缓存命中率
    double estimateCacheHitRate(const AccessPattern& pattern);

    // 验证交换的合法性
    bool isInterchangeLegal(const LoopInfo& outerLoop, const LoopInfo& innerLoop);

    // 更新循环嵌套结构
    void updateLoopNesting(LoopInfo& outerLoop, LoopInfo& innerLoop);
};

} // namespace IRpass
