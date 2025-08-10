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

// 循环并行化Pass
class LoopParallelPass : public GenericPass<sysy::Function> {
public:
    LoopParallelPass(const ParallelConfig& config = ParallelConfig{})
        : GenericPass<sysy::Function>("LoopParallel"), config(config) {}
    
    bool runOnTarget(sysy::Function* function) override;
    
    void setParallelConfig(const ParallelConfig& newConfig) { config = newConfig; }
    
private:
    ParallelConfig config;
    
    // 并行化单个循环
    bool parallelizeLoop(const ParallelLoopInfo& loop, const ExtractedParallelLoopInfo& extractedInfo,
                        sysy::Function* function, sysy::Module* module);

    // 生成并行调度代码
    void generateParallelSchedulingCode(const ParallelLoopInfo& originalLoop,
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
                                 const ParallelLoopInfo& loop,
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
    sysy::Value* calculateTotalIterations(const ParallelLoopInfo& loop, sysy::BasicBlock* insertBlock);

    void redirectControlFlow(const ParallelLoopInfo& originalLoop, sysy::BasicBlock* newEntryBlock,
                            sysy::Function* function);

    void removeOriginalLoop(const ParallelLoopInfo& loop, sysy::Function* function);
    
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
    bool shouldInterchange(const ParallelLoopInfo& outerLoop, const ParallelLoopInfo& innerLoop);

    // 执行循环交换
    bool interchangeLoops(ParallelLoopInfo& outerLoop, ParallelLoopInfo& innerLoop, sysy::Function* function);
    
    // 分析内存访问模式
    struct AccessPattern {
        std::vector<sysy::Value*> indices;
        bool isSequential;
        int stride;
    };

    AccessPattern analyzeMemoryAccessPattern(const ParallelLoopInfo& loop);

    // 估算缓存命中率
    double estimateCacheHitRate(const AccessPattern& pattern);

    // 验证交换的合法性
    bool isInterchangeLegal(const ParallelLoopInfo& outerLoop, const ParallelLoopInfo& innerLoop);

    // 更新循环嵌套结构
    void updateLoopNesting(ParallelLoopInfo& outerLoop, ParallelLoopInfo& innerLoop);
};

} // namespace IRpass
