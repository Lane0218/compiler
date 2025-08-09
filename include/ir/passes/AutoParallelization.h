#pragma once

#include "IR.h"
#include "IRPassInfo.h"
#include "IRPassManager.h"
#include "analysis/LoopAnalysis.h"
#include <vector>
#include <map>
#include <set>
#include <string>

namespace IRpass {

// 前置声明

/**
 * @brief 循环特征分析结果
 */
struct LoopCharacteristics {
    bool isCanonicalFor = false;        // 是否为规范for循环
    bool hasSimpleInduction = false;    // 是否有简单归纳变量
    bool hasExternalSideEffects = false; // 是否有外部副作用
    bool hasLoopCarriedDep = false;     // 是否有循环携带依赖
    int iterationCount = -1;            // 迭代次数（如果可确定）

    // 归纳变量信息
    sysy::Value* inductionVar = nullptr;  // 归纳变量
    sysy::Value* startValue = nullptr;    // 起始值
    sysy::Value* endValue = nullptr;      // 结束值
    sysy::Value* stepValue = nullptr;     // 步长值

    // 循环结构信息
    sysy::BasicBlock* header = nullptr;  // 循环头
    sysy::BasicBlock* latch = nullptr;   // 循环尾
    sysy::BasicBlock* exit = nullptr;    // 循环出口
};

/**
 * @brief 并行化分析结果
 */
struct ParallelizationResult {
    bool canParallelize = false;               // 是否可以并行化
    std::string reason = "";                   // 不能并行化的原因
    int iterationCount = -1;                   // 迭代次数
    sysy::Value* inductionVar = nullptr;       // 归纳变量
    int estimatedSpeedup = 1;                  // 估计的加速比
    std::vector<sysy::Value*> privateVars;     // 私有变量
    std::vector<sysy::Value*> reductionVars;   // 归约变量
};

/**
 * @brief 循环变换结果
 */
struct TransformResult {
    std::vector<IRpass::Loop*> parallelLoops;  // 并行化的循环副本
    sysy::BasicBlock* forkBlock = nullptr;     // 线程创建块
    sysy::BasicBlock* joinBlock = nullptr;     // 线程合并块
    int numThreads = 4;
    std::map<int, sysy::Value*> threadIdMap;   // 线程ID映射
    std::vector<sysy::PhiInst*> mergePhis;     // 合并用的Phi节点
};

/**
 * @brief 简化的循环分析器
 */
class SimpleLoopAnalyzer {
public:
    SimpleLoopAnalyzer() = default;
    ~SimpleLoopAnalyzer() = default;

    // 分析循环结构
    LoopCharacteristics analyzeLoopStructure(IRpass::Loop* loop);

    // 分析并行化可行性
    ParallelizationResult analyzeParallelizability(IRpass::Loop* loop);

private:
    // 检查是否为规范for循环
    bool isCanonicalForLoop(IRpass::Loop* loop, LoopCharacteristics& chars);

    // 分析归纳变量
    bool analyzeInductionVariable(IRpass::Loop* loop, LoopCharacteristics& chars);

    // 检查外部副作用
    bool hasExternalSideEffects(IRpass::Loop* loop);

    // 检查循环携带依赖
    bool hasLoopCarriedDependence(IRpass::Loop* loop);

    // 计算迭代次数
    int calculateIterationCount(const LoopCharacteristics& chars);

    // 检查数组依赖
    bool hasArrayDependence(IRpass::Loop* loop);

    // 找到私有变量
    std::vector<sysy::Value*> findPrivateVariables(IRpass::Loop* loop);

    // 找到归约变量
    std::vector<sysy::Value*> findReductionVariables(IRpass::Loop* loop);

    // 常量
    static constexpr int MIN_PARALLEL_ITERATIONS = 100;
};

/**
 * @brief 简化的循环变换器
 */
class SimpleLoopTransformer {
public:
    SimpleLoopTransformer() = default;
    ~SimpleLoopTransformer() = default;

    // 并行化循环
    TransformResult parallelizeLoop(IRpass::Loop* loop, sysy::Function* func,
                                  const ParallelizationResult& analysis, int numThreads = 4);

private:
    // 克隆循环
    IRpass::Loop* cloneLoop(IRpass::Loop* original, sysy::Function* func, int threadId);

    // 克隆基本块
    sysy::BasicBlock* cloneBasicBlock(sysy::BasicBlock* original, sysy::Function* func,
                                    const std::string& suffix, std::map<sysy::Value*, sysy::Value*>& valueMap);

    // 克隆指令
    sysy::Instruction* cloneInstruction(sysy::Instruction* original, sysy::BasicBlock* newBB,
                                      std::map<sysy::Value*, sysy::Value*>& valueMap);

    // 修复SSA引用
    void fixSSAReferences(const std::vector<sysy::BasicBlock*>& clonedBlocks,
                         std::map<sysy::Value*, sysy::Value*>& valueMap);

    // 调整循环边界
    void adjustLoopBounds(IRpass::Loop* clonedLoop, sysy::Value* start, sysy::Value* end, int threadId);

    // 私有化变量
    void privatizeVariables(IRpass::Loop* clonedLoop, const std::vector<sysy::Value*>& privateVars);
};

/**
 * @brief 简化的代码生成器
 */
class SimpleCodeGenerator {
public:
    SimpleCodeGenerator() = default;
    ~SimpleCodeGenerator() = default;

    // 生成线程管理代码
    void generateThreadManagement(const TransformResult& result, sysy::Function* func);

private:
    // 生成fork块
    sysy::BasicBlock* generateForkBlock(sysy::Function* func, int numThreads,
                                      const std::vector<IRpass::Loop*>& parallelLoops);

    // 生成join块
    sysy::BasicBlock* generateJoinBlock(sysy::Function* func, int numThreads,
                                      const std::vector<sysy::PhiInst*>& mergePhis);

    // 生成同步屏障
    void generateBarrier(sysy::BasicBlock* block, int threadId);

    // 生成运行时调用
    sysy::CallInst* generateRuntimeCall(sysy::BasicBlock* block, const std::string& funcName,
                                      const std::vector<sysy::Value*>& args);
};

/**
 * @brief 性能优化分析结果
 */
struct PerformanceOptimizationResult {
    bool canOptimize = false;
    std::string reason;
    int estimatedSpeedup = 1;

    // 循环优化机会
    bool canUnroll = false;
    bool canVectorize = false;
    bool canEliminateBounds = false;
    bool canEliminateBranches = false;
    bool canPrivatizeScalars = false;

    // 循环信息
    int iterationCount = 0;
    sysy::Value* inductionVar = nullptr;
    std::vector<sysy::Value*> privateVars;
    std::vector<sysy::Value*> invariantVars;

    // 优化参数
    int unrollFactor = 1;
    int vectorWidth = 1;
};





/**
 * @brief 性能导向的循环分析器
 */
class PerformanceLoopAnalyzer {
public:
    PerformanceLoopAnalyzer() = default;
    ~PerformanceLoopAnalyzer() = default;

    // 分析循环结构
    LoopCharacteristics analyzeLoopStructure(IRpass::Loop* loop);

    // 分析性能优化机会
    PerformanceOptimizationResult analyzeOptimizationOpportunities(IRpass::Loop* loop);

    // 具体的优化分析
    bool canUnrollLoop(IRpass::Loop* loop, int& factor);
    bool canEliminateBoundsChecks(IRpass::Loop* loop);
    bool canEliminateBranches(IRpass::Loop* loop);
    bool canPrivatizeScalars(IRpass::Loop* loop, std::vector<sysy::Value*>& vars);
    bool canHoistInvariants(IRpass::Loop* loop, std::vector<sysy::Value*>& vars);

private:
    // 检查是否为规范for循环
    bool isCanonicalForLoop(IRpass::Loop* loop, LoopCharacteristics& chars);
    
    // 分析归纳变量
    bool analyzeInductionVariable(IRpass::Loop* loop, LoopCharacteristics& chars);
    
    // 检查外部副作用
    bool hasExternalSideEffects(IRpass::Loop* loop);
    
    // 简化的别名分析
    bool mayAlias(sysy::Value* addr1, sysy::Value* addr2, IRpass::Loop* loop);
    
    // 检查循环携带依赖
    bool hasLoopCarriedDependence(IRpass::Loop* loop);
    
    // 计算迭代次数
    int calculateIterationCount(const LoopCharacteristics& chars);
};

/**
 * @brief 性能导向的循环变换器
 */
class PerformanceLoopTransformer {
public:
    PerformanceLoopTransformer() = default;
    ~PerformanceLoopTransformer() = default;

    // 应用性能优化
    bool applyOptimizations(IRpass::Loop* loop, sysy::Function* func,
                           const PerformanceOptimizationResult& analysis);

private:
    // 循环展开
    bool unrollLoop(IRpass::Loop* loop, sysy::Function* func, int factor);

    // 消除边界检查
    bool eliminateBoundsChecks(IRpass::Loop* loop);

    // 消除分支
    bool eliminateBranches(IRpass::Loop* loop);

    // 标量私有化
    bool privatizeScalars(IRpass::Loop* loop, const std::vector<sysy::Value*>& vars);

    // 循环不变量外提
    bool hoistInvariants(IRpass::Loop* loop, const std::vector<sysy::Value*>& vars);

    // 强度削减
    bool strengthReduction(IRpass::Loop* loop);

    // 循环去开关化
    bool unswitchLoop(IRpass::Loop* loop);
};



/**
 * @brief 主要的并行化管理器
 */
class SimpleAutoParallelizer {
public:
    SimpleAutoParallelizer();
    ~SimpleAutoParallelizer() = default;

    // 快速判定是否可并行
    bool quickParallelCheck(IRpass::Loop* loop);
    
    // 分析循环
    ParallelizationResult analyzeLoop(IRpass::Loop* loop);
    
    // 变换循环
    bool transformLoop(IRpass::Loop* loop, sysy::Function* func);

public:
    SimpleLoopAnalyzer analyzer;

private:
    SimpleLoopTransformer transformer;
    SimpleCodeGenerator codeGen;
    
    // 配置参数
    static constexpr int MIN_PARALLEL_ITERATIONS = 100;
    static constexpr int DEFAULT_NUM_THREADS = 4;
    static constexpr int MAX_LOOP_DEPTH = 3;
    
    // SSA修复
    void fixSSAAfterParallelization(const TransformResult& result, sysy::Function* func);
    
    // 创建合并Phi节点
    sysy::PhiInst* createMergePhi(sysy::BasicBlock* mergeBlock, 
                                 const std::vector<sysy::Value*>& values,
                                 const std::vector<sysy::BasicBlock*>& blocks);
};

/**
 * @brief 自动并行化Pass
 */
class SimpleAutoParallelizationPass : public FunctionPass {
public:
    SimpleAutoParallelizationPass() : FunctionPass("SimpleAutoParallelization") {}
    ~SimpleAutoParallelizationPass() = default;

    bool runOnTarget(sysy::Function* function) override;
    std::string getName() const { return "SimpleAutoParallelization"; }

private:
    SimpleAutoParallelizer parallelizer;

    // 统计信息
    int totalLoopsAnalyzed = 0;
    int loopsParallelized = 0;
    
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace IRpass
