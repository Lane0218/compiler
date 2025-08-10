#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include <vector>
#include <set>
#include <map>

namespace IRpass {

// 依赖类型
enum class DependenceType {
    NONE,           // 无依赖
    FLOW,           // 流依赖 (RAW)
    ANTI,           // 反依赖 (WAR)  
    OUTPUT,         // 输出依赖 (WAW)
    REDUCTION       // 归约依赖
};

// 内存访问信息
struct MemoryAccess {
    sysy::Instruction* instruction;
    sysy::Value* baseAddress;
    sysy::Value* indexExpression;
    bool isRead;
    bool isWrite;
    
    MemoryAccess(sysy::Instruction* inst, sysy::Value* base, sysy::Value* index, bool read, bool write)
        : instruction(inst), baseAddress(base), indexExpression(index), isRead(read), isWrite(write) {}
};

// 循环并行化信息
struct ParallelizationInfo {
    bool isParallelizable = false;
    std::vector<sysy::Value*> inductionVars;
    std::vector<sysy::Value*> reductionVars;
    std::set<std::pair<MemoryAccess*, MemoryAccess*>> dependencies;
    std::map<sysy::Value*, DependenceType> dependenceTypes;
    int estimatedIterations = -1;
    double parallelizationBenefit = 0.0;
    
    // 并行化策略
    enum Strategy {
        NONE_STRATEGY,
        SIMPLE_PARALLEL,    // 简单并行化
        REDUCTION_PARALLEL, // 带归约的并行化
        PIPELINE_PARALLEL   // 流水线并行化
    } strategy = NONE_STRATEGY;
};

// 并行化可行性分析Pass
class ParallelizabilityAnalysisPass : public GenericPass<sysy::Function> {
public:
    ParallelizabilityAnalysisPass() : GenericPass<sysy::Function>("ParallelizabilityAnalysis") {}
    
    bool runOnTarget(sysy::Function* function) override;
    
    // 获取循环的并行化信息
    ParallelizationInfo getParallelizationInfo(const ParallelLoopInfo& loop) const;

    // 获取所有分析结果
    const std::map<sysy::BasicBlock*, ParallelizationInfo>& getAllLoopInfo() const {
        return loopInfo;
    }
    
private:
    std::map<sysy::BasicBlock*, ParallelizationInfo> loopInfo;
    
    // 分析单个循环的并行化可行性
    ParallelizationInfo analyzeLoop(const Loop& loop);
    
    // 依赖分析
    std::set<std::pair<MemoryAccess*, MemoryAccess*>> analyzeDependencies(const Loop& loop);
    
    // 检测循环携带依赖
    bool hasLoopCarriedDependence(const MemoryAccess& access1, const MemoryAccess& access2, 
                                 const Loop& loop);
    
    // 归纳变量分析
    std::vector<sysy::Value*> detectInductionVariables(const Loop& loop);
    
    // 归约变量分析
    std::vector<sysy::Value*> detectReductionVariables(const Loop& loop);
    
    // 内存访问分析
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop& loop);
    
    // 估算循环迭代次数
    int estimateIterationCount(const Loop& loop);
    
    // 计算并行化收益
    double calculateParallelizationBenefit(const Loop& loop, const ParallelizationInfo& info);
    
    // 选择并行化策略
    ParallelizationInfo::Strategy selectParallelizationStrategy(const ParallelizationInfo& info);
    
    // 辅助函数
    bool isArrayAccess(sysy::Instruction* inst);
    sysy::Value* extractBaseAddress(sysy::Instruction* inst);
    sysy::Value* extractIndexExpression(sysy::Instruction* inst);
    bool isInductionVariable(sysy::Value* value, const Loop& loop);
    bool isReductionPattern(sysy::Value* value, const Loop& loop);
    bool isLoopInvariant(sysy::Value* value, const ParallelLoopInfo& loop);
    bool isLoopHeader(sysy::BasicBlock* bb);
    bool runFallbackAnalysis(sysy::Function* function);

    // 调试和输出函数
    std::string getStrategyName(ParallelizationInfo::Strategy strategy);
    void printNonParallelizableReasons(const ParallelizationInfo& info);

    // Pass间通信
    template<typename PassType>
    PassType* getAnalysisPass();

    // 依赖距离分析
    int analyzeDependenceDistance(const MemoryAccess& access1, const MemoryAccess& access2);

    // 数据流分析
    bool isDefinedInLoop(sysy::Value* value, const Loop& loop);
    bool isUsedOutsideLoop(sysy::Value* value, const Loop& loop);
};

} // namespace IRpass
