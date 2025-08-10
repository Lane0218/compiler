#pragma once
#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include <vector>
#include <set>
#include <map>
#include <optional>
#include <cstdint>

using namespace sysy;

namespace IRpass {

// 依赖类型
enum class DependenceType {
    None,       // 无依赖
    Flow,       // RAW (Read After Write)
    Anti,       // WAR (Write After Read)
    Output,     // WAW (Write After Write)
    Reduction   // 归约依赖
};

// 内存访问信息
struct MemoryAccess {
    int id = -1;                              // 访问的唯一ID
    const sysy::Instruction* inst = nullptr;  // 对应的指令
    const sysy::Value* base = nullptr;        // 数组基址
    const sysy::Value* index = nullptr;       // 索引表达式
    bool isRead = false;
    bool isWrite = false;
};

// 依赖边
struct DepEdge {
    int from_id = -1;
    int to_id = -1;
    DependenceType type = DependenceType::None;
    std::optional<int> distance;  // 依赖距离，未知时为nullopt
    
    bool operator<(const DepEdge& other) const {
        if (from_id != other.from_id) return from_id < other.from_id;
        if (to_id != other.to_id) return to_id < other.to_id;
        return static_cast<int>(type) < static_cast<int>(other.type);
    }
};

// 并行化策略
enum class ParallelStrategy {
    None,
    SimpleParallel,     // 纯并行
    ReductionParallel,  // 含归约的并行
    PipelineParallel    // 流水线并行
};

// 并行化分析结果
struct ParallelizationInfo {
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;
    
    // 变量分类
    std::vector<const sysy::Value*> inductionVars;  // 归纳变量
    std::vector<const sysy::Value*> reductionVars;  // 归约变量
    
    // 依赖分析
    std::vector<MemoryAccess> accesses;  // 内存访问
    std::set<DepEdge> dependencies;      // 依赖边
    
    // 收益评估
    std::optional<int64_t> estimatedIterations;
    double benefitScore = 0.0;
    
    // 调试信息
    std::vector<std::string> reasons;  // 不可并行的原因
};

// 并行化可行性分析Pass
class ParallelizabilityAnalysisPass : public GenericPass<sysy::Function> {
public:
    ParallelizabilityAnalysisPass() 
        : GenericPass<sysy::Function>("ParallelizabilityAnalysis") {}

    bool runOnTarget(sysy::Function* function) override;
    
    // 获取循环的并行化信息
    std::optional<ParallelizationInfo> getLoopInfo(const sysy::BasicBlock* loopHeader) const;
    
    // 获取所有循环的分析结果
    const std::map<const sysy::BasicBlock*, ParallelizationInfo>& getAllResults() const {
        return loopResults_;
    }

private:
    std::map<const sysy::BasicBlock*, ParallelizationInfo> loopResults_;
    
    // 核心分析方法
    ParallelizationInfo analyzeLoop(const IRpass::Loop& loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const IRpass::Loop& loop);
    std::set<DepEdge> analyzeDependencies(const std::vector<MemoryAccess>& accesses, const IRpass::Loop& loop);
    
    // 变量分析
    std::vector<const sysy::Value*> findInductionVars(const IRpass::Loop& loop);
    std::vector<const sysy::Value*> findReductionVars(const IRpass::Loop& loop);
    
    // 收益评估
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);
    
    // 辅助方法
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const IRpass::Loop& loop);
    bool isInductionVar(const sysy::Value* v, const IRpass::Loop& loop);
    bool isReductionVar(const sysy::Value* v, const IRpass::Loop& loop);
    bool isDefinedInLoop(const sysy::Value* v, const IRpass::Loop& loop);
};

} // namespace IRpass