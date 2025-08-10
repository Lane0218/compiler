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
    None,   // 无依赖
    Flow,   // RAW
    Anti,   // WAR
    Output, // WAW
    Reduction
};

// 内存访问信息（稳定ID + 只读视图）
struct MemoryAccess {
    int                 id = -1;                  // 稳定ID（由收集阶段赋值）
    const sysy::Instruction* inst = nullptr;      // 发生访问的指令
    const sysy::Value*  base = nullptr;           // 基址（数组/对象）
    const sysy::Value*  index = nullptr;          // 简化后的索引表达式(可选)
    bool                isRead = false;
    bool                isWrite = false;
};

// 依赖边
struct DepEdge {
    int a = -1; // access id
    int b = -1; // access id
    DependenceType type = DependenceType::None;
    // 依赖距离（可选；不可判定时为 std::nullopt）
    std::optional<int> distance;
    // 严格弱序，便于放进 std::set
    bool operator<(const DepEdge& o) const {
        if (a != o.a) return a < o.a;
        if (b != o.b) return b < o.b;
        return static_cast<int>(type) < static_cast<int>(o.type);
    }
};

// 并行化信息
struct ParallelizationInfo {
    bool isParallelizable = false;
    std::vector<const sysy::Value*> inductionVars;
    std::vector<const sysy::Value*> reductionVars;

    std::vector<MemoryAccess> accesses;   // 所有访问（含稳定ID）
    std::set<DepEdge>         deps;       // 依赖边集合

    std::optional<int64_t>    estimatedIterations; // 不可静态确定则 empty
    double                    benefitScore = 0.0;

    enum class Strategy {
        None,
        SimpleParallel,     // 纯并行
        ReductionParallel,  // 含归约
        PipelineParallel
    } strategy = Strategy::None;

    // 调试信息（可选）
    std::vector<std::string> nonParallelReasons;
};

// 并行化可行性分析 Pass
class ParallelizabilityAnalysisPass : public GenericPass<sysy::Function> {
public:
    ParallelizabilityAnalysisPass()
        : GenericPass<sysy::Function>("ParallelizabilityAnalysis") {}

    bool runOnTarget(sysy::Function* function) override;

    // 查询某个循环头的分析结果（若无则返回空）
    std::optional<ParallelizationInfo> getParallelizationInfo(const sysy::BasicBlock* loopHeader) const;

    // 全部分析结果
    const std::map<const sysy::BasicBlock*, ParallelizationInfo>& getAllLoopInfo() const {
        return loopInfo_;
    }

private:
    // 以循环头基本块为 key（LoopAnalysis 一般能给到）
    std::map<const sysy::BasicBlock*, ParallelizationInfo> loopInfo_;

    // —— 内部分析 —— //
    ParallelizationInfo analyzeLoop(const IRpass::Loop& loop);

    std::vector<MemoryAccess> collectMemoryAccesses(const IRpass::Loop& loop);
    std::set<DepEdge> analyzeDependencies(const IRpass::Loop& loop,
                                          const std::vector<MemoryAccess>& accs);
    bool hasLoopCarriedDependence(const MemoryAccess& a,
                                  const MemoryAccess& b,
                                  const IRpass::Loop& loop) const;

    std::vector<const sysy::Value*> detectInductionVariables(const IRpass::Loop& loop) const;
    std::vector<const sysy::Value*> detectReductionVariables(const IRpass::Loop& loop) const;

    std::optional<int64_t> estimateIterationCount(const IRpass::Loop& loop) const;
    double calculateParallelizationBenefit(const IRpass::Loop& loop,
                                           const ParallelizationInfo& info) const;

    ParallelizationInfo::Strategy selectStrategy(const ParallelizationInfo& info) const;

    // 辅助
    bool isArrayAccess(const sysy::Instruction* inst) const;
    const sysy::Value* extractBaseAddress(const sysy::Instruction* inst) const;
    const sysy::Value* extractIndexExpression(const sysy::Instruction* inst) const;

    bool isInductionVariable(const sysy::Value* v, const IRpass::Loop& loop) const;
    bool isReductionPattern(const sysy::Value* v, const IRpass::Loop& loop) const;
    bool isLoopInvariant(const sysy::Value* v, const IRpass::Loop& loop) const;

    bool isDefinedInLoop(const sysy::Value* v, const IRpass::Loop& loop) const;
    bool isUsedOutsideLoop(const sysy::Value* v, const IRpass::Loop& loop) const;

    int  analyzeDependenceDistance(const MemoryAccess& a,
                                   const MemoryAccess& b) const; // -1 表示未知

    // 兜底（分析失败时的保守路径）
    bool runFallbackAnalysis(sysy::Function* function);

    // 调试
    static const char* toString(ParallelizationInfo::Strategy s);
};

} // namespace IRpass
