//ParallelizabilityAnalysis.h
#pragma once
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/IRPassInfo.h"
#include <vector>
#include <set>
#include <map>
#include <optional>
#include <cstdint>

using namespace sysy;

namespace IRpass {

// 前置声明 - 内部实现细节
enum class DependenceType;
struct MemoryAccess;
struct DepEdge;

// 并行化策略
enum class ParallelStrategy {
    None,
    SimpleParallel,     // 纯并行
    ReductionParallel,  // 含归约的并行
    PipelineParallel    // 流水线并行
};

// PHI指令分析结果
struct PhiAnalysisResult {
    bool isValid = false;                    // 分析是否成功
    sysy::Value* inductionVar = nullptr;     // 主归纳变量（循环索引）
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量（如累加器）
    int phiCount = 0;                        // PHI指令总数
    std::vector<sysy::Value*> allPhiInsts;   // 所有PHI指令
    std::vector<std::string> analysisReasons; // 分析结果说明
};

// 并行化分析结果 - 核心数据结构
struct ParallelizationInfo {
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;

    // 变量分类
    std::vector<const Value*> inductionVars;  // 归纳变量
    std::vector<const Value*> reductionVars;  // 归约变量

    // PHI指令分析结果
    sysy::Value* inductionVar = nullptr;      // 主归纳变量
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量
    int phiCount = 0;                         // PHI指令数量

    // 收益评估
    std::optional<int64_t> estimatedIterations;
    double benefitScore = 0.0;

    // 调试信息
    std::vector<std::string> reasons;  // 不可并行的原因

    // 注意：内部依赖分析数据已移至实现文件中
    // 外部代码无需直接访问这些实现细节
};

// 并行化分析信息类 - 继承自AnalysisInfo，集成到IRPassInfo系统
class ParallelizabilityInfo : public AnalysisInfo<sysy::Function> {
public:
    ParallelizabilityInfo(sysy::Function* function)
        : AnalysisInfo<sysy::Function>(function, false) {}
    ~ParallelizabilityInfo() = default;

    // 公共接口 - 获取循环的并行化信息
    std::optional<ParallelizationInfo> getLoopParallelizationInfo(const BasicBlock* loopHeader) const;

    // 获取所有循环的分析结果
    const std::map<const BasicBlock*, ParallelizationInfo>& getAllResults() const {
        return loopResults_;
    }

    // AnalysisInfo接口实现
    void clear() override {
        loopResults_.clear();
        setValid(false);
    }

protected:
    void performAnalysis() override;

private:
    std::map<const BasicBlock*, ParallelizationInfo> loopResults_;

    // 内部分析方法 - 实现细节，外部不可见
    ParallelizationInfo analyzeLoop(const Loop* loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    std::set<DepEdge> analyzeDependencies(const std::vector<MemoryAccess>& accesses, const Loop* loop);
    std::vector<const Value*> findInductionVars(const Loop* loop);
    std::vector<const Value*> findReductionVars(const Loop* loop);
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const Loop* loop);
    bool isInductionVar(const Value* v, const Loop* loop);
    bool isReductionVar(const Value* v, const Loop* loop);
};

// 注意：ParallelizabilityAnalysisPass 已被移除
// 生产环境请使用 LoopBodyExtractPass 中的简化分析
// 如需完整的依赖分析，请使用 ParallelizabilityInfo 类

} // namespace IRpass