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
    const Instruction* inst = nullptr;        // 对应的指令
    const Value* base = nullptr;              // 数组基址
    const Value* index = nullptr;             // 索引表达式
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

// PHI指令分析结果
struct PhiAnalysisResult {
    bool isValid = false;                    // 分析是否成功
    sysy::Value* inductionVar = nullptr;     // 主归纳变量（循环索引）
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量（如累加器）
    int phiCount = 0;                        // PHI指令总数
    std::vector<sysy::Value*> allPhiInsts;   // 所有PHI指令
    std::vector<std::string> analysisReasons; // 分析结果说明
};

// 并行化分析结果
struct ParallelizationInfo {
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;

    // 变量分类
    std::vector<const Value*> inductionVars;  // 归纳变量
    std::vector<const Value*> reductionVars;  // 归约变量

    // PHI指令分析结果（新增）
    sysy::Value* inductionVar = nullptr;      // 主归纳变量
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量
    int phiCount = 0;                         // PHI指令数量

    // 依赖分析
    std::vector<MemoryAccess> accesses;  // 内存访问
    std::set<DepEdge> dependencies;      // 依赖边

    // 收益评估
    std::optional<int64_t> estimatedIterations;
    double benefitScore = 0.0;

    // 调试信息
    std::vector<std::string> reasons;  // 不可并行的原因
};

// 并行化分析信息类 - 继承自AnalysisInfo，集成到IRPassInfo系统
class ParallelizabilityInfo : public AnalysisInfo<sysy::Function> {
public:
    ParallelizabilityInfo(sysy::Function* function)
        : AnalysisInfo<sysy::Function>(function, false) {}
    ~ParallelizabilityInfo() = default;

    // 获取循环的并行化信息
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

    // 核心分析方法 - 使用LoopInfo提供的Loop对象
    ParallelizationInfo analyzeLoop(const Loop* loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    std::set<DepEdge> analyzeDependencies(const std::vector<MemoryAccess>& accesses, const Loop* loop);

    // 变量分析 - 利用LoopAnalysis已有的功能
    std::vector<const Value*> findInductionVars(const Loop* loop);
    std::vector<const Value*> findReductionVars(const Loop* loop);

    // 收益评估
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);

    // 辅助方法
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const Loop* loop);
    bool isInductionVar(const Value* v, const Loop* loop);
    bool isReductionVar(const Value* v, const Loop* loop);
};

// 并行化可行性分析Pass - 依赖现有的LoopAnalysis结果
//
// 注意：这是一个研究版本的完整依赖分析框架
// 当前版本有一些逻辑问题，主要用于研究和未来改进
// 生产环境请使用 LoopBodyExtractPass 中的简化分析
//
// TODO: 修复核心依赖检测逻辑后可考虑集成到主框架
class ParallelizabilityAnalysisPass {
public:
    ParallelizabilityAnalysisPass() = default;
    ~ParallelizabilityAnalysisPass() = default;

    // 分析接口：分析函数的并行化信息
    void analyze(Function* function, LoopInfo* loopInfo);

    // 获取循环的并行化信息
    std::optional<ParallelizationInfo> getLoopInfo(const BasicBlock* loopHeader) const;

    // 获取所有循环的分析结果
    const std::map<const BasicBlock*, ParallelizationInfo>& getAllResults() const {
        return loopResults_;
    }

private:
    std::map<const BasicBlock*, ParallelizationInfo> loopResults_;

    // 核心分析方法 - 直接使用Loop对象而不重新构建
    ParallelizationInfo analyzeLoop(const Loop* loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    std::set<DepEdge> analyzeDependencies(const std::vector<MemoryAccess>& accesses, const Loop* loop);

    // 变量分析 - 利用LoopAnalysis已有的功能
    std::vector<const Value*> findInductionVars(const Loop* loop);
    std::vector<const Value*> findReductionVars(const Loop* loop);

    // 收益评估
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);

    // 辅助方法
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const Loop* loop);
    bool isInductionVar(const Value* v, const Loop* loop);
    bool isReductionVar(const Value* v, const Loop* loop);
};

} // namespace IRpass