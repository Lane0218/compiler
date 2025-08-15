//ParallelizabilityAnalysis.h
#pragma once
#include "IR.h"
#include "analysis/LoopAnalysis.h"
#include "IRPassInfo.h"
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

// 并行化分析结果
struct ParallelizationInfo {
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;

    // 变量分类
    std::vector<const Value*> inductionVars;  // 归纳变量
    std::vector<const Value*> reductionVars;  // 归约变量

    // 兼容移植代码的字段
    const Value* inductionVar = nullptr;      // 主归纳变量
    const Value* generalInductionVar = nullptr; // 通用归纳变量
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
        : AnalysisInfo<sysy::Function>(function, false), loopInfo_(nullptr) {}
    ~ParallelizabilityInfo() = default;

    // 设置LoopInfo依赖
    void setLoopInfo(LoopInfo* loopInfo) { loopInfo_ = loopInfo; }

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
    LoopInfo* loopInfo_;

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

    // ==================== 移植的增强并行性检查方法 ====================

    // 增强的循环并行化分析（移植自LoopBodyExtract）
    ParallelizationInfo analyzeLoopEnhanced(const Loop* loop);

    // 检查是否有相同的内存位置访问
    bool isSameMemoryLocation(const Value* addr1, const Value* addr2);

    // 循环结构检查（增强版）
    bool isLoopStructureValidEnhanced(const struct SimpleLoopInfo& loop);

    // PHI指令分析（增强版）
    struct PhiAnalysisResult analyzePhiInstructionsEnhanced(const struct SimpleLoopInfo& loop);
    bool isPhiInstructionEnhanced(Value* value);

    // 归纳变量查找（增强版）
    Value* findInductionVariableEnhanced(const struct SimpleLoopInfo& loop);
    Value* findGeneralInductionVariableEnhanced(const struct SimpleLoopInfo& loop, Value* mainInductionVar);
    bool isBasicInductionVariableEnhanced(Value* phi, const struct SimpleLoopInfo& loop);
    bool isGeneralInductionVariableEnhanced(Value* phi, const struct SimpleLoopInfo& loop);

    // 依赖检查（增强版）
    bool hasLoopCarriedDependenciesEnhanced(const struct SimpleLoopInfo& loop);
    bool hasComplexControlFlowEnhanced(const struct SimpleLoopInfo& loop);
    bool mayAliasEnhanced(Value* addr1, Value* addr2);
    bool hasArrayIndexDependencyEnhanced(Value* storeAddr, Value* loadAddr);
};

} // namespace IRpass