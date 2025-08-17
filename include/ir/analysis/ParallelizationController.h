//ParallelizationController.h
#pragma once
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/DependenceAnalysis.h"
#include "ir/analysis/InductionVariableAnalysis.h"
#include "ir/IRPassInfo.h"
#include <vector>
#include <set>
#include <map>
#include <optional>
#include <cstdint>

using namespace sysy;

namespace IRpass {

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

// 并行化分析结果,对于loop
struct ParallelizationInfo {
    Loop loop;
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;

    // 变量分类
    std::vector<const Value*> reductionVars;  // 归约变量

    // PHI指令分析结果
    sysy::Value* inductionVar = nullptr;      // 主归纳变量
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量
    int phiCount = 0;                         // PHI指令数量

    // 归纳变量详细信息
    std::vector<InductionVariableInfo> detailedInductionVars;  // 详细归纳变量信息
    LoopInstructionInfo loopInstructionInfo;                   // 循环指令信息

    // 收益评估
    std::optional<int64_t> estimatedIterations;
    double benefitScore = 0.0;

    // 调试信息
    std::vector<std::string> reasons;  // 不可并行的原因
};

// 前置声明
class IRPassInfoManager;

// 并行化分析控制器类 - 协调各个分析模块
class ParallelizationController : public AnalysisInfo<sysy::Function> {
public:
    ParallelizationController(sysy::Function* function, IRPassInfoManager* passInfoManager = nullptr)
        : AnalysisInfo<sysy::Function>(function, false), passInfoManager_(passInfoManager) {}
    ~ParallelizationController() = default;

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
    IRPassInfoManager* passInfoManager_;  // 用于获取依赖的分析信息
    
    // 分析模块实例
    DependenceAnalyzer dependenceAnalyzer_;
    InductionVariableAnalyzer inductionAnalyzer_;

    // 内部分析方法
    ParallelizationInfo analyzeLoop(const Loop* loop);
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);
};

} // namespace IRpass
