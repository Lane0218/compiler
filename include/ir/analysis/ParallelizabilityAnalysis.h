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
enum class DirectionElement;
struct MemoryAccess;
struct DepEdge;
struct NestedLoopInfo;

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

// 归纳变量信息结构
struct InductionVariableInfo {
    sysy::PhiInst* phi = nullptr;           // 归纳变量的PHI节点
    sysy::Value* initValue = nullptr;       // 初始值
    sysy::Value* stepValue = nullptr;       // 步长值
    sysy::Instruction* stepInst = nullptr;  // 步长计算指令
    sysy::Value* boundValue = nullptr;      // 边界值 - 结束值
    sysy::Instruction* cmpInst = nullptr;   // 比较指令
    bool isValid = false;                   // 是否有效

    void print(std::ostream& os) const {
        os << "InductionVariableInfo:\n";
        // PHI节点信息
        if (phi) {
            std::string phiName = phi->getName();
            if (phiName.empty()) {
                phiName = "unnamed_phi";
            }
            os << "  phi: " << phiName << " (PHI节点)\n";
        } else {
            os << "  phi: null\n";
        }
        // 初值信息
        if (initValue) {
            os << "  initValue: " << initValue->getName();
            if (initValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(initValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else {
                os << " (类型: " << static_cast<int>(initValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  initValue: null\n";
        }
        // 步长值信息
        if (stepValue) {
            os << "  stepValue: " << stepValue->getName();
            if (stepValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(stepValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else {
                os << " (类型: " << static_cast<int>(stepValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  stepValue: null\n";
        }
        // 步长指令信息
        if (stepInst) {
            std::string stepName = stepInst->getName();
            if (stepName.empty()) {
                stepName = "unnamed_inst";
            }
            os << "  stepInst: " << stepName << " (" << stepInst->getOpcodeName() << ")\n";
        } else {
            os << "  stepInst: null\n";
        }
        // 边界值信息
        if (boundValue) {
            os << "  boundValue: " << boundValue->getName();
            if (boundValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(boundValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else if (boundValue->getKind() == sysy::Value::kLoad) {
                os << " (Load指令)";
            } else {
                os << " (类型: " << static_cast<int>(boundValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  boundValue: null\n";
        }
        // 比较指令信息
        if (cmpInst) {
            os << "  cmpInst: " << cmpInst->getName() << " (类型: " << static_cast<int>(cmpInst->getKind()) << ")\n";
        } else {
            os << "  cmpInst: null\n";
        }
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 循环相关指令信息结构
struct LoopInstructionInfo {
    std::vector<InductionVariableInfo> inductionVars;  // 归纳变量列表
    std::vector<sysy::PhiInst*> otherPhis;            // 其他PHI节点
    std::vector<sysy::Instruction*> bodyInsts;        // 循环体指令
    bool isValid = false;                             // 是否有效

    void print(std::ostream& os) const {
        os << "LoopInstructionInfo:\n";
        os << "  inductionVars: " << inductionVars.size() << " variables\n";
        for (size_t i = 0; i < inductionVars.size(); ++i) {
            os << "  [" << i << "] ";
            inductionVars[i].print(os);
        }
        os << "  otherPhis: " << otherPhis.size() << " phi nodes\n";
        os << "  bodyInsts: " << bodyInsts.size() << " instructions\n";
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 并行化分析结果,对于loop
struct ParallelizationInfo {
    Loop loop;
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;

    // 变量分类
   // std::vector<const Value*> inductionVars;  // 归纳变量
    std::vector<const Value*> reductionVars;  // 归约变量

    // PHI指令分析结果
    sysy::Value* inductionVar = nullptr;      // 主归纳变量
    sysy::Value* generalInductionVar = nullptr; // 通用归纳变量
    int phiCount = 0;                         // PHI指令数量

    // 归纳变量详细信息
    std::vector<InductionVariableInfo> detailedInductionVars;  // ####新的详细归纳变量信息
    LoopInstructionInfo loopInstructionInfo;                   // 循环指令信息

    // 收益评估
    std::optional<int64_t> estimatedIterations;
    double benefitScore = 0.0;

    // 调试信息
    std::vector<std::string> reasons;  // 不可并行的原因
};

// 前置声明
class IRPassInfoManager;

// 并行化分析信息类 - 继承自AnalysisInfo，集成到IRPassInfo系统
class ParallelizabilityInfo : public AnalysisInfo<sysy::Function> {
public:
    ParallelizabilityInfo(sysy::Function* function, IRPassInfoManager* passInfoManager = nullptr)
        : AnalysisInfo<sysy::Function>(function, false), passInfoManager_(passInfoManager) {}
    ~ParallelizabilityInfo() = default;

    // 公共接口 - 获取循环的并行化信息
    std::optional<ParallelizationInfo> getLoopParallelizationInfo(const BasicBlock* loopHeader) const;

    // 获取所有循环的分析结果
    const std::map<const BasicBlock*, ParallelizationInfo>& getAllResults() const {
        return loopResults_;
    }

    // 归纳变量分析函数 - 公有接口
    InductionVariableInfo analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi);
    LoopInstructionInfo analyzeLoopInstructions(Loop* loop);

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

    // 内部分析方法 - 实现细节，外部不可见
    ParallelizationInfo analyzeLoop(const Loop* loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    std::set<DepEdge> analyzeDependenciesWithInfo(const std::vector<MemoryAccess>& accesses, const ParallelizationInfo& info);
    std::vector<const Value*> findReductionVars(const Loop* loop);
    double calculateBenefit(const ParallelizationInfo& info);
    ParallelStrategy selectStrategy(const ParallelizationInfo& info);
    bool hasLoopCarriedDepWithInfo(const MemoryAccess& a, const MemoryAccess& b, const ParallelizationInfo& info);
    bool hasIndexConflict(const Value* indexA, const Value* indexB, const Value* inductionVar);
    bool extractLinearPattern(const Value* index, const Value* inductionVar, int& coefficient, int& constant);
    bool isInductionVar(const Value* v, const Loop* loop);
    bool isReductionVar(const Value* v, const Loop* loop);

    // 新增：嵌套循环并行化判定函数
    DepEdge analyzeNestedLoopDependence(const MemoryAccess& a, const MemoryAccess& b, const NestedLoopInfo& nestedInfo);
    bool canParallelizeLevel(int level, const std::vector<DepEdge>& dependencies);
};

// 注意：ParallelizabilityAnalysisPass 已被移除
// 生产环境请使用 LoopBodyExtractPass 中的简化分析
// 如需完整的依赖分析，请使用 ParallelizabilityInfo 类

} // namespace IRpass