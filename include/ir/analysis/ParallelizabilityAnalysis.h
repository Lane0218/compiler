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

// 嵌套循环信息
struct NestedLoopInfo {
    std::vector<const Loop*> loops;  // 从外到内的循环层次
    std::vector<sysy::Value*> inductionVars;  // 各层归纳变量
    int depth = 0;  // 嵌套深度

    bool isValid() const {
        return depth > 0 && loops.size() == static_cast<size_t>(depth) &&
               inductionVars.size() == static_cast<size_t>(depth);
    }
};

// 内存访问信息
struct MemoryAccess {
    int id = -1;                              // 访问的唯一ID
    const sysy::Instruction* inst = nullptr;  // 对应的指令
    const sysy::Value* base = nullptr;        // 数组基址
    std::vector<const sysy::Value*> indices;  // 多维索引表达式
    bool isRead = false;
    bool isWrite = false;
    NestedLoopInfo nestedInfo;  // 嵌套循环信息
};

// 方向向量元素
enum class DirectionElement {
    Zero = 0,    // =
    Positive = 1, // <
    Negative = -1, // >
    Star = 2     // * (任意)
};

// 依赖边
struct DepEdge {
    int from_id = -1;
    int to_id = -1;
    DependenceType type = DependenceType::None;
    std::vector<int> distances;  // 各层的依赖距离
    std::vector<DirectionElement> directionVector;  // 方向向量
    int dependenceLevel = -1;  // 依赖层次（最外层为1）

    bool operator<(const DepEdge& other) const {
        if (from_id != other.from_id) return from_id < other.from_id;
        if (to_id != other.to_id) return to_id < other.to_id;
        return static_cast<int>(type) < static_cast<int>(other.type);
    }

    // 检查是否为特定层次的依赖
    bool hasLevelDependence(int level) const {
        if (level <= 0 || level > static_cast<int>(directionVector.size())) {
            return false;
        }

        // 检查前面的层次是否都为0，当前层次是否为1
        for (int i = 0; i < level - 1; ++i) {
            if (directionVector[i] != DirectionElement::Zero) {
                return false;
            }
        }
        return directionVector[level - 1] == DirectionElement::Positive;
    }
};

// 辅助函数
inline bool isLoadInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kLoad;
}

inline bool isStoreInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kStore;
}

inline bool isPhiInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kPhi;
}

inline bool isBinaryInst(const sysy::Instruction* inst) {
    return inst && inst->isBinary();
}


// 并行化策略
enum class ParallelStrategy {
    None,
    SimpleParallel,     // 纯并行
    ReductionParallel,  // 含归约的并行
    PipelineParallel    // 流水线并行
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



// 基础循环分析信息（不包含并行化决策）
struct LoopAnalysisInfo {
    Loop loop;
    std::vector<InductionVariableInfo> inductionVars;
    std::vector<MemoryAccess> memoryAccesses;
    std::vector<const Value*> reductionVars;
    double estimatedBenefit = 0.0;
    std::optional<int64_t> estimatedIterations;
    std::vector<std::string> analysisNotes;  // 分析过程记录
};

// 嵌套循环组
struct NestedLoopGroup {
    std::vector<const Loop*> levels;           // 从外到内的循环层次
    std::vector<LoopAnalysisInfo*> levelInfos; // 对应的分析信息
    std::set<DepEdge> dependencies;            // 整个嵌套结构的依赖关系
    int depth = 0;                             // 嵌套深度

    bool isValid() const {
        return depth > 0 && levels.size() == levelInfos.size();
    }
};

// 并行化决策结果
struct ParallelizationInfo {
    Loop loop;
    bool isParallelizable = false;
    ParallelStrategy strategy = ParallelStrategy::None;
    int selectedLevel = -1;  // 在嵌套结构中被选中的层次（-1表示未选中）

    // 从基础分析信息中复制的关键信息
    std::vector<InductionVariableInfo> detailedInductionVars;
    std::vector<const Value*> reductionVars;
    double benefitScore = 0.0;
    std::optional<int64_t> estimatedIterations;

    // 决策信息
    std::vector<std::string> reasons;  // 并行化决策原因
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
    std::vector<InductionVariableInfo> analyzeInductionVariables(Loop* loop);

    // AnalysisInfo接口实现
    void clear() override {
        loopResults_.clear();
        setValid(false);
    }

protected:
    void performAnalysis() override;

private:
    // 两阶段分析的数据结构
    std::map<const BasicBlock*, LoopAnalysisInfo> loopBasicInfo_;      // 阶段一：基础分析信息
    std::vector<NestedLoopGroup> nestedLoopGroups_;                    // 嵌套循环组
    std::map<const BasicBlock*, ParallelizationInfo> loopResults_;     // 阶段二：并行化决策结果

    IRPassInfoManager* passInfoManager_;  // 用于获取依赖的分析信息

    // 阶段一：基础分析方法
    LoopAnalysisInfo analyzeLoopBasics(const Loop* loop);
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    std::vector<const Value*> findReductionVars(const Loop* loop);
    std::optional<int64_t> estimateLoopIterations(const Loop* loop, const std::vector<InductionVariableInfo>& inductionVars);
    double calculateBasicBenefit(const LoopAnalysisInfo& info);

    // 阶段二：嵌套循环组构建和并行化决策
    void buildNestedLoopRelationships();
    void makeGlobalParallelizationDecisions();
    std::set<DepEdge> analyzeNestedDependencies(const NestedLoopGroup& group);
    int findBestParallelLevel(const NestedLoopGroup& group);
    void markParallelizationDecisions(const NestedLoopGroup& group, int bestLevel);

    // 工具方法
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const LoopAnalysisInfo& info);
    bool hasIndexConflict(const Value* indexA, const Value* indexB, const Value* inductionVar);
    bool extractLinearPattern(const Value* index, const Value* inductionVar, int& coefficient, int& constant);
    bool isInductionVar(const Value* v, const Loop* loop);
    bool isReductionVar(const Value* v, const Loop* loop);
    ParallelStrategy selectStrategy(const LoopAnalysisInfo& info);

    DepEdge analyzeNestedLoopDependence(const MemoryAccess& a, const MemoryAccess& b, const NestedLoopInfo& nestedInfo);
    bool canParallelizeLevel(int level, const std::vector<DepEdge>& dependencies);

    // 嵌套循环构建函数
    NestedLoopInfo buildNestedLoopInfo(const Loop* outerLoop);

    // 调试和测试函数
    void printAnalysisResults();
};

// 注意：ParallelizabilityAnalysisPass 已被移除
// 生产环境请使用 LoopBodyExtractPass 中的简化分析
// 如需完整的依赖分析，请使用 ParallelizabilityInfo 类

} // namespace IRpass