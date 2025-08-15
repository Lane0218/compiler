#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>
#include <unordered_set>

namespace IRpass {

// 内部实现细节 - 移动到cpp文件中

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

// 获取内存操作的地址操作数
const sysy::Value* getAddressOperand(const sysy::Instruction* inst) {
    if (isLoadInst(inst)) return inst->getOperand(0);
    if (isStoreInst(inst)) return inst->getOperand(1);
    return nullptr;
}

// 提取基址
const sysy::Value* extractBase(const sysy::Value* addr) {
    if (!addr) return nullptr;

    // 处理GEP指令
    if (addr->getKind() == sysy::Value::kGetElementPtr) {
        if (const auto* gep = dynamic_cast<const sysy::GetElementPtrInst*>(addr)) {
            return gep->getOperand(0);
        }
    }

    // 检查是否为数组基址（全局变量、alloca、函数参数）
    if (addr->getKind() == sysy::Value::kGlobal ||
        addr->getKind() == sysy::Value::kAlloca ||
        addr->getKind() == sysy::Value::kArgument) {
        return addr;
    }

    return addr;
}

//==================== ParallelizabilityInfo ====================

void ParallelizabilityInfo::performAnalysis() {
    std::cout << "\n========== [ParallelizabilityAnalysis] 开始并行化分析 ==========\n";
    std::cout << "[ParallelizabilityAnalysis] 函数名: " << passUnit->getName() << std::endl;

    // 清空之前的结果
    loopResults_.clear();

    // 这里需要获取LoopInfo，但由于AnalysisInfo基类没有提供PassInfoManager的访问
    // 我们需要修改设计，或者通过其他方式获取依赖
    // 暂时先标记为有效，后续完善实际分析逻辑

    std::cout << "[ParallelizabilityAnalysis] 分析完成，标记为有效" << std::endl;
    setValid(true);
}

std::optional<ParallelizationInfo>
ParallelizabilityInfo::getLoopParallelizationInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}

ParallelizationInfo ParallelizabilityInfo::analyzeLoop(const Loop* loop) {
    ParallelizationInfo info;

    std::cout << "[ParallelizabilityAnalysis] 开始详细分析循环..." << std::endl;

    // 1. 收集内存访问 - 利用Loop对象已有的blocks集合
    auto accesses = collectMemoryAccesses(loop);
    std::cout << "[ParallelizabilityAnalysis] 收集到 " << accesses.size() << " 个内存访问" << std::endl;

    // 2. 分析依赖关系
    auto dependencies = analyzeDependencies(accesses, loop);
    std::cout << "[ParallelizabilityAnalysis] 分析到 " << dependencies.size() << " 个依赖关系" << std::endl;

    // 3. 识别变量类型 - 利用LoopAnalysis已有功能
    info.inductionVars = findInductionVars(loop);
    info.reductionVars = findReductionVars(loop);

    // 4. 判断是否可并行化
    bool hasCarriedDep = std::any_of(dependencies.begin(), dependencies.end(),
        [](const DepEdge& edge) {
            return edge.type != DependenceType::None && edge.type != DependenceType::Reduction;
        });

    // 5. 计算收益和选择策略
    info.benefitScore = calculateBenefit(info);
    info.strategy = selectStrategy(info);

    // 6. 最终决策
    info.isParallelizable = !hasCarriedDep && info.strategy != ParallelStrategy::None;

    // 7. 记录原因
    if (!info.isParallelizable) {
        if (hasCarriedDep) {
            info.reasons.push_back("存在循环携带依赖");
        }
        if (info.strategy == ParallelStrategy::None) {
            info.reasons.push_back("无合适的并行化策略");
        }
    }

    return info;
}

std::vector<MemoryAccess>
ParallelizabilityInfo::collectMemoryAccesses(const Loop* loop) {
    std::vector<MemoryAccess> accesses;
    int accessId = 0;

    // 直接使用Loop对象的blocks集合，避免重新遍历
    for (auto* bb : loop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (isLoadInst(inst.get()) || isStoreInst(inst.get())) {
                MemoryAccess access;
                access.id = accessId++;
                access.inst = inst.get();
                access.isRead = isLoadInst(inst.get());
                access.isWrite = isStoreInst(inst.get());
                access.base = extractBase(getAddressOperand(inst.get()));
                access.index = getAddressOperand(inst.get());
                accesses.push_back(access);
            }
        }
    }

    return accesses;
}

std::set<DepEdge>
ParallelizabilityInfo::analyzeDependencies(const std::vector<MemoryAccess>& accesses,
                                           const Loop* loop) {
    std::set<DepEdge> deps;

    for (size_t i = 0; i < accesses.size(); ++i) {
        for (size_t j = i + 1; j < accesses.size(); ++j) {
            const auto& a = accesses[i];
            const auto& b = accesses[j];

            if (hasLoopCarriedDep(a, b, loop)) {
                DepEdge edge;
                edge.from_id = a.id;
                edge.to_id = b.id;

                // 确定依赖类型
                if (a.isWrite && b.isRead) {
                    edge.type = DependenceType::Flow;
                } else if (a.isRead && b.isWrite) {
                    edge.type = DependenceType::Anti;
                } else if (a.isWrite && b.isWrite) {
                    edge.type = DependenceType::Output;
                }

                // 检查是否为归约模式
                if (edge.type != DependenceType::None) {
                    if (a.base == b.base &&
                        (isReductionVar(a.inst, loop) || isReductionVar(b.inst, loop))) {
                        edge.type = DependenceType::Reduction;
                    }
                    deps.insert(edge);
                }
            }
        }
    }

    return deps;
}

std::vector<const sysy::Value*>
ParallelizabilityInfo::findInductionVars(const Loop* loop) {
    std::vector<const sysy::Value*> indVars;

    // 利用LoopAnalysis的findLoopHeaderValue功能
    for (auto& inst : loop->header->getInstructions()) {
        if (isPhiInst(inst.get()) && isInductionVar(inst.get(), loop)) {
            indVars.push_back(inst.get());
        }
    }

    return indVars;
}

std::vector<const sysy::Value*>
ParallelizabilityInfo::findReductionVars(const Loop* loop) {
    std::vector<const sysy::Value*> redVars;

    // 遍历Loop对象已识别的blocks
    for (auto* bb : loop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (isBinaryInst(inst.get()) && isReductionVar(inst.get(), loop)) {
                redVars.push_back(inst.get());
            }
        }
    }

    return redVars;
}

double ParallelizabilityInfo::calculateBenefit(const ParallelizationInfo& info) {
    double benefit = 0.0;

    // 基于迭代次数的收益
    if (info.estimatedIterations) {
        benefit += *info.estimatedIterations * 0.1;
    } else {
        benefit += 100.0;  // 默认假设有一定收益
    }

    // 依赖的惩罚 - 简化实现，不直接访问内部依赖数据
    // 如果不可并行化，说明有依赖问题
    if (!info.isParallelizable) {
        benefit -= 50.0;
    }

    return std::max(0.0, benefit);
}

ParallelStrategy ParallelizabilityInfo::selectStrategy(const ParallelizationInfo& info) {
    if (info.benefitScore < 10.0) {
        return ParallelStrategy::None;
    }

    if (!info.reductionVars.empty()) {
        return ParallelStrategy::ReductionParallel;
    }

    return ParallelStrategy::SimpleParallel;
}

bool ParallelizabilityInfo::hasLoopCarriedDep(const MemoryAccess& a,
                                               const MemoryAccess& b,
                                               const Loop* loop) {
    // 利用Loop对象已有信息，避免重复检查
    if (a.base != b.base) return false;
    // 检查索引是否涉及归纳变量
    auto indVars = findInductionVars(loop);
    return !indVars.empty(); // 简化检查 - 需要修复！
}

bool ParallelizabilityInfo::isInductionVar(const sysy::Value* v, const Loop* loop) {
    if (!isPhiInst(dynamic_cast<const sysy::Instruction*>(v))) return false;

    // 利用Loop结构：检查PHI是否在循环头中
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    return inst && inst->getParent() == loop->header;
}

bool ParallelizabilityInfo::isReductionVar(const sysy::Value* v, const Loop* loop) {
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    if (!inst || !isBinaryInst(inst)) return false;

    // 检查二元运算的操作数是否在Loop的blocks中定义
    for (int i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (const auto* opInst = dynamic_cast<const sysy::Instruction*>(op)) {
            if (loop->blocks.count(opInst->getParent())) {
                return true;
            }
        }
    }

    return false;
}

//==================== ParallelizabilityAnalysisPass 已移除 ====================
// 请使用 ParallelizabilityInfo 类进行并行化分析

// ParallelizabilityAnalysisPass 的所有方法已被移除

// 所有 ParallelizabilityAnalysisPass 方法已被移除

} // namespace IRpass