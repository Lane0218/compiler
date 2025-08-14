#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>
#include <unordered_set>

namespace IRpass {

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
    info.accesses = collectMemoryAccesses(loop);
    std::cout << "[ParallelizabilityAnalysis] 收集到 " << info.accesses.size() << " 个内存访问" << std::endl;

    // 2. 分析依赖关系
    info.dependencies = analyzeDependencies(info.accesses, loop);
    std::cout << "[ParallelizabilityAnalysis] 分析到 " << info.dependencies.size() << " 个依赖关系" << std::endl;

    // 3. 识别变量类型 - 利用LoopAnalysis已有功能
    info.inductionVars = findInductionVars(loop);
    info.reductionVars = findReductionVars(loop);

    // 4. 判断是否可并行化
    bool hasCarriedDep = std::any_of(info.dependencies.begin(), info.dependencies.end(),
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

    // 依赖的惩罚
    for (const auto& dep : info.dependencies) {
        if (dep.type != DependenceType::None && dep.type != DependenceType::Reduction) {
            benefit -= 50.0;
        }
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

//==================== ParallelizabilityAnalysisPass ====================

void ParallelizabilityAnalysisPass::analyze(Function* function, LoopInfo* loopInfo) {
    std::cout << "\n========== [ParallelizabilityAnalysisPass] 开始分析 ==========\n";
    std::cout << "[ParallelizabilityAnalysisPass] 函数名: " << function->getName() << std::endl;

    // 清空之前的结果
    loopResults_.clear();

    // 分析每个循环
    for (const auto& loop : loopInfo->getLoops()) {
        auto parallelInfo = analyzeLoop(loop.get());
        loopResults_[loop->header] = parallelInfo;

        std::cout << "[ParallelizabilityAnalysisPass] 循环 " << loop->header->getName()
                  << " 分析结果: " << (parallelInfo.isParallelizable ? "可并行" : "不可并行") << std::endl;
    }

    std::cout << "[ParallelizabilityAnalysisPass] 分析完成，共分析 " << loopResults_.size() << " 个循环\n";
}

std::optional<ParallelizationInfo> ParallelizabilityAnalysisPass::getLoopInfo(const BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    if (it != loopResults_.end()) {
        return it->second;
    }
    return std::nullopt;
}

ParallelizationInfo ParallelizabilityAnalysisPass::analyzeLoop(const Loop* loop) {
    ParallelizationInfo info;

    // 1. 收集内存访问 - 利用Loop对象已有的blocks集合
    info.accesses = collectMemoryAccesses(loop);

    // 2. 分析依赖关系
    info.dependencies = analyzeDependencies(info.accesses, loop);

    // 3. 识别变量类型 - 利用LoopAnalysis已有功能
    info.inductionVars = findInductionVars(loop);
    info.reductionVars = findReductionVars(loop);

    // 4. 判断是否可并行化
    bool hasCarriedDep = std::any_of(info.dependencies.begin(), info.dependencies.end(),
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

std::vector<MemoryAccess> ParallelizabilityAnalysisPass::collectMemoryAccesses(const Loop* loop) {
    // 简化实现，复用ParallelizabilityInfo的逻辑
    std::vector<MemoryAccess> accesses;
    // TODO: 实现内存访问收集
    return accesses;
}

std::set<DepEdge> ParallelizabilityAnalysisPass::analyzeDependencies(const std::vector<MemoryAccess>& accesses, const Loop* loop) {
    // 简化实现
    std::set<DepEdge> dependencies;
    // TODO: 实现依赖分析
    return dependencies;
}

std::vector<const Value*> ParallelizabilityAnalysisPass::findInductionVars(const Loop* loop) {
    // 简化实现
    std::vector<const Value*> vars;
    // TODO: 实现归纳变量查找
    return vars;
}

std::vector<const Value*> ParallelizabilityAnalysisPass::findReductionVars(const Loop* loop) {
    // 简化实现
    std::vector<const Value*> vars;
    // TODO: 实现归约变量查找
    return vars;
}

double ParallelizabilityAnalysisPass::calculateBenefit(const ParallelizationInfo& info) {
    // 简化实现
    return info.isParallelizable ? 1.0 : 0.0;
}

ParallelStrategy ParallelizabilityAnalysisPass::selectStrategy(const ParallelizationInfo& info) {
    // 简化实现
    return info.reductionVars.empty() ? ParallelStrategy::SimpleParallel : ParallelStrategy::ReductionParallel;
}

bool ParallelizabilityAnalysisPass::hasLoopCarriedDep(const MemoryAccess& a,
                                                      const MemoryAccess& b,
                                                      const Loop* loop) {
    // 利用Loop对象已有信息，避免重复检查
    if (a.base != b.base) return false;

    // TODO: 这里的逻辑有问题！
    // 当前实现：只要有归纳变量就认为有依赖，这是错误的
    // 正确做法：应该分析索引表达式的具体关系
    //
    // 检查索引是否涉及归纳变量
    auto indVars = findInductionVars(loop);
    return !indVars.empty(); // 简化检查 - 需要修复！
}

bool ParallelizabilityAnalysisPass::isInductionVar(const Value* v, const Loop* loop) {
    // 简化实现
    return false;
}

bool ParallelizabilityAnalysisPass::isReductionVar(const Value* v, const Loop* loop) {
    // 简化实现
    return false;
}

} // namespace IRpass