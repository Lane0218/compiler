#include "ir/analysis/ParallelizabilityAnalysis.h"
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

//==================== ParallelizabilityAnalysisPass ====================

bool ParallelizabilityAnalysisPass::runOnTarget(sysy::Function* function) {
    loopResults_.clear();
    if (!function) return false;

    // 获取循环分析结果
    auto* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) return false;
    
    // 分析每个循环
    auto loops = loopInfo->getLoops();
    for (const auto* loop : loops) {
        auto result = analyzeLoop(*loop);
        loopResults_[loop->header] = std::move(result);
    }
    
    return !loopResults_.empty();
}

std::optional<ParallelizationInfo> 
ParallelizabilityAnalysisPass::getLoopInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}

ParallelizationInfo ParallelizabilityAnalysisPass::analyzeLoop(const IRpass::Loop& loop) {
    ParallelizationInfo info;
    
    // 1. 收集内存访问
    info.accesses = collectMemoryAccesses(loop);
    
    // 2. 分析依赖关系
    info.dependencies = analyzeDependencies(info.accesses, loop);
    
    // 3. 识别变量类型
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
ParallelizabilityAnalysisPass::collectMemoryAccesses(const IRpass::Loop& loop) {
    std::vector<MemoryAccess> accesses;
    int accessId = 0;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& instPtr : *bb) { // instPtr 是 unique_ptr<Instruction>
            auto* inst = instPtr.get(); // 转成 Instruction*
            if (isLoadInst(inst) || isStoreInst(inst)) {
                MemoryAccess access;
                access.id = accessId++;
                access.inst = inst;
                access.isRead = isLoadInst(inst);
                access.isWrite = isStoreInst(inst);
                access.base = extractBase(getAddressOperand(inst));
                access.index = getAddressOperand(inst);  // 简化：直接用地址作为索引
                accesses.push_back(access);
            }
        }
    }
    
    return accesses;
}

std::set<DepEdge> 
ParallelizabilityAnalysisPass::analyzeDependencies(const std::vector<MemoryAccess>& accesses,
                                                   const IRpass::Loop& loop) {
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
                    // 简化的归约检测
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
ParallelizabilityAnalysisPass::findInductionVars(const IRpass::Loop& loop) {
    std::vector<const sysy::Value*> indVars;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& instPtr : *bb) { // instPtr 是 unique_ptr<Instruction>
            auto* inst = instPtr.get(); // 转成 Instruction*
            if (isPhiInst(inst) && isInductionVar(inst, loop)) {
                indVars.push_back(inst);
            }
        }
    }
    
    return indVars;
}

std::vector<const sysy::Value*> 
ParallelizabilityAnalysisPass::findReductionVars(const IRpass::Loop& loop) {
    std::vector<const sysy::Value*> redVars;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& instPtr : *bb) { // instPtr 是 unique_ptr<Instruction>
            auto* inst = instPtr.get(); // 转成 Instruction*
            if (isBinaryInst(inst) && isReductionVar(inst, loop)) {
                redVars.push_back(inst);
            }
        }
    }
    
    return redVars;
}

double ParallelizabilityAnalysisPass::calculateBenefit(const ParallelizationInfo& info) {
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

ParallelStrategy ParallelizabilityAnalysisPass::selectStrategy(const ParallelizationInfo& info) {
    if (info.benefitScore < 10.0) {
        return ParallelStrategy::None;
    }
    
    if (!info.reductionVars.empty()) {
        return ParallelStrategy::ReductionParallel;
    }
    
    return ParallelStrategy::SimpleParallel;
}

bool ParallelizabilityAnalysisPass::hasLoopCarriedDep(const MemoryAccess& a, 
                                                      const MemoryAccess& b, 
                                                      const IRpass::Loop& loop) {
    // 简化实现：相同基址且涉及归纳变量的访问可能有循环携带依赖
    if (a.base != b.base) return false;
    
    // 检查索引是否涉及循环变量
    auto indVars = findInductionVars(loop);
    std::unordered_set<const sysy::Value*> indSet(indVars.begin(), indVars.end());
    
    // 简化检查：如果任一访问的基址是循环变量相关的，则可能有依赖
    return !indVars.empty();
}

bool ParallelizabilityAnalysisPass::isInductionVar(const sysy::Value* v, const IRpass::Loop& loop) {
    if (!isPhiInst(dynamic_cast<const sysy::Instruction*>(v))) return false;
    
    // 检查PHI是否在循环头中
    return dynamic_cast<const sysy::Instruction*>(v)->getParent() == loop.header;
}

bool ParallelizabilityAnalysisPass::isReductionVar(const sysy::Value* v, const IRpass::Loop& loop) {
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    if (!inst || !isBinaryInst(inst)) return false;
    
    // 简化检查：二元运算且操作数有循环内定义的值
    for (int i = 0; i < inst->getNumOperands(); ++i) {
        if (isDefinedInLoop(inst->getOperand(i), loop)) {
            return true;
        }
    }
    
    return false;
}

bool ParallelizabilityAnalysisPass::isDefinedInLoop(const sysy::Value* v, const IRpass::Loop& loop) {
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    if (!inst) return false;
    
    auto* parent = inst->getParent();
    return parent && loop.getBlocks().count(parent) > 0;
}

} // namespace IRpass