#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include <algorithm>
#include <unordered_map>
#include <unordered_set>

namespace IRpass {

// 判断 Load/Store/PHI/Binary
inline bool isLoad(const Instruction* I)  { 
    return I && I->getKind() == Value::kLoad;  
}
inline bool isStore(const Instruction* I) { 
    return I && I->getKind() == Value::kStore; 
}
inline bool isPhi(const Instruction* I)   { 
    return I && I->getKind() == Value::kPhi;   
}
inline bool isBinary(const Instruction* I){ 
    return I && I->isBinary(); 
}

// 取 load/store 的地址与下标表达式
const Value* getAddrOperand(const Instruction* I) {
    if (isLoad(I))  return I->getOperand(0);
    if (isStore(I)) return I->getOperand(1);
    return nullptr;
}

const Value* getIndexExpr(const Instruction* I) {
    // 典型 IR：addr 可能是 GEP/ArrayIndex；这里尝试从地址拿"线性函数"
    const Value* addr = getAddrOperand(I);
    // 简化：直接返回 addr（外层分析再尝试识别线性）
    return addr;
}

// 是否数组/内存对象的基址（全局/alloca/函数形参数组基址）
bool looksLikeArrayBase(const Value* V) {
    if (!V) return false;
    // 检查是否为全局变量
    if (V->getKind() == Value::kGlobal) return true;
    // 检查是否为alloca指令
    if (V->getKind() == Value::kAlloca) return true;
    // 检查是否为函数参数
    if (V->getKind() == Value::kArgument) return true;
    return false;
}

// 从地址表达式里尽量抽"基址"
const Value* extractBase(const Value* addr) {
    if (!addr) return nullptr;
    // 如果有 GEP/ArrayIndex，可在此剥一层得到 base
    if (addr->getKind() == Value::kGetElementPtr) {
        // 对于GEP指令，第一个操作数是基址
        if (const auto* gep = dynamic_cast<const GetElementPtrInst*>(addr)) {
            return gep->getOperand(0);
        }
    }
    if (looksLikeArrayBase(addr)) return addr;
    return addr; // 兜底
}

// 简单的"线性(i)"判定（i 为归纳变量）
bool isAffineOfIndVar(const Value* expr, const std::unordered_set<const Value*>& indVars) {
    if (!expr) return false;
    if (indVars.count(expr)) return true;
    if (expr->getKind() == Value::kConstant) return true;
    if (const auto* I = dynamic_cast<const Instruction*>(expr)) {
        if (!isBinary(I)) return false;
        auto* op0 = I->getOperand(0);
        auto* op1 = I->getOperand(1);
        // 只接受"线性组合"：常量 + 归纳（或再一层线性）
        return (isAffineOfIndVar(op0, indVars) && op1->getKind() == Value::kConstant)
            || (isAffineOfIndVar(op1, indVars) && op0->getKind() == Value::kConstant);
    }
    return false;
}

} // namespace IRpass

// -------------------------- Public 接口 -------------------------- //

bool ParallelizabilityAnalysisPass::runOnTarget(Function* F) {
    loopInfo_.clear();
    if (!F) return false;

    // 从 LoopAnalysis 拿循环列表
    // 需要先获取LoopInfo
    auto* loopInfo = F->getAnalysis<IRpass::LoopInfo>();
    if (!loopInfo) return false;
    
    auto loops = loopInfo->getLoops();
    for (const auto* L : loops) {
        auto info = analyzeLoop(*L);
        loopInfo_.emplace(L->header, std::move(info));
    }
    if (loopInfo_.empty())
        return runFallbackAnalysis(F);
    return true;
}

std::optional<ParallelizationInfo>
ParallelizabilityAnalysisPass::getParallelizationInfo(const BasicBlock* loopHeader) const {
    auto it = loopInfo_.find(loopHeader);
    if (it == loopInfo_.end()) return std::nullopt;
    return it->second;
}

// -------------------------- 核心分析实现 -------------------------- //

ParallelizationInfo ParallelizabilityAnalysisPass::analyzeLoop(const IRpass::Loop& L) {
    ParallelizationInfo R;

    // 1) 归纳/归约识别（保守）
    R.inductionVars = detectInductionVariables(L);
    std::unordered_set<const Value*> indSet(R.inductionVars.begin(), R.inductionVars.end());
    R.reductionVars = detectReductionVariables(L);

    // 2) 访问收集
    R.accesses = collectMemoryAccesses(L);

    // 3) 依赖分析
    R.deps = analyzeDependencies(L, R.accesses);

    // 有环携带 RAW/Anti/Output 依赖则不可并行（Reduction 除外）
    bool carriedBad = false;
    for (const auto& e : R.deps) {
        if (e.type == DependenceType::Reduction) continue;
        if (e.type != DependenceType::None) { carriedBad = true; break; }
    }

    // 4) 迭代次数估计
    R.estimatedIterations = estimateIterationCount(L);

    // 5) 收益估计 & 策略
    R.benefitScore = calculateParallelizationBenefit(L, R);
    R.strategy = selectStrategy(R);

    R.isParallelizable = (!carriedBad) &&
                         (R.strategy != ParallelizationInfo::Strategy::None);

    if (!R.isParallelizable) {
        if (carriedBad) R.nonParallelReasons.emplace_back("Loop-carried dependence detected.");
        if (R.strategy == ParallelizationInfo::Strategy::None) R.nonParallelReasons.emplace_back("No profitable strategy.");
    }
    return R;
}

// -------------------------- 私有方法实现 -------------------------- //

std::vector<MemoryAccess> ParallelizabilityAnalysisPass::collectMemoryAccesses(const IRpass::Loop& loop) {
    std::vector<MemoryAccess> accesses;
    int accessId = 0;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& inst : *bb) {
            if (isLoad(&inst) || isStore(&inst)) {
                MemoryAccess access;
                access.id = accessId++;
                access.inst = &inst;
                access.isRead = isLoad(&inst);
                access.isWrite = isStore(&inst);
                access.base = extractBaseAddress(&inst);
                access.index = extractIndexExpression(&inst);
                accesses.push_back(access);
            }
        }
    }
    
    return accesses;
}

std::set<DepEdge> ParallelizabilityAnalysisPass::analyzeDependencies(const IRpass::Loop& loop,
                                                                    const std::vector<MemoryAccess>& accs) {
    std::set<DepEdge> deps;
    
    for (size_t i = 0; i < accs.size(); ++i) {
        for (size_t j = i + 1; j < accs.size(); ++j) {
            const auto& a = accs[i];
            const auto& b = accs[j];
            
            if (hasLoopCarriedDependence(a, b, loop)) {
                DepEdge edge;
                edge.a = a.id;
                edge.b = b.id;
                
                // 简单的依赖类型判断
                if (a.isWrite && b.isRead) edge.type = DependenceType::Flow;
                else if (a.isRead && b.isWrite) edge.type = DependenceType::Anti;
                else if (a.isWrite && b.isWrite) edge.type = DependenceType::Output;
                else edge.type = DependenceType::None;
                
                if (edge.type != DependenceType::None) {
                    edge.distance = analyzeDependenceDistance(a, b);
                    deps.insert(edge);
                }
            }
        }
    }
    
    return deps;
}

bool ParallelizabilityAnalysisPass::hasLoopCarriedDependence(const MemoryAccess& a,
                                                            const MemoryAccess& b,
                                                            const IRpass::Loop& loop) const {
    // 简化实现：检查是否有相同的基址
    if (a.base == b.base) {
        // 如果索引表达式涉及归纳变量，可能存在循环携带依赖
        if (a.index && b.index) {
            // 检查索引是否涉及归纳变量
            std::vector<const Value*> indVars;
            for (auto* bb : loop.getBlocks()) {
                for (auto& inst : *bb) {
                    if (isPhi(&inst)) {
                        indVars.push_back(&inst);
                    }
                }
            }
            
            std::unordered_set<const Value*> indSet(indVars.begin(), indVars.end());
            if (isAffineOfIndVar(a.index, indSet) || isAffineOfIndVar(b.index, indSet)) {
                return true;
            }
        }
    }
    return false;
}

std::vector<const Value*> ParallelizabilityAnalysisPass::detectInductionVariables(const IRpass::Loop& loop) const {
    std::vector<const Value*> indVars;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& inst : *bb) {
            if (isPhi(&inst)) {
                if (isInductionVariable(&inst, loop)) {
                    indVars.push_back(&inst);
                }
            }
        }
    }
    
    return indVars;
}

std::vector<const Value*> ParallelizabilityAnalysisPass::detectReductionVariables(const IRpass::Loop& loop) const {
    std::vector<const Value*> redVars;
    
    for (auto* bb : loop.getBlocks()) {
        for (auto& inst : *bb) {
            if (isBinary(&inst)) {
                if (isReductionPattern(&inst, loop)) {
                    redVars.push_back(&inst);
                }
            }
        }
    }
    
    return redVars;
}

std::optional<int64_t> ParallelizabilityAnalysisPass::estimateIterationCount(const IRpass::Loop& loop) const {
    // 简化实现：返回一个保守的估计
    // 实际实现应该分析循环边界条件
    return std::nullopt;
}

double ParallelizabilityAnalysisPass::calculateParallelizationBenefit(const IRpass::Loop& loop,
                                                                     const ParallelizationInfo& info) const {
    // 简化实现：基于循环大小和依赖情况计算收益
    double benefit = 0.0;
    
    if (info.estimatedIterations) {
        benefit += *info.estimatedIterations * 0.1; // 每个迭代的收益
    }
    
    // 减少依赖的惩罚
    for (const auto& dep : info.deps) {
        if (dep.type != DependenceType::None && dep.type != DependenceType::Reduction) {
            benefit -= 10.0; // 每个坏依赖的惩罚
        }
    }
    
    return benefit;
}

ParallelizationInfo::Strategy ParallelizabilityAnalysisPass::selectStrategy(const ParallelizationInfo& info) const {
    if (info.reductionVars.empty()) {
        return ParallelizationInfo::Strategy::SimpleParallel;
    } else {
        return ParallelizationInfo::Strategy::ReductionParallel;
    }
}

bool ParallelizabilityAnalysisPass::isArrayAccess(const Instruction* inst) const {
    if (!inst) return false;
    return isLoad(inst) || isStore(inst);
}

const Value* ParallelizabilityAnalysisPass::extractBaseAddress(const Instruction* inst) const {
    if (!inst) return nullptr;
    return getAddrOperand(inst);
}

const Value* ParallelizabilityAnalysisPass::extractIndexExpression(const Instruction* inst) const {
    if (!inst) return nullptr;
    return getIndexExpr(inst);
}

bool ParallelizabilityAnalysisPass::isInductionVariable(const Value* v, const IRpass::Loop& loop) const {
    if (!v) return false;
    
    // 检查是否为PHI指令
    if (v->getKind() != Value::kPhi) return false;
    
    // 简化实现：检查PHI指令是否在循环头中
    return loop.header == v->getParent();
}

bool ParallelizabilityAnalysisPass::isReductionPattern(const Value* v, const IRpass::Loop& loop) const {
    if (!v) return false;
    
    // 简化实现：检查是否为二元运算
    if (v->getKind() != Value::kAdd && v->getKind() != Value::kMul) return false;
    
    // 检查操作数是否涉及循环变量
    const auto* inst = dynamic_cast<const Instruction*>(v);
    if (!inst) return false;
    
    for (int i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (isDefinedInLoop(op, loop)) {
            return true;
        }
    }
    
    return false;
}

bool ParallelizabilityAnalysisPass::isLoopInvariant(const Value* v, const IRpass::Loop& loop) const {
    if (!v) return false;
    
    // 简化实现：检查值是否在循环外定义
    return !isDefinedInLoop(v, loop);
}

bool ParallelizabilityAnalysisPass::isDefinedInLoop(const Value* v, const IRpass::Loop& loop) const {
    if (!v) return false;
    
    const auto* inst = dynamic_cast<const Instruction*>(v);
    if (!inst) return false;
    
    auto* parent = inst->getParent();
    if (!parent) return false;
    
    return loop.getBlocks().count(parent) > 0;
}

bool ParallelizabilityAnalysisPass::isUsedOutsideLoop(const Value* v, const IRpass::Loop& loop) const {
    if (!v) return false;
    
    // 检查所有使用
    for (const auto& use : v->getUses()) {
        auto* user = use->getUser();
        if (const auto* inst = dynamic_cast<const Instruction*>(user)) {
            auto* parent = inst->getParent();
            if (parent && loop.getBlocks().count(parent) == 0) {
                return true;
            }
        }
    }
    
    return false;
}

int ParallelizabilityAnalysisPass::analyzeDependenceDistance(const MemoryAccess& a,
                                                             const MemoryAccess& b) const {
    // 简化实现：返回-1表示未知距离
    return -1;
}

bool ParallelizabilityAnalysisPass::runFallbackAnalysis(Function* function) {
    // 兜底分析：当循环分析失败时的保守路径
    // 简化实现：返回false表示没有进行任何优化
    return false;
}

const char* ParallelizabilityAnalysisPass::toString(ParallelizationInfo::Strategy s) {
    switch (s) {
        case ParallelizationInfo::Strategy::None: return "None";
        case ParallelizationInfo::Strategy::SimpleParallel: return "SimpleParallel";
        case ParallelizationInfo::Strategy::ReductionParallel: return "ReductionParallel";
        case ParallelizationInfo::Strategy::PipelineParallel: return "PipelineParallel";
        default: return "Unknown";
    }
}
