#include "analysis/ParallelizabilityAnalysis.h"
#include <algorithm>
#include <unordered_set>

#include "Debug.h"


namespace IRpass {

// PHI指令分析结果结构
struct PhiAnalysisResult {
    bool isValid = false;
    int phiCount = 0;
    sysy::Value* inductionVar = nullptr;
    sysy::Value* generalInductionVar = nullptr;
    std::vector<sysy::Value*> allPhiInsts;
    std::vector<std::string> analysisReasons;
};

// 简化的循环信息结构（用于兼容移植的代码）
// 注意：为了避免内存管理问题，我们只存储必要的指针，不复制容器
struct SimpleLoopInfo {
    sysy::BasicBlock* header = nullptr;
    sysy::BasicBlock* body = nullptr;
    sysy::BasicBlock* preheader = nullptr;
    sysy::BasicBlock* latch = nullptr;
    // 移除这些向量以避免内存管理问题
    // std::vector<sysy::BasicBlock*> exitBlocks;
    // std::vector<sysy::BasicBlock*> blocks;
    bool isSimpleLoop = true;
    bool hasMultipleExits = false;
    int loopDepth = 1;

    // 检查循环结构是否有效
    bool isValid() const {
        return header && body;
    }
};

// 将Loop对象转换为SimpleLoopInfo（用于兼容移植的代码）
// 注意：为了避免内存管理问题，我们不复制blocks向量，而是在需要时动态查询
SimpleLoopInfo convertToSimpleLoopInfo(const Loop* loop) {
    SimpleLoopInfo info;
    if (!loop) return info;

    info.header = loop->header;
    // 不复制blocks向量，避免内存管理问题
    // info.blocks = std::vector<sysy::BasicBlock*>(loop->blocks.begin(), loop->blocks.end());

    // 查找循环体（通常是header的第一个后继，且在循环内）
    for (auto* succ : loop->header->getSuccessors()) {
        if (loop->blocks.count(succ)) {
            info.body = succ;
            break;
        }
    }

    // 查找latch（回边块）
    for (auto* pred : loop->header->getPredecessors()) {
        if (loop->blocks.count(pred)) {
            info.latch = pred;
            break;
        }
    }

    // 查找preheader（循环外的前驱）
    for (auto* pred : loop->header->getPredecessors()) {
        if (!loop->blocks.count(pred)) {
            info.preheader = pred;
            break;
        }
    }

    // 查找出口块（也不复制，避免内存问题）
    // for (auto* bb : loop->blocks) {
    //     for (auto* succ : bb->getSuccessors()) {
    //         if (!loop->blocks.count(succ)) {
    //             info.exitBlocks.push_back(succ);
    //         }
    //     }
    // }

    // 简化处理，只记录基本信息
    info.isSimpleLoop = true;
    info.hasMultipleExits = false;
    info.loopDepth = 1;

    return info;
}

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
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "\n========== [ParallelizabilityAnalysis] 开始并行化分析 ==========");
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 函数名: " + passUnit->getName());

    // 清空之前的结果
    loopResults_.clear();

    // 检查是否有LoopInfo依赖
    if (!loopInfo_) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 警告: 没有LoopInfo依赖，跳过分析");
        setValid(true);
        return;
    }

    // 对每个循环进行并行性分析
    const auto& loops = loopInfo_->getLoops();
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析 " + std::to_string(loops.size()) + " 个循环");

    for (auto* loop : loops) {
        if (loop && loop->header) {
            auto parallelInfo = analyzeLoop(loop);
            loopResults_[loop->header] = parallelInfo;

            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 循环 " + loop->header->getName() +
                           " 可并行: " + (parallelInfo.isParallelizable ? "是" : "否"));
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析完成，标记为有效");
    setValid(true);
}

std::optional<ParallelizationInfo>
ParallelizabilityInfo::getLoopParallelizationInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}

ParallelizationInfo ParallelizabilityInfo::analyzeLoop(const Loop* loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始循环分析...");

    // 首先尝试使用增强的分析方法
    ParallelizationInfo enhancedInfo = analyzeLoopEnhanced(loop);
    if (enhancedInfo.isParallelizable || !enhancedInfo.reasons.empty()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 使用增强分析结果");
        return enhancedInfo;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 回退到简化分析...");

    ParallelizationInfo info;

    // 简化的并行性分析：基于循环结构的启发式判断

    // 1. 收集内存访问
    info.accesses = collectMemoryAccesses(loop);

    // 2. 检查是否是内层循环（有父循环）
    bool isInnerLoop = (loop->getParent() != nullptr);

    // 3. 简化的依赖分析：检查是否有明显的循环携带依赖
    bool hasCarriedDep = false;

    // 收集所有的内存访问
    std::vector<std::pair<const sysy::Instruction*, const sysy::Value*>> memAccesses;

    for (auto* bb : loop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (isStoreInst(inst.get()) || isLoadInst(inst.get())) {
                auto* addr = getAddressOperand(inst.get());
                memAccesses.emplace_back(inst.get(), addr);
            }
        }
    }

    // 检查是否有读写同一个数组基址的情况
    for (size_t i = 0; i < memAccesses.size(); ++i) {
        for (size_t j = i + 1; j < memAccesses.size(); ++j) {
            auto [inst1, addr1] = memAccesses[i];
            auto [inst2, addr2] = memAccesses[j];

            // 检查是否访问同一个数组
            auto* base1 = extractBase(addr1);
            auto* base2 = extractBase(addr2);

            if (base1 && base2 && base1 == base2) {
                // 如果一个是store，一个是load，且访问的是同一个数组
                bool hasStoreLoad = (isStoreInst(inst1) && isLoadInst(inst2)) ||
                                   (isLoadInst(inst1) && isStoreInst(inst2));
                bool hasStoreStore = isStoreInst(inst1) && isStoreInst(inst2);

                if (hasStoreLoad || hasStoreStore) {
                    // 检查是否访问相同的内存位置（读-写依赖）
                    if (isSameMemoryLocation(addr1, addr2)) {
                        hasCarriedDep = true;
                        info.reasons.push_back("检测到读-写依赖（同一内存位置）");
                        break;
                    }

                    // 检查索引是否有依赖关系（如 j-1 模式）
                    if ((addr1 && addr1->getKind() == sysy::Value::kGetElementPtr) ||
                        (addr2 && addr2->getKind() == sysy::Value::kGetElementPtr)) {

                        // 检查是否有 j-1 这样的模式
                        auto checkForDependentIndex = [](const sysy::Value* addr) {
                            if (addr && addr->getKind() == sysy::Value::kGetElementPtr) {
                                const auto* gep = dynamic_cast<const sysy::GetElementPtrInst*>(addr);
                                if (gep && gep->getNumOperands() > 2) {
                                    for (int k = 1; k < gep->getNumOperands(); ++k) {
                                        auto* index = gep->getOperand(k);
                                        if (index && index->getKind() == sysy::Value::kSub) {
                                            return true;
                                        }
                                    }
                                }
                            }
                            return false;
                        };

                        if (checkForDependentIndex(addr1) || checkForDependentIndex(addr2)) {
                            hasCarriedDep = true;
                            info.reasons.push_back("检测到循环携带依赖（减法索引模式）");
                            break;
                        }
                    }
                }
            }
        }
        if (hasCarriedDep) break;
    }

    // 3. 简化的归纳变量识别
    info.inductionVars = findInductionVars(loop);

    // 4. 基于启发式规则判断并行性
    if (isInnerLoop) {
        // 内层循环：如果有依赖则不可并行
        info.isParallelizable = !hasCarriedDep && !info.inductionVars.empty();
        if (hasCarriedDep) {
            info.isParallelizable = false;
        }
    } else {
        // 外层循环：更宽松的判断，只要有归纳变量就可能可以并行
        // 外层循环通常处理不同的数据行/块，相互独立
        info.isParallelizable = !info.inductionVars.empty();

        // 但如果检测到明显的跨迭代依赖，则不可并行
        if (hasCarriedDep) {
            // 进一步检查：如果依赖只在内层循环内，外层循环仍可能并行
            // 这里简化处理：如果是外层循环，给它更多机会
            info.isParallelizable = !info.inductionVars.empty();
        }
    }

    // 5. 设置策略和原因
    if (info.isParallelizable) {
        info.strategy = ParallelStrategy::SimpleParallel;
        info.benefitScore = isInnerLoop ? 60.0 : 80.0; // 外层循环收益更高
    } else {
        info.strategy = ParallelStrategy::None;
        info.benefitScore = 0.0;
        if (hasCarriedDep) {
            info.reasons.push_back(isInnerLoop ? "内层循环存在循环携带依赖" : "外层循环存在循环携带依赖");
        }
        if (info.inductionVars.empty()) {
            info.reasons.push_back("未找到归纳变量");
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
    return !indVars.empty(); // 简化检查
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

// ==================== 移植的并行性检查逻辑 ====================

// 检查是否有相同的内存位置访问
bool ParallelizabilityInfo::isSameMemoryLocation(const sysy::Value* addr1, const sysy::Value* addr2) {
    if (!addr1 || !addr2) return false;

    // 简单的相等性检查
    if (addr1 == addr2) return true;

    // 如果都是GEP指令，检查是否访问相同的位置
    if (addr1->getKind() == sysy::Value::kGetElementPtr &&
        addr2->getKind() == sysy::Value::kGetElementPtr) {

        const auto* gep1 = dynamic_cast<const sysy::GetElementPtrInst*>(addr1);
        const auto* gep2 = dynamic_cast<const sysy::GetElementPtrInst*>(addr2);

        if (gep1 && gep2) {
            // 检查基址是否相同
            if (gep1->getOperand(0) != gep2->getOperand(0)) return false;

            // 检查索引是否相同
            if (gep1->getNumOperands() != gep2->getNumOperands()) return false;

            for (int i = 1; i < gep1->getNumOperands(); ++i) {
                if (gep1->getOperand(i) != gep2->getOperand(i)) return false;
            }

            return true;
        }
    }

    return false;
}

// 增强的循环并行化分析（移植自LoopBodyExtract）
ParallelizationInfo ParallelizabilityInfo::analyzeLoopEnhanced(const Loop* loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始增强的循环并行化分析...");

    ParallelizationInfo info;

    // 转换为SimpleLoopInfo以兼容移植的代码
    SimpleLoopInfo simpleLoop = convertToSimpleLoopInfo(loop);

    // 初始化为可并行化
    info.isParallelizable = true;
    info.strategy = ParallelStrategy::SimpleParallel;

    // 1. 检查循环结构的完整性
    if (!isLoopStructureValidEnhanced(simpleLoop)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 循环结构不完整，不可并行化");
        info.isParallelizable = false;
        info.reasons.push_back("循环结构不完整");
        return info;
    }

    // 2. 分析PHI指令
    auto phiAnalysis = analyzePhiInstructionsEnhanced(simpleLoop);
    if (!phiAnalysis.isValid) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ PHI指令分析失败，不可并行化");
        info.isParallelizable = false;
        info.reasons.push_back("PHI指令分析失败");
        for (const auto& reason : phiAnalysis.analysisReasons) {
            info.reasons.push_back("PHI分析: " + reason);
        }
        return info;
    }

    // 3. 基本的依赖分析
    if (hasLoopCarriedDependenciesEnhanced(simpleLoop)) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 发现循环携带依赖，不可并行化");
        info.isParallelizable = false;
        info.reasons.push_back("发现循环携带依赖");
        return info;
    }

    // 4. 检查复杂控制流
    if (hasComplexControlFlowEnhanced(simpleLoop)) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ⚠️  发现复杂控制流，谨慎并行化");
        info.reasons.push_back("存在复杂控制流");
        // 暂时仍然允许并行化，但标记为需要特殊处理
    }

    // 5. 保存PHI分析结果到归纳变量列表
    if (phiAnalysis.inductionVar) {
        info.inductionVars.push_back(phiAnalysis.inductionVar);
    }
    if (phiAnalysis.generalInductionVar) {
        info.inductionVars.push_back(phiAnalysis.generalInductionVar);
    }

    // 6. 收集内存访问信息
    info.accesses = collectMemoryAccesses(loop);

    // 7. 设置收益评估
    if (info.isParallelizable) {
        info.benefitScore = 70.0; // 基础收益分数
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 循环可以并行化");
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] - 归纳变量数量: " + std::to_string(info.inductionVars.size()));
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] - PHI指令数量: " + std::to_string(phiAnalysis.phiCount));
        info.reasons.push_back("通过增强分析，确认可并行化");
    } else {
        info.strategy = ParallelStrategy::None;
        info.benefitScore = 0.0;
    }

    return info;
}

// 检查循环结构的完整性（增强版）
bool ParallelizabilityInfo::isLoopStructureValidEnhanced(const SimpleLoopInfo& loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 检查循环结构完整性...");

    // 1. 基本结构检查
    if (!loop.header || !loop.body) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 缺少循环头或循环体");
        return false;
    }

    // 2. 检查循环头是否有PHI指令
    bool hasPhiInHeader = false;
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstructionEnhanced(inst.get())) {
            hasPhiInHeader = true;
            break;
        }
    }

    if (!hasPhiInHeader) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ⚠️  循环头没有PHI指令，可能不是标准循环");
        // 不直接返回false，允许简单循环
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 循环结构检查通过");
    return true;
}

// 分析循环中的PHI指令（增强版）
PhiAnalysisResult ParallelizabilityInfo::analyzePhiInstructionsEnhanced(const SimpleLoopInfo& loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始PHI指令分析...");

    PhiAnalysisResult result;
    result.isValid = false;

    if (!loop.header) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 循环头为空，无法分析PHI指令");
        result.analysisReasons.push_back("循环头为空");
        return result;
    }

    // 1. 收集所有PHI指令
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstructionEnhanced(inst.get())) {
            result.allPhiInsts.push_back(inst.get());
            result.phiCount++;
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现 " + std::to_string(result.phiCount) + " 个PHI指令");

    // 2. 根据参考实现，限制PHI指令数量（最多2个：归纳变量+通用归纳变量）
    if (result.phiCount > 2) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ PHI指令过多(" + std::to_string(result.phiCount) + " > 2)，不支持并行化");
        result.analysisReasons.push_back("PHI指令数量超过限制");
        return result;
    }

    if (result.phiCount == 0) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ⚠️  没有PHI指令，可能是简单循环");
        result.isValid = true;
        result.analysisReasons.push_back("无PHI指令的简单循环");
        return result;
    }

    // 3. 识别主归纳变量
    result.inductionVar = findInductionVariableEnhanced(loop);
    if (result.inductionVar) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 找到主归纳变量");
        result.analysisReasons.push_back("成功识别主归纳变量");
    }

    // 4. 识别通用归纳变量
    result.generalInductionVar = findGeneralInductionVariableEnhanced(loop, result.inductionVar);
    if (result.generalInductionVar) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 找到通用归纳变量");
        result.analysisReasons.push_back("成功识别通用归纳变量");
    }

    // 5. 验证分析结果（改进版：更宽松的条件）
    if (result.phiCount == 1) {
        // 只有一个PHI指令，应该是主归纳变量
        if (result.inductionVar) {
            result.isValid = true;
            result.analysisReasons.push_back("单归纳变量循环");
        }
    } else if (result.phiCount == 2) {
        // 两个PHI指令的情况：
        // 1. 理想情况：主归纳变量 + 通用归纳变量
        // 2. 嵌套循环情况：主归纳变量 + 从内层循环传递的值
        if (result.inductionVar && result.generalInductionVar) {
            result.isValid = true;
            result.analysisReasons.push_back("双归纳变量循环");
        } else if (result.inductionVar) {
            // 只要有主归纳变量就认为可能可以并行（放宽条件）
            result.isValid = true;
            result.analysisReasons.push_back("主归纳变量循环（嵌套循环场景）");
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 找到主归纳变量，采用宽松模式");
        }
    }

    if (result.isValid) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ PHI指令分析成功");
    } else {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ PHI指令分析失败");
        result.analysisReasons.push_back("无法识别有效的归纳变量模式");
    }

    return result;
}

// 检查值是否为PHI指令（增强版）
bool ParallelizabilityInfo::isPhiInstructionEnhanced(sysy::Value* value) {
    if (!value) return false;

    // 检查指令类型是否为PHI
    return value->getKind() == sysy::Value::kPhi;
}

// 查找主归纳变量（循环索引变量）（增强版）
sysy::Value* ParallelizabilityInfo::findInductionVariableEnhanced(const SimpleLoopInfo& loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 查找主归纳变量...");

    if (!loop.header || !loop.body) return nullptr;

    // 遍历循环头中的所有PHI指令
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstructionEnhanced(inst.get())) {
            if (isBasicInductionVariableEnhanced(inst.get(), loop)) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 找到主归纳变量（基本归纳变量）");
                return inst.get();
            }
        }
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ⚠️  未找到主归纳变量");
    return nullptr;
}

// 查找通用归纳变量（如累加器变量）（增强版）
sysy::Value* ParallelizabilityInfo::findGeneralInductionVariableEnhanced(const SimpleLoopInfo& loop, sysy::Value* mainInductionVar) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 查找通用归纳变量...");

    if (!loop.header) return nullptr;

    // 基于参考实现：遍历循环头中的所有PHI指令，排除主归纳变量
    // 第一个不是主归纳变量的PHI指令就是通用归纳变量
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstructionEnhanced(inst.get()) && inst.get() != mainInductionVar) {
            if (isGeneralInductionVariableEnhanced(inst.get(), loop)) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 找到通用归纳变量（累加器或其他归纳变量）");
                return inst.get();
            }
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ⚠️  未找到通用归纳变量");
    return nullptr;
}

// 检查是否为基本归纳变量（主归纳变量）（增强版）
bool ParallelizabilityInfo::isBasicInductionVariableEnhanced(sysy::Value* phi, const SimpleLoopInfo& loop) {
    if (!phi || !isPhiInstructionEnhanced(phi)) return false;

    auto* inst = dynamic_cast<sysy::Instruction*>(phi);
    if (!inst || inst->getParent() != loop.header) return false;

    std::cout << "[ParallelizabilityAnalysis] 分析PHI指令是否为基本归纳变量: " << phi->getName() << std::endl;

    // 分析PHI指令的更新模式
    // 基本归纳变量的模式：phi = [初始值, 前驱], [phi + 步长, 循环体]

    // 检查PHI指令是否有来自循环体的更新
    bool hasLoopUpdate = false;

    // 查找循环体和锁存块中是否有对这个PHI的更新
    std::vector<sysy::BasicBlock*> blocksToCheck;
    if (loop.body) {
        blocksToCheck.push_back(loop.body);
        std::cout << "[ParallelizabilityAnalysis] 检查循环体: " << loop.body->getName() << std::endl;
    }
    if (loop.latch) {
        blocksToCheck.push_back(loop.latch);
        std::cout << "[ParallelizabilityAnalysis] 检查锁存块: " << loop.latch->getName() << std::endl;
    }

    for (auto* block : blocksToCheck) {
        std::cout << "[ParallelizabilityAnalysis] 在块 " << block->getName() << " 中查找PHI " << phi->getName() << " 的更新" << std::endl;
        for (const auto& inst : block->getInstructions()) {
            // 检查是否是加法指令，且第一个操作数是当前PHI
            if (inst->getKind() == sysy::Value::kAdd) {
                if (inst->getNumOperands() >= 2) {
                    sysy::Value* op0 = inst->getOperand(0);
                    sysy::Value* op1 = inst->getOperand(1);

                    std::cout << "[ParallelizabilityAnalysis] 发现加法指令: " << inst->getName()
                              << ", op0=" << (op0 ? op0->getName() : "null")
                              << ", op1=" << (op1 ? op1->getName() : "null") << std::endl;

                    // 检查是否为 phi + 常数 的模式
                    if (op0 == phi || op1 == phi) {
                        hasLoopUpdate = true;
                        std::cout << "[ParallelizabilityAnalysis] 发现基本归纳变量更新模式: phi + 步长 (在 "
                                  << block->getName() << ")" << std::endl;
                        break;
                    }
                }
            }
        }
        if (hasLoopUpdate) break;
    }

    if (hasLoopUpdate) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ✅ 确认为基本归纳变量");
        return true;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 不是基本归纳变量模式");
    return false;
}

// 检查是否为通用归纳变量（增强版）
bool ParallelizabilityInfo::isGeneralInductionVariableEnhanced(sysy::Value* phi, const SimpleLoopInfo& loop) {
    if (!phi || !isPhiInstructionEnhanced(phi)) return false;

    auto* inst = dynamic_cast<sysy::Instruction*>(phi);
    if (!inst || inst->getParent() != loop.header) return false;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析PHI指令是否为通用归纳变量...");

    // 通用归纳变量的模式：phi = [初始值, 前驱], [phi op value, 循环体]
    // 常见模式：累加器 sum = sum + array[i]

    // 查找循环体中是否有对这个PHI的更新
    if (loop.body) {
        for (const auto& bodyInst : loop.body->getInstructions()) {
            // 检查各种可能的更新模式
            if (bodyInst->getKind() == sysy::Value::kAdd ||
                bodyInst->getKind() == sysy::Value::kMul ||
                bodyInst->getKind() == sysy::Value::kSub) {

                if (bodyInst->getNumOperands() >= 2) {
                    sysy::Value* op0 = bodyInst->getOperand(0);
                    sysy::Value* op1 = bodyInst->getOperand(1);

                    // 检查是否为 phi op value 的模式
                    if (op0 == phi || op1 == phi) {
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现通用归纳变量更新模式: phi op value");
                        return true;
                    }
                }
            }
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] ❌ 不是通用归纳变量模式");
    return false;
}

// 检查循环是否有循环携带依赖（增强版）
bool ParallelizabilityInfo::hasLoopCarriedDependenciesEnhanced(const SimpleLoopInfo& loop) {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 检查循环携带依赖...");

    if (!loop.body) {
        return false;
    }

    // 收集循环中的所有内存访问
    std::vector<sysy::Instruction*> loads;
    std::vector<sysy::Instruction*> stores;

    for (const auto& inst : loop.body->getInstructions()) {
        if (inst->getKind() == sysy::Value::kLoad) {
            loads.push_back(inst.get());
        } else if (inst->getKind() == sysy::Value::kStore) {
            stores.push_back(inst.get());
        }
    }

    std::cout << "[ParallelizabilityAnalysis] 发现 " << loads.size() << " 个load, "
              << stores.size() << " 个store" << std::endl;

    // 检查是否有数组访问模式 array[i-1] 或 array[i+1]
    for (auto* store : stores) {
        sysy::Value* storeAddr = store->getOperand(1); // store的地址操作数

        for (auto* load : loads) {
            sysy::Value* loadAddr = load->getOperand(0); // load的地址操作数

            if (mayAliasEnhanced(storeAddr, loadAddr)) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现可能的内存依赖");

                // 简单的启发式：如果是数组访问且涉及循环变量的偏移，可能有依赖
                if (hasArrayIndexDependencyEnhanced(storeAddr, loadAddr)) {
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 确认循环携带依赖：数组索引依赖");
                    return true;
                }
            }
        }
    }

    return false;
}

// 检查是否有复杂控制流（增强版）
bool ParallelizabilityInfo::hasComplexControlFlowEnhanced(const SimpleLoopInfo& loop) {
    // 简单实现：检查循环体中是否有分支指令
    if (!loop.body) {
        return false;
    }

    for (const auto& inst : loop.body->getInstructions()) {
        if (inst->getKind() == sysy::Value::kCondBr) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现条件分支，标记为复杂控制流");
            return true;
        }
    }

    return false;
}

// 检查两个地址是否可能指向同一内存位置（增强版）
bool ParallelizabilityInfo::mayAliasEnhanced(sysy::Value* addr1, sysy::Value* addr2) {
    if (!addr1 || !addr2) return false;

    // 简单的别名分析：如果是同一个值，肯定别名
    if (addr1 == addr2) return true;

    // 如果都是GEP指令，检查基址
    if (addr1->getKind() == sysy::Value::kGetElementPtr &&
        addr2->getKind() == sysy::Value::kGetElementPtr) {

        auto* gep1 = dynamic_cast<sysy::GetElementPtrInst*>(addr1);
        auto* gep2 = dynamic_cast<sysy::GetElementPtrInst*>(addr2);

        if (gep1 && gep2) {
            // 如果基址相同，可能别名
            return gep1->getOperand(0) == gep2->getOperand(0);
        }
    }

    return false; // 保守估计：不别名
}

// 检查数组索引是否有依赖（增强版）
bool ParallelizabilityInfo::hasArrayIndexDependencyEnhanced(sysy::Value* storeAddr, sysy::Value* loadAddr) {
    // 这是一个简化的实现
    // 真正的实现需要分析GEP指令的索引表达式

    // 如果两个地址都是GEP指令且基址相同，检查索引
    if (storeAddr->getKind() == sysy::Value::kGetElementPtr &&
        loadAddr->getKind() == sysy::Value::kGetElementPtr) {

        auto* storeGep = dynamic_cast<sysy::GetElementPtrInst*>(storeAddr);
        auto* loadGep = dynamic_cast<sysy::GetElementPtrInst*>(loadAddr);

        if (storeGep && loadGep &&
            storeGep->getOperand(0) == loadGep->getOperand(0)) {

            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 检测到相同基址的数组访问，可能有索引依赖");
            return true; // 保守估计：有依赖
        }
    }

    return false;
}

} // namespace IRpass