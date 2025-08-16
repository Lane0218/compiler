#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/IRPassInfo.h"
#include "Debug.h"
#include <algorithm>
#include <unordered_set>
#include <set>
#include "utils/Debug.h"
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


// ==============================================函数级别的分析========================================
void ParallelizabilityInfo::performAnalysis() {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [ParallelizabilityAnalysis] 开始并行化分析 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 函数名: " + passUnit->getName());

    // 清空之前的结果
    loopResults_.clear();

    // 检查是否有PassInfoManager
    if (!passInfoManager_) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 警告: 没有PassInfoManager，无法进行完整分析");
        setValid(true);
        return;
    }
    // 获取循环分析信息
    LoopInfo* loopInfo = passInfoManager_->getLoopInfo(passUnit);
    if (!loopInfo || !loopInfo->getValid()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 警告: 无法获取有效的循环分析信息");
        setValid(true);
        return;
    }
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 找到 " + std::to_string(loopInfo->getLoops().size()) + " 个循环");
    // 对每个循环进行并行性分析
    for (const auto* loop : loopInfo->getLoops()) {
        if (loop && loop->header) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析循环头: " + loop->header->getName());

            ParallelizationInfo info = analyzeLoop(loop);
            //loopResults_[loop->header] = info;

            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 循环 " + loop->header->getName() +
                              " 可并行化: " + (info.isParallelizable ? "是" : "否"));

            if (!info.isParallelizable && !info.reasons.empty()) {
                std::string reasonsStr = "[ParallelizabilityAnalysis] 不可并行化原因: ";
                for (const auto& reason : info.reasons) {
                    reasonsStr += reason + "; ";
                }
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, reasonsStr);
            }
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析完成，共分析 " + std::to_string(loopResults_.size()) + " 个循环");
    setValid(true);
}

std::optional<ParallelizationInfo>
ParallelizabilityInfo::getLoopParallelizationInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}







//==================================函数内并行循环分析函数==================================
// 这里分析依赖关系、判断是否可并行化只是搭了一个框架
ParallelizationInfo ParallelizabilityInfo::analyzeLoop(const Loop* loop) {
    ParallelizationInfo info;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始详细分析循环...");

    // 1. 收集内存访问 - 利用Loop对象已有的blocks集合
    auto accesses = collectMemoryAccesses(loop);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 收集到 " + std::to_string(accesses.size()) + " 个内存访问");

    // 2. 分析依赖关系
    auto dependencies = analyzeDependencies(accesses, loop);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析到 " + std::to_string(dependencies.size()) + " 个依赖关系");

    // 3. 识别变量类型 - 利用LoopAnalysis已有功能

    // 3.1 分析归纳变量和循环指令
    LoopInstructionInfo loopInstInfo = analyzeLoopInstructions(const_cast<Loop*>(loop));
    info.loopInstructionInfo = loopInstInfo;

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


// ============================辅助函数=============================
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

    // 简化的循环携带依赖检查：
    // 如果两个内存访问访问同一个基址，且至少有一个是写操作，
    // 则保守地认为可能存在循环携带依赖
    if (a.isWrite || b.isWrite) {
        return true; // 保守估计：有写操作就可能有依赖
    }

    return false; // 都是读操作，没有依赖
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






//==================== 归纳变量分析函数实现 ====================
// 归纳变量分析函数--------这里只分析了加减模式
InductionVariableInfo ParallelizabilityInfo::analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi) {
    InductionVariableInfo info;

    if (!loop || !phi || !loop->header) {
        return info;
    }
    info.phi = phi;
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析PHI节点: " + phi->getName());
    // 步骤1：检查这个PHI是否在循环头的比较指令中使用
    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                // 检查PHI是否在比较指令中使用
                if (cmp->getOperand(0) == phi || cmp->getOperand(1) == phi) {
                    info.cmpInst = cmp;
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   PHI在比较指令中使用");

                    // 找到边界值（比较指令的另一个操作数）
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   比较指令操作数数量: " + std::to_string(cmp->getNumOperands()));
                    for (int i = 0; i < cmp->getNumOperands(); ++i) {
                        auto* operand = cmp->getOperand(i);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   操作数 " + std::to_string(i) + ": " + operand->getName() +
                                          " (是否为PHI: " + (operand == phi ? "是" : "否") + ")");
                        if (operand != phi) {
                            info.boundValue = operand;
                            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   找到边界值: " + info.boundValue->getName());
                            break;
                        }
                    }
                }
            }
        }
    }
    // 步骤2：分析PHI节点的incoming值，寻找初值和步长模式
    for (int i = 0; i < phi->getNumIncomings(); ++i) {
        sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
        sysy::Value* incomingValue = phi->getIncomingValue(i);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   incoming " + std::to_string(i) + " 来自块: " + incomingBlock->getName());
        // 检查是否来自循环外（preheader）
        if (loop->blocks.find(incomingBlock) == loop->blocks.end()) {
            // 来自循环外的是初值
            info.initValue = incomingValue;
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   找到初值来自循环外: " + incomingBlock->getName());
        } else {
            // 来自循环内的，分析是否是步长模式
            if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(incomingValue)) {
                info.stepInst = binOp;
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   分析步长指令: " + binOp->getName());
                if (binOp->getKind() == sysy::Value::kAdd) {
                    // 检查是否是 phi + constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   找到步长常数（phi + const）");
                    } else if (binOp->getOperand(1) == phi && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(0);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   找到步长常数（const + phi）");
                    }
                } else if (binOp->getKind() == sysy::Value::kSub) {
                    // 检查是否是 phi - constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis]   找到步长常数（phi - const）");
                    }
                }
            }
        }
    }
    // 验证归纳变量的有效性
    info.isValid = (info.phi != nullptr &&
                   info.initValue != nullptr &&
                   info.stepValue != nullptr &&
                   info.cmpInst != nullptr &&
                   info.boundValue != nullptr);
    // 添加调试信息
    if (info.isValid) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 归纳变量分析成功，详细信息:");
    } else {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 归纳变量分析失败，详细信息:");
    }
    info.print(std::cout);
    return info;
}


LoopInstructionInfo ParallelizabilityInfo::analyzeLoopInstructions(Loop* loop) {
    LoopInstructionInfo info;
    if (!loop || !loop->header) {
        return info;
    }
    // 直接分析比较指令中的PHI操作数
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始分析循环条件中的PHI节点...");

    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                // 直接分析比较指令中的PHI操作数
                for (int i = 0; i < cmp->getNumOperands(); ++i) {
                    if (auto* phi = dynamic_cast<sysy::PhiInst*>(cmp->getOperand(i))) {
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现比较指令中的PHI操作数: " + phi->getName());
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始分析归纳变量PHI: " + phi->getName());

                        InductionVariableInfo ivInfo = analyzeInductionVariable(loop, phi);
                        if (ivInfo.isValid) {
                            info.inductionVars.push_back(ivInfo);
                        }
                    }
                }
            }
        }
    }

    // 收集所有其他PHI节点（不在比较指令中使用的）
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 检查这个PHI是否已经被分析过（是否在归纳变量列表中）
            bool isAnalyzed = false;
            for (const auto& ivInfo : info.inductionVars) {
                if (ivInfo.phi == phi) {
                    isAnalyzed = true;
                    break;
                }
            }

            if (!isAnalyzed) {
                info.otherPhis.push_back(phi);
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 收集其他PHI节点: " + phi->getName());
            }
        }
    }
    // 收集循环体中的所有指令
    for (auto* block : loop->blocks) {
        if (block != loop->header) {  // 排除循环头
            for (auto& inst : block->getInstructions()) {
                info.bodyInsts.push_back(inst.get());
            }
        }
    }
    info.isValid = !info.inductionVars.empty();
    return info;
}








} // namespace IRpass