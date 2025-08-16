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

//==================== 归纳变量分析函数实现 ====================

// 归纳变量分析函数
InductionVariableInfo ParallelizabilityInfo::analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi) {
    InductionVariableInfo info;

    if (!loop || !phi || !loop->header) {
        return info;
    }

    info.phi = phi;
    std::cout << "[ParallelizabilityAnalysis] 分析PHI节点: " << phi->getName() << std::endl;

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
                    std::cout << "[ParallelizabilityAnalysis]   PHI在比较指令中使用" << std::endl;

                    // 找到边界值（比较指令的另一个操作数）
                    for (int i = 0; i < cmp->getNumOperands(); ++i) {
                        if (cmp->getOperand(i) != phi) {
                            info.boundValue = cmp->getOperand(i);
                            std::cout << "[ParallelizabilityAnalysis]   找到边界值: " << info.boundValue->getName() << std::endl;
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

        std::cout << "[ParallelizabilityAnalysis]   incoming " << i << " 来自块: " << incomingBlock->getName() << std::endl;

        // 检查是否来自循环外（preheader）
        if (loop->blocks.find(incomingBlock) == loop->blocks.end()) {
            // 来自循环外的是初值
            info.initValue = incomingValue;
            std::cout << "[ParallelizabilityAnalysis]   找到初值来自循环外: " << incomingBlock->getName() << std::endl;
        } else {
            // 来自循环内的，分析是否是步长模式
            if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(incomingValue)) {
                info.stepInst = binOp;
                std::cout << "[ParallelizabilityAnalysis]   分析步长指令: " << binOp->getName() << std::endl;

                if (binOp->getKind() == sysy::Value::kAdd) {
                    // 检查是否是 phi + constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        std::cout << "[ParallelizabilityAnalysis]   找到步长常数（phi + const）" << std::endl;
                    } else if (binOp->getOperand(1) == phi && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(0);
                        std::cout << "[ParallelizabilityAnalysis]   找到步长常数（const + phi）" << std::endl;
                    }
                } else if (binOp->getKind() == sysy::Value::kSub) {
                    // 检查是否是 phi - constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        std::cout << "[ParallelizabilityAnalysis]   找到步长常数（phi - const）" << std::endl;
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
    if (!info.isValid) {
        std::cout << "[ParallelizabilityAnalysis] 归纳变量分析失败，PHI: " << (info.phi ? info.phi->getName() : "null") << std::endl;
        std::cout << "[ParallelizabilityAnalysis]   - initValue: " << (info.initValue ? info.initValue->getName() : "null") << std::endl;
        std::cout << "[ParallelizabilityAnalysis]   - stepValue: " << (info.stepValue ? info.stepValue->getName() : "null") << std::endl;
        std::cout << "[ParallelizabilityAnalysis]   - stepInst: " << (info.stepInst ? info.stepInst->getName() : "null") << std::endl;
        std::cout << "[ParallelizabilityAnalysis]   - cmpInst: " << (info.cmpInst ? info.cmpInst->getName() : "null") << std::endl;
        std::cout << "[ParallelizabilityAnalysis]   - boundValue: " << (info.boundValue ? info.boundValue->getName() : "null") << std::endl;
    }

    return info;
}

LoopInstructionInfo ParallelizabilityInfo::analyzeLoopInstructions(Loop* loop) {
    LoopInstructionInfo info;

    if (!loop || !loop->header) {
        return info;
    }

    // 分析循环头中的PHI节点
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 尝试分析为归纳变量
            InductionVariableInfo ivInfo = analyzeInductionVariable(loop, phi);
            if (ivInfo.isValid) {
                info.inductionVars.push_back(ivInfo);
            } else {
                info.otherPhis.push_back(phi);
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

// 循环交换时的归纳变量处理函数
bool ParallelizabilityInfo::swapInductionVariables(const LoopInstructionInfo& outerInfo,
                                                   const LoopInstructionInfo& innerInfo,
                                                   sysy::BasicBlock* outerHeader,
                                                   sysy::BasicBlock* innerHeader) {

    if (!outerInfo.isValid || !innerInfo.isValid ||
        !outerHeader || !innerHeader) {
        return false;
    }

    std::cout << "[ParallelizabilityAnalysis] 开始交换归纳变量" << std::endl;
    std::cout << "[ParallelizabilityAnalysis] 外层循环归纳变量数量: " << outerInfo.inductionVars.size() << std::endl;
    std::cout << "[ParallelizabilityAnalysis] 内层循环归纳变量数量: " << innerInfo.inductionVars.size() << std::endl;

    // 创建值映射表，用于更新指令中的操作数
    std::map<sysy::Value*, sysy::Value*> valueMap;

    // 交换归纳变量的边界值
    for (const auto& outerIV : outerInfo.inductionVars) {
        for (const auto& innerIV : innerInfo.inductionVars) {
            // 交换比较指令中的边界值
            if (outerIV.cmpInst && innerIV.cmpInst) {
                // 找到比较指令中的边界值操作数位置
                for (int i = 0; i < outerIV.cmpInst->getNumOperands(); ++i) {
                    if (outerIV.cmpInst->getOperand(i) == outerIV.boundValue) {
                        // 暂存原边界值
                        sysy::Value* tempBound = outerIV.boundValue;

                        // 交换边界值
                        outerIV.cmpInst->setOperand(i, innerIV.boundValue);

                        // 在内层循环中找到对应位置并设置
                        for (int j = 0; j < innerIV.cmpInst->getNumOperands(); ++j) {
                            if (innerIV.cmpInst->getOperand(j) == innerIV.boundValue) {
                                innerIV.cmpInst->setOperand(j, tempBound);
                                break;
                            }
                        }
                        break;
                    }
                }
            }
        }
    }

    // 更新PHI节点的incoming关系
    // 这部分需要根据新的控制流结构来调整PHI节点的incoming blocks

    std::cout << "[ParallelizabilityAnalysis] 归纳变量交换完成" << std::endl;
    return true;
}

// 追溯到真正的初值（递归追溯PHI节点）
static sysy::Value* traceToConstantInitValue(sysy::Value* value) {
    if (!value) {
        return nullptr;
    }

    // 如果已经是常量，直接返回
    if (auto* constant = dynamic_cast<sysy::ConstantValue*>(value)) {
        return constant;
    }

    // 如果是PHI节点，需要递归追溯其初值
    if (auto* phi = dynamic_cast<sysy::PhiInst*>(value)) {
        // 查找来自循环外部的初值（通常是第一个incoming，来自preheader）
        for (int i = 0; i < phi->getNumIncomings(); ++i) {
            sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
            sysy::Value* incomingValue = phi->getIncomingValue(i);

            // 通常第一个incoming是来自循环外部的初值
            // 或者我们可以通过块名判断（entry, preheader等）
            if (incomingBlock && (incomingBlock->getName() == "entry" ||
                                 incomingBlock->getName().find("preheader") != std::string::npos ||
                                 i == 0)) {  // 简单策略：取第一个incoming作为初值
                return traceToConstantInitValue(incomingValue);  // 递归追溯
            }
        }

        // 如果没有找到明确的初值分支，返回第一个incoming
        if (phi->getNumIncomings() > 0) {
            return traceToConstantInitValue(phi->getIncomingValue(0));
        }
    }

    // 如果是指令，尝试追溯
    if (auto* inst = dynamic_cast<sysy::Instruction*>(value)) {
        // 对于简单的赋值或加载指令，继续追溯
        if (inst->getKind() == sysy::Value::kLoad) {
            // 这是一个load指令，我们需要找到对应的store
            // 但这比较复杂，暂时返回常量0作为默认值
            return sysy::ConstantValue::get(0);
        }

        // 对于其他指令，检查操作数是否有常量
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            auto* operand = inst->getOperand(i);
            if (auto* constant = dynamic_cast<sysy::ConstantValue*>(operand)) {
                return constant;
            }
        }
    }

    // 如果无法追溯到常量，返回常量0作为默认值
    return sysy::ConstantValue::get(0);
}

//==================== ParallelizabilityAnalysisPass 已移除 ====================
// 请使用 ParallelizabilityInfo 类进行并行化分析

// ParallelizabilityAnalysisPass 的所有方法已被移除

// 所有 ParallelizabilityAnalysisPass 方法已被移除

} // namespace IRpass