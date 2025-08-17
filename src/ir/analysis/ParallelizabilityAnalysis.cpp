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

    // 1. 先分析归纳变量和循环指令 - 为依赖分析提供基础信息
    LoopInstructionInfo loopInstInfo = analyzeLoopInstructions(const_cast<Loop*>(loop));
    info.loopInstructionInfo = loopInstInfo;
    info.detailedInductionVars = loopInstInfo.inductionVars;

    // 设置兼容字段
    if (!info.detailedInductionVars.empty()) {
        info.inductionVar = info.detailedInductionVars[0].phi;
    }

    // 2. 收集内存访问 - 利用Loop对象已有的blocks集合
    auto accesses = collectMemoryAccesses(loop);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 收集到 " + std::to_string(accesses.size()) + " 个内存访问");

    // 3. 分析依赖关系 - 现在可以使用归纳变量信息
    auto dependencies = analyzeDependenciesWithInfo(accesses, info);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 分析到 " + std::to_string(dependencies.size()) + " 个依赖关系");

    info.reductionVars = findReductionVars(loop);

    // 4. 使用新的嵌套循环并行化判定理论
    // 注意：这里简化为单层循环处理，多层循环需要额外的嵌套信息
    std::vector<DepEdge> depVector(dependencies.begin(), dependencies.end());

    // 对于单层循环，检查第1层是否可并行化
    bool canParallelize = canParallelizeLevel(1, depVector);

    // 5. 计算收益和选择策略
    info.benefitScore = calculateBenefit(info);
    info.strategy = selectStrategy(info);

    // 6. 最终决策 - 基于嵌套循环并行化定理
    // 临时修改：强制设置所有循环为可并行，用于测试基本块移动功能
    info.isParallelizable = true; // 原来是：canParallelize && info.strategy != ParallelStrategy::None;

    // 7. 记录原因
    if (!info.isParallelizable) {
        if (!canParallelize) {
            info.reasons.push_back("根据嵌套循环并行化定理，存在阻止并行化的依赖关系");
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
                // 简化处理：将单个索引放入indices数组
                if (auto* addr = getAddressOperand(inst.get())) {
                    access.indices.push_back(addr);
                }
                accesses.push_back(access);
            }
        }
    }

    return accesses;
}


std::set<DepEdge>
ParallelizabilityInfo::analyzeDependenciesWithInfo(const std::vector<MemoryAccess>& accesses,
                                                   const ParallelizationInfo& info) {
    std::set<DepEdge> deps;

    for (size_t i = 0; i < accesses.size(); ++i) {
        for (size_t j = i + 1; j < accesses.size(); ++j) {
            const auto& a = accesses[i];
            const auto& b = accesses[j];

            if (hasLoopCarriedDepWithInfo(a, b, info)) {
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
                        (isReductionVar(a.inst, &info.loop) || isReductionVar(b.inst, &info.loop))) {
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



bool ParallelizabilityInfo::hasLoopCarriedDepWithInfo(const MemoryAccess& a,
                                                      const MemoryAccess& b,
                                                      const ParallelizationInfo& info) {
    // 1. 基本检查
    if (a.base != b.base) return false;        // 不同基址，无依赖
    if (!a.isWrite && !b.isWrite) return false; // 都是读，无依赖

    // 2. 使用已有的归纳变量分析结果
    sysy::Value* inductionVar = nullptr;
    if (!info.detailedInductionVars.empty()) {
        // 使用第一个有效的归纳变量
        const auto& firstInduction = info.detailedInductionVars[0];
        if (firstInduction.isValid && firstInduction.phi) {
            inductionVar = firstInduction.phi;
        }
    }

    // 备选方案：使用旧的 inductionVar 字段
    if (!inductionVar && info.inductionVar) {
        inductionVar = info.inductionVar;
    }

    if (!inductionVar) {
        return true; // 找不到归纳变量，保守返回有依赖
    }

    // 3. 分析两个内存访问的索引模式 - 使用第一个索引进行简化分析
    const sysy::Value* indexA = a.indices.empty() ? nullptr : a.indices[0];
    const sysy::Value* indexB = b.indices.empty() ? nullptr : b.indices[0];
    return hasIndexConflict(indexA, indexB, inductionVar);
}

bool ParallelizabilityInfo::hasIndexConflict(const sysy::Value* indexA,
                                             const sysy::Value* indexB,
                                             const sysy::Value* inductionVar) {
    // 使用Lamport测试法进行数据依赖关系测试
    // 适用场景：下标表达式只包含一个索引变量，且两个表达式的索引变量的因子相同

    // 提取两个索引的线性模式：index = coeff * i + const
    int coeffA, constA, coeffB, constB;
    bool linearA = extractLinearPattern(indexA, inductionVar, coeffA, constA);
    bool linearB = extractLinearPattern(indexB, inductionVar, coeffB, constB);

    if (linearA && linearB) {
        // Lamport测试法：
        // 对于 A(..., b*i₁+c₁, ...) 和 A(..., b*i₂+c₂, ...)
        // 依赖问题转换为是否存在i₁和i₂满足：b*i₁+c₁ = b*i₂+c₂

        // 检查因子是否相同（Lamport测试法的适用条件）
        if (coeffA != coeffB) {
            // 因子不同，不适用Lamport测试法，保守处理
            return true;
        }

        // 因子相同的情况：b*i₁+c₁ = b*i₂+c₂
        // 简化为：b*(i₁-i₂) = c₂-c₁
        int b = coeffA; // 公共因子
        int constDiff = constB - constA; // c₂-c₁

        if (b == 0) {
            // 特殊情况：常数索引 a[c₁] vs a[c₂]
            if (constDiff == 0) {
                // 相同常数索引：a[c] vs a[c] - 层次为0依赖
                return false;
            } else {
                // 不同常数索引：a[c₁] vs a[c₂] - 无依赖
                return false;
            }
        }

        // 一般情况：b ≠ 0
        // 上面的方程有整数解当且仅当 (c₂-c₁) 能被 b 整除
        if (constDiff % b == 0) {
            // 存在整数解
            int d = constDiff / b; // 依赖距离 d = i₁-i₂ = (c₁-c₂)/b

            // 根据Lamport测试法：
            // - 如果 |d| ≤ Ui-Li，则存在依赖
            // - d > 0 ⇒ 流依赖（真依赖）
            // - d = 0 ⇒ 循环无关依赖（层次为0）
            // - d < 0 ⇒ 反依赖

            // 简化处理：假设循环范围足够大，|d| ≤ Ui-Li 总是成立
            // 实际应用中可以根据具体循环边界进行更精确的判断

            if (d == 0) {
                // 循环无关依赖（层次为0），不影响并行化
                return false;
            } else if (d > 0) {
                // 流依赖（层次为1的循环携带依赖），阻止并行化
                return true;
            } else {
                // 反依赖（d < 0），在并行化中通常不构成问题
                // 因为我们关心的是数据流的正向依赖
                return false;
            }
        } else {
            // 无整数解，不存在依赖
            return false;
        }
    }

    // 非线性表达式的情况
    if (!linearA || !linearB) {
        // 如果有一个是非线性的，不适用Lamport测试法
        // 保守地认为可能存在复杂依赖
        if (indexA == indexB) {
            return false; // 完全相同的表达式，层次为0依赖
        }
        return true; // 保守处理：可能存在依赖
    }

    return false; // 默认无依赖
}

bool ParallelizabilityInfo::extractLinearPattern(const sysy::Value* index,
                                                 const sysy::Value* inductionVar,
                                                 int& coefficient, int& constant) {
    coefficient = 0;
    constant = 0;

    if (!index) return false;

    // 直接是归纳变量：i
    if (index == inductionVar) {
        coefficient = 1;
        constant = 0;
        return true;
    }

    // 常数
    if (index->getKind() == sysy::Value::kConstant) {
        if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(index)) {
            coefficient = 0;
            constant = constVal->getInt();
            return true;
        }
    }

    // 二元运算
    if (auto* binOp = dynamic_cast<const sysy::BinaryInst*>(index)) {
        sysy::Value* left = binOp->getOperand(0);
        sysy::Value* right = binOp->getOperand(1);

        switch (binOp->getKind()) {
            case sysy::Value::kAdd:
                // i + c 或 c + i
                if (left == inductionVar && right->getKind() == sysy::Value::kConstant) {
                    coefficient = 1;
                    constant = dynamic_cast<const sysy::ConstantValue*>(right)->getInt();
                    return true;
                } else if (right == inductionVar && left->getKind() == sysy::Value::kConstant) {
                    coefficient = 1;
                    constant = dynamic_cast<const sysy::ConstantValue*>(left)->getInt();
                    return true;
                }
                break;

            case sysy::Value::kSub:
                // i - c
                if (left == inductionVar && right->getKind() == sysy::Value::kConstant) {
                    coefficient = 1;
                    constant = -dynamic_cast<const sysy::ConstantValue*>(right)->getInt();
                    return true;
                }
                break;

            case sysy::Value::kMul:
                // c * i 或 i * c
                if (left == inductionVar && right->getKind() == sysy::Value::kConstant) {
                    coefficient = dynamic_cast<const sysy::ConstantValue*>(right)->getInt();
                    constant = 0;
                    return true;
                } else if (right == inductionVar && left->getKind() == sysy::Value::kConstant) {
                    coefficient = dynamic_cast<const sysy::ConstantValue*>(left)->getInt();
                    constant = 0;
                    return true;
                }
                break;
        }
    }

    // GEP 指令：分析最后一个索引
    if (auto* gep = dynamic_cast<const sysy::GetElementPtrInst*>(index)) {
        if (gep->getNumOperands() > 1) {
            return extractLinearPattern(gep->getOperand(gep->getNumOperands() - 1),
                                       inductionVar, coefficient, constant);
        }
    }

    return false; // 非线性模式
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

// ==================== 新增：嵌套循环并行化判定函数 ====================

// 分析嵌套循环的方向向量
DepEdge ParallelizabilityInfo::analyzeNestedLoopDependence(const MemoryAccess& a,
                                                           const MemoryAccess& b,
                                                           const NestedLoopInfo& nestedInfo) {
    DepEdge edge;
    edge.from_id = a.id;
    edge.to_id = b.id;

    // 基本检查
    if (a.base != b.base) {
        edge.type = DependenceType::None;
        return edge;
    }

    // 确定依赖类型
    if (a.isWrite && b.isRead) {
        edge.type = DependenceType::Flow;
    } else if (a.isRead && b.isWrite) {
        edge.type = DependenceType::Anti;
    } else if (a.isWrite && b.isWrite) {
        edge.type = DependenceType::Output;
    } else {
        edge.type = DependenceType::None;
        return edge;
    }

    // 分析各层的依赖距离和方向向量
    edge.distances.resize(nestedInfo.depth);
    edge.directionVector.resize(nestedInfo.depth);
    edge.dependenceLevel = -1;  // 初始化为无依赖层次

    for (int level = 0; level < nestedInfo.depth; ++level) {
        const sysy::Value* inductionVar = nestedInfo.inductionVars[level];

        // 获取该层的索引表达式
        const sysy::Value* indexA = (level < static_cast<int>(a.indices.size())) ? a.indices[level] : nullptr;
        const sysy::Value* indexB = (level < static_cast<int>(b.indices.size())) ? b.indices[level] : nullptr;

        if (!indexA || !indexB) {
            edge.directionVector[level] = DirectionElement::Star;
            continue;
        }

        // 使用Lamport测试法分析该层的依赖
        int coeffA, constA, coeffB, constB;
        bool linearA = extractLinearPattern(indexA, inductionVar, coeffA, constA);
        bool linearB = extractLinearPattern(indexB, inductionVar, coeffB, constB);

        if (linearA && linearB && coeffA == coeffB) {
            int b_coeff = coeffA;
            int constDiff = constB - constA;

            if (b_coeff == 0) {
                // 常数索引
                if (constDiff == 0) {
                    edge.distances[level] = 0;
                    edge.directionVector[level] = DirectionElement::Zero;
                } else {
                    edge.type = DependenceType::None;  // 不同常数，无依赖
                    return edge;
                }
            } else if (constDiff % b_coeff == 0) {
                int distance = constDiff / b_coeff;
                edge.distances[level] = distance;

                if (distance == 0) {
                    edge.directionVector[level] = DirectionElement::Zero;
                } else if (distance > 0) {
                    edge.directionVector[level] = DirectionElement::Positive;
                    if (edge.dependenceLevel == -1) {
                        edge.dependenceLevel = level + 1;  // 记录第一个非零层次
                    }
                } else {
                    edge.directionVector[level] = DirectionElement::Negative;
                    if (edge.dependenceLevel == -1) {
                        edge.dependenceLevel = level + 1;
                    }
                }
            } else {
                edge.type = DependenceType::None;  // 无整数解，无依赖
                return edge;
            }
        } else {
            // 非线性或系数不同，保守处理
            edge.directionVector[level] = DirectionElement::Star;
        }
    }

    return edge;
}

// 根据嵌套循环并行化定理判断第l层是否可并行化
bool ParallelizabilityInfo::canParallelizeLevel(int level,
                                                const std::vector<DepEdge>& dependencies) {
    // 定理：嵌套循环L=(L1,L2,···,Lm)中的第l层循环Ll是可并行化的，当且仅当
    // L中不存在层次为l的依赖关系，或者
    // 不存在方向向量为L1=L2=···Ll-1=0，Ll=1，Ll+1=···=Lm=*的依赖关系

    for (const auto& dep : dependencies) {
        if (dep.type == DependenceType::None || dep.type == DependenceType::Reduction) {
            continue;  // 忽略无依赖和归约依赖
        }

        // 检查是否存在层次为level的依赖关系
        if (dep.hasLevelDependence(level)) {
            return false;  // 存在该层次的依赖，不可并行化
        }
    }

    return true;  // 不存在该层次的依赖，可以并行化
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