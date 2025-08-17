#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/IRPassInfo.h"
#include "Debug.h"
#include <algorithm>
#include <unordered_set>
#include <set>
#include <functional>
#include "utils/Debug.h"
namespace IRpass {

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
    // 阶段一：对所有循环进行基础分析
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] === 阶段一：基础分析 ===");
    for (const auto* loop : loopInfo->getLoops()) {
        if (loop && loop->header) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 基础分析循环: " + loop->header->getName());
            LoopAnalysisInfo basicInfo = analyzeLoopBasics(loop);
            loopBasicInfo_[loop->header] = basicInfo;
        }
    }

    // 阶段二：构建嵌套循环关系并做全局并行化决策
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] === 阶段二：全局决策 ===");
    buildNestedLoopRelationships();
    makeGlobalParallelizationDecisions();

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 两阶段分析完成，共分析 " +
                      std::to_string(loopBasicInfo_.size()) + " 个循环，" +
                      std::to_string(loopResults_.size()) + " 个并行化决策");

    // 打印详细的分析结果
    printAnalysisResults();

    setValid(true);
}

std::optional<ParallelizationInfo>
ParallelizabilityInfo::getLoopParallelizationInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}



// 注意：旧的单循环分析函数已被重构为两阶段分析
// 现在使用 analyzeLoopBasics (阶段一) + makeGlobalParallelizationDecisions (阶段二)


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

// 注意：旧的 calculateBenefit 和 selectStrategy 函数已被重构
// 现在使用 calculateBasicBenefit 和新的 selectStrategy(LoopAnalysisInfo)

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

// 简化的归纳变量分析函数
std::vector<InductionVariableInfo> ParallelizabilityInfo::analyzeInductionVariables(Loop* loop) {
    std::vector<InductionVariableInfo> inductionVars;
    if (!loop || !loop->header) {
        return inductionVars;
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 开始分析循环条件中的PHI节点...");

    // 分析比较指令中的PHI操作数
    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                for (int i = 0; i < cmp->getNumOperands(); ++i) {
                    if (auto* phi = dynamic_cast<sysy::PhiInst*>(cmp->getOperand(i))) {
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizabilityAnalysis] 发现比较指令中的PHI操作数: " + phi->getName());

                        InductionVariableInfo ivInfo = analyzeInductionVariable(loop, phi);
                        if (ivInfo.isValid) {
                            inductionVars.push_back(ivInfo);
                        }
                    }
                }
            }
        }
    }

    return inductionVars;
}

// 构建嵌套循环信息 - 从最外层循环递归收集所有嵌套层次
NestedLoopInfo ParallelizabilityInfo::buildNestedLoopInfo(const Loop* outerLoop) {
    NestedLoopInfo nestedInfo;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 开始构建嵌套循环信息，起始循环: " + outerLoop->header->getName());

    // 递归收集从外到内的所有循环层次
    std::function<void(const Loop*)> collectLevels = [&](const Loop* loop) {
        nestedInfo.loops.push_back(loop);

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "[ParallelizabilityAnalysis] 收集第" + std::to_string(nestedInfo.loops.size()) +
            "层循环: " + loop->header->getName());

        // 分析当前层的归纳变量
        auto inductionVars = analyzeInductionVariables(const_cast<Loop*>(loop));
        if (!inductionVars.empty()) {
            nestedInfo.inductionVars.push_back(inductionVars[0].phi);
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "[ParallelizabilityAnalysis] 第" + std::to_string(nestedInfo.loops.size()) +
                "层找到归纳变量: " + inductionVars[0].phi->getName());
        } else {
            nestedInfo.inductionVars.push_back(nullptr);
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "[ParallelizabilityAnalysis] 第" + std::to_string(nestedInfo.loops.size()) +
                "层未找到有效归纳变量");
        }

        // 递归处理子循环（简化：只处理第一个子循环）
        if (!loop->subLoops.empty()) {
            const Loop* firstChild = *loop->subLoops.begin();
            collectLevels(firstChild);
        }
        // 如果没有子循环，递归自然结束
    };

    collectLevels(outerLoop);
    nestedInfo.depth = nestedInfo.loops.size();

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 嵌套循环信息构建完成，总深度: " + std::to_string(nestedInfo.depth));

    return nestedInfo;
}

// ================================ 阶段一：基础分析函数 ================================

// 基础循环分析（不做并行化决策）
LoopAnalysisInfo ParallelizabilityInfo::analyzeLoopBasics(const Loop* loop) {
    LoopAnalysisInfo info;
    info.loop = *loop;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 开始基础分析循环: " + loop->header->getName());

    // 1. 分析归纳变量
    info.inductionVars = analyzeInductionVariables(const_cast<Loop*>(loop));
    info.analysisNotes.push_back("找到 " + std::to_string(info.inductionVars.size()) + " 个归纳变量");

    // 2. 收集内存访问
    info.memoryAccesses = collectMemoryAccesses(loop);
    info.analysisNotes.push_back("收集到 " + std::to_string(info.memoryAccesses.size()) + " 个内存访问");

    // 3. 查找归约变量 (暂时注释掉，专注于基本依赖分析)
    // info.reductionVars = findReductionVars(loop);
    // info.analysisNotes.push_back("找到 " + std::to_string(info.reductionVars.size()) + " 个归约变量");
    info.analysisNotes.push_back("归约分析已禁用");

    // 4. 估算循环次数
    info.estimatedIterations = estimateLoopIterations(loop, info.inductionVars);
    if (info.estimatedIterations.has_value()) {
        info.analysisNotes.push_back("估算循环次数: " + std::to_string(info.estimatedIterations.value()));
    } else {
        info.analysisNotes.push_back("无法估算循环次数");
    }

    // 5. 计算基础收益
    info.estimatedBenefit = calculateBasicBenefit(info);
    info.analysisNotes.push_back("估算收益: " + std::to_string(info.estimatedBenefit));

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 循环 " + loop->header->getName() + " 基础分析完成");

    return info;
}

// 估算循环次数（基于归纳变量的上界、下界和步长）
std::optional<int64_t> ParallelizabilityInfo::estimateLoopIterations(const Loop* loop, const std::vector<InductionVariableInfo>& inductionVars) {
    if (inductionVars.empty()) {
        return std::nullopt;
    }

    // 查找主要的归纳变量（通常是第一个）
    const auto& primaryInduction = inductionVars[0];

    // 检查归纳变量是否有效且有必要的信息
    if (!primaryInduction.isValid || !primaryInduction.initValue ||
        !primaryInduction.stepValue || !primaryInduction.boundValue) {
        return std::nullopt;
    }

    // 从ConstantValue中提取常量值
    auto extractConstantValue = [](const Value* value) -> std::optional<int64_t> {
        if (!value) return std::nullopt;

        // 尝试转换为ConstantValue
        if (auto* constVal = dynamic_cast<const ConstantValue*>(value)) {
            if (constVal->isI32() || constVal->isInt()) {
                return static_cast<int64_t>(constVal->getInt());
            }
        }

        return std::nullopt;
    };

    // 提取初始值、步长和边界值
    auto initOpt = extractConstantValue(primaryInduction.initValue);
    auto stepOpt = extractConstantValue(primaryInduction.stepValue);
    auto boundOpt = extractConstantValue(primaryInduction.boundValue);

    if (!initOpt || !stepOpt || !boundOpt) {
        return std::nullopt;
    }

    int64_t init = initOpt.value();
    int64_t step = stepOpt.value();
    int64_t bound = boundOpt.value();

    // 计算循环次数
    if (step > 0) {
        // 向上计数：for(i=init; i<bound; i+=step)
        if (bound > init) {
            return (bound - init + step - 1) / step;  // 向上取整
        }
    } else if (step < 0) {
        // 向下计数：for(i=init; i>bound; i+=step)
        if (init > bound) {
            return (init - bound - step - 1) / (-step);  // 向上取整
        }
    }

    // 步长为0或者边界条件不满足，无法确定次数
    return std::nullopt;
}

// 计算基础收益（主要基于循环次数）
double ParallelizabilityInfo::calculateBasicBenefit(const LoopAnalysisInfo& info) {
    double benefit = 0.0;

    // 基于归纳变量的收益
    if (!info.inductionVars.empty()) {
        benefit += 20.0;
    }

    // 基于内存访问数量的收益
    benefit += info.memoryAccesses.size() * 5.0;

    // 归约操作的额外收益 (暂时注释掉)
    // benefit += info.reductionVars.size() * 10.0;

    return std::max(0.0, benefit);
}

// ================================ 阶段二：全局决策函数 ================================

// 构建嵌套循环关系
void ParallelizabilityInfo::buildNestedLoopRelationships() {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 开始构建嵌套循环关系...");

    nestedLoopGroups_.clear();

    // 找到所有最外层循环，构建嵌套组
    for (const auto& [header, basicInfo] : loopBasicInfo_) {
        const Loop* loop = &basicInfo.loop;

        // 只处理最外层循环
        if (loop->getParent() == nullptr) {
            NestedLoopGroup group;

            // 构建嵌套信息
            NestedLoopInfo nestedInfo = buildNestedLoopInfo(loop);
            group.levels = nestedInfo.loops;
            group.depth = nestedInfo.depth;

            // 收集对应的分析信息
            for (const Loop* levelLoop : group.levels) {
                auto it = loopBasicInfo_.find(levelLoop->header);
                if (it != loopBasicInfo_.end()) {
                    group.levelInfos.push_back(&it->second);
                }
            }

            nestedLoopGroups_.push_back(group);

            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "[ParallelizabilityAnalysis] 构建嵌套组，深度: " + std::to_string(group.depth) +
                "，起始循环: " + loop->header->getName());
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 构建完成，共 " + std::to_string(nestedLoopGroups_.size()) + " 个嵌套组");
}

// 全局并行化决策
void ParallelizabilityInfo::makeGlobalParallelizationDecisions() {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 开始全局并行化决策...");

    for (auto& group : nestedLoopGroups_) {
        // 分析整个嵌套结构的依赖关系
        group.dependencies = analyzeNestedDependencies(group);

        // 找到最优并行化层次
        int bestLevel = findBestParallelLevel(group);

        // 标记并行化决策
        markParallelizationDecisions(group, bestLevel);

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "[ParallelizabilityAnalysis] 嵌套组决策完成，选择层次: " + std::to_string(bestLevel));
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 全局决策完成，共产生 " + std::to_string(loopResults_.size()) + " 个决策");
}

// 分析嵌套循环的依赖关系
std::set<DepEdge> ParallelizabilityInfo::analyzeNestedDependencies(const NestedLoopGroup& group) {
    std::set<DepEdge> allDeps;

    // 收集所有层次的内存访问
    std::vector<MemoryAccess> allAccesses;
    for (const LoopAnalysisInfo* levelInfo : group.levelInfos) {
        allAccesses.insert(allAccesses.end(),
                          levelInfo->memoryAccesses.begin(),
                          levelInfo->memoryAccesses.end());
    }

    // 构建嵌套循环信息
    NestedLoopInfo nestedInfo;
    nestedInfo.loops = group.levels;
    nestedInfo.depth = group.depth;
    for (const LoopAnalysisInfo* levelInfo : group.levelInfos) {
        if (!levelInfo->inductionVars.empty()) {
            nestedInfo.inductionVars.push_back(levelInfo->inductionVars[0].phi);
        } else {
            nestedInfo.inductionVars.push_back(nullptr);
        }
    }

    // 分析依赖关系
    for (size_t i = 0; i < allAccesses.size(); ++i) {
        for (size_t j = i + 1; j < allAccesses.size(); ++j) {
            DepEdge edge = analyzeNestedLoopDependence(allAccesses[i], allAccesses[j], nestedInfo);
            if (edge.type != DependenceType::None) {
                allDeps.insert(edge);
            }
        }
    }

    return allDeps;
}

// 找到最优并行化层次
int ParallelizabilityInfo::findBestParallelLevel(const NestedLoopGroup& group) {
    int bestLevel = -1;
    double bestBenefit = 0.0;

    std::vector<DepEdge> depVector(group.dependencies.begin(), group.dependencies.end());

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 开始分析最优并行化层次，嵌套深度: " + std::to_string(group.depth) +
        "，依赖关系数量: " + std::to_string(depVector.size()));

    // 打印所有依赖关系
    for (size_t i = 0; i < depVector.size(); ++i) {
        const auto& dep = depVector[i];
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "[ParallelizabilityAnalysis] 依赖" + std::to_string(i) + ": " +
            std::to_string(dep.from_id) + " -> " + std::to_string(dep.to_id) +
            " (类型: " + std::to_string(static_cast<int>(dep.type)) +
            ", 层次: " + std::to_string(dep.dependenceLevel) + ")");
    }

    // 分析每一层的并行性
    for (int level = 1; level <= group.depth; ++level) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "[ParallelizabilityAnalysis] 检查第" + std::to_string(level) + "层是否可并行化...");

        bool canParallelize = canParallelizeLevel(level, depVector);

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "[ParallelizabilityAnalysis] 第" + std::to_string(level) + "层可并行化: " +
            (canParallelize ? "是" : "否"));

        if (canParallelize && level <= static_cast<int>(group.levelInfos.size())) {
            double benefit = group.levelInfos[level - 1]->estimatedBenefit;
            // 外层优先策略
            benefit += (group.depth - level + 1) * 10.0;

            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "[ParallelizabilityAnalysis] 第" + std::to_string(level) + "层收益: " + std::to_string(benefit));

            if (benefit > bestBenefit) {
                bestBenefit = benefit;
                bestLevel = level;
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                    "[ParallelizabilityAnalysis] 更新最优层次为: " + std::to_string(bestLevel));
            }
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "[ParallelizabilityAnalysis] 最终选择层次: " + std::to_string(bestLevel) +
        " (收益: " + std::to_string(bestBenefit) + ")");

    return bestLevel;
}

// 标记并行化决策
void ParallelizabilityInfo::markParallelizationDecisions(const NestedLoopGroup& group, int bestLevel) {
    for (int level = 1; level <= group.depth; ++level) {
        const Loop* loop = group.levels[level - 1];
        const LoopAnalysisInfo* basicInfo = group.levelInfos[level - 1];

        ParallelizationInfo decision;
        decision.loop = basicInfo->loop;
        decision.detailedInductionVars = basicInfo->inductionVars;
        decision.reductionVars = basicInfo->reductionVars;
        decision.benefitScore = basicInfo->estimatedBenefit;
        decision.estimatedIterations = basicInfo->estimatedIterations;

        if (level == bestLevel) {
            decision.isParallelizable = true;
            decision.selectedLevel = level;
            decision.strategy = selectStrategy(*basicInfo);
            decision.reasons.push_back("选择为最优并行化层次");
        } else {
            decision.isParallelizable = false;
            decision.selectedLevel = -1;
            decision.strategy = ParallelStrategy::None;
            if (bestLevel > 0) {
                decision.reasons.push_back("第" + std::to_string(bestLevel) + "层被选择为最优");
            } else {
                decision.reasons.push_back("嵌套结构中无可并行化层次");
            }
        }

        loopResults_[loop->header] = decision;
    }
}

// 选择并行化策略（基于循环次数和收益）
ParallelStrategy ParallelizabilityInfo::selectStrategy(const LoopAnalysisInfo& info) {
    // 优先基于循环次数判断
    if (info.estimatedIterations.has_value()) {
        int64_t iterations = info.estimatedIterations.value();
        if (iterations < 100) {
            // 少于100次，不值得并行化
            return ParallelStrategy::None;
        }
        // 超过100次，值得并行化
    } else {
        // 无法估算次数时，基于收益分数保守判断
        if (info.estimatedBenefit < 50.0) {
            return ParallelStrategy::None;
        }
    }

    // 归约并行策略暂时注释掉，专注于基本并行化
    // if (!info.reductionVars.empty()) {
    //     return ParallelStrategy::ReductionParallel;
    // }

    return ParallelStrategy::SimpleParallel;
}

// ================================ 调试和测试函数 ================================

void ParallelizabilityInfo::printAnalysisResults() {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "\n========== [ParallelizabilityAnalysis] 详细分析结果 ==========");

    // 打印基础分析结果
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "=== 阶段一：基础分析结果 ===");
    for (const auto& [header, basicInfo] : loopBasicInfo_) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "循环 " + header->getName() + ":");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 归纳变量: " + std::to_string(basicInfo.inductionVars.size()) + " 个");
        for (size_t i = 0; i < basicInfo.inductionVars.size(); ++i) {
            const auto& iv = basicInfo.inductionVars[i];
            if (iv.phi) {
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                    "    [" + std::to_string(i) + "] " + iv.phi->getName() +
                    " (有效: " + (iv.isValid ? "是" : "否") + ")");
            }
        }
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 内存访问: " + std::to_string(basicInfo.memoryAccesses.size()) + " 个");
        // Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        //     "  - 归约变量: " + std::to_string(basicInfo.reductionVars.size()) + " 个");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 归约变量: 已禁用");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 基础收益: " + std::to_string(basicInfo.estimatedBenefit));

        // 打印分析备注
        for (const auto& note : basicInfo.analysisNotes) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "  - 备注: " + note);
        }
    }

    // 打印嵌套循环组
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "\n=== 嵌套循环组信息 ===");
    for (size_t i = 0; i < nestedLoopGroups_.size(); ++i) {
        const auto& group = nestedLoopGroups_[i];
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "嵌套组 " + std::to_string(i) + " (深度: " + std::to_string(group.depth) + "):");
        for (size_t j = 0; j < group.levels.size(); ++j) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "  第" + std::to_string(j+1) + "层: " + group.levels[j]->header->getName());
        }
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  依赖关系: " + std::to_string(group.dependencies.size()) + " 个");

        // 打印依赖详情
        for (const auto& dep : group.dependencies) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "    依赖: " + std::to_string(dep.from_id) + " -> " + std::to_string(dep.to_id) +
                " (类型: " + std::to_string(static_cast<int>(dep.type)) +
                ", 层次: " + std::to_string(dep.dependenceLevel) + ")");
        }
    }

    // 打印最终决策
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "\n=== 阶段二：并行化决策结果 ===");
    for (const auto& [header, decision] : loopResults_) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "循环 " + header->getName() + ":");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 可并行化: " + std::string(decision.isParallelizable ? "✓ 是" : "✗ 否"));
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 策略: " + std::to_string(static_cast<int>(decision.strategy)));
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 选择层次: " + std::to_string(decision.selectedLevel));
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
            "  - 收益分数: " + std::to_string(decision.benefitScore));

        // 打印决策原因
        for (const auto& reason : decision.reasons) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
                "  - 原因: " + reason);
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT,
        "========== 分析结果输出完成 ==========\n");
}

} // namespace IRpass