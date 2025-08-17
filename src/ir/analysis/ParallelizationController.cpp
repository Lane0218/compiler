#include "ir/analysis/ParallelizationController.h"
#include "ir/IRPassInfo.h"
#include "utils/Debug.h"
#include <algorithm>

namespace IRpass {

// ==============================================函数级别的分析========================================
void ParallelizationController::performAnalysis() {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [ParallelizationController] 开始并行化分析 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 函数名: " + passUnit->getName());

    // 清空之前的结果
    loopResults_.clear();

    // 检查是否有PassInfoManager
    if (!passInfoManager_) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 警告: 没有PassInfoManager，无法进行完整分析");
        setValid(true);
        return;
    }
    
    // 获取循环分析信息
    LoopInfo* loopInfo = passInfoManager_->getLoopInfo(passUnit);
    if (!loopInfo || !loopInfo->getValid()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 警告: 无法获取有效的循环分析信息");
        setValid(true);
        return;
    }
    
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 找到 " + std::to_string(loopInfo->getLoops().size()) + " 个循环");
    
    // 对每个循环进行并行性分析
    for (const auto* loop : loopInfo->getLoops()) {
        if (loop && loop->header) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 分析循环头: " + loop->header->getName());

            ParallelizationInfo info = analyzeLoop(loop);
            loopResults_[loop->header] = info;

            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 循环 " + loop->header->getName() +
                              " 可并行化: " + (info.isParallelizable ? "是" : "否"));

            if (!info.isParallelizable && !info.reasons.empty()) {
                std::string reasonsStr = "[ParallelizationController] 不可并行化原因: ";
                for (const auto& reason : info.reasons) {
                    reasonsStr += reason + "; ";
                }
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, reasonsStr);
            }
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 分析完成，共分析 " + std::to_string(loopResults_.size()) + " 个循环");
    setValid(true);
}

std::optional<ParallelizationInfo>
ParallelizationController::getLoopParallelizationInfo(const sysy::BasicBlock* loopHeader) const {
    auto it = loopResults_.find(loopHeader);
    return (it != loopResults_.end()) ? std::make_optional(it->second) : std::nullopt;
}

//==================================函数内并行循环分析函数==================================
ParallelizationInfo ParallelizationController::analyzeLoop(const Loop* loop) {
    ParallelizationInfo info;
    info.loop = *loop;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 开始详细分析循环...");

    // 1. 使用归纳变量分析器分析循环结构
    LoopInstructionInfo loopInstInfo = inductionAnalyzer_.analyzeLoopInstructions(const_cast<Loop*>(loop));
    info.loopInstructionInfo = loopInstInfo;
    info.detailedInductionVars = loopInstInfo.inductionVars;
    
    // 设置兼容字段
    if (!info.detailedInductionVars.empty()) {
        info.inductionVar = info.detailedInductionVars[0].phi;
    }

    // 2. 使用依赖分析器收集内存访问和分析依赖
    auto accesses = dependenceAnalyzer_.collectMemoryAccesses(loop);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 收集到 " + std::to_string(accesses.size()) + " 个内存访问");

    auto dependencies = dependenceAnalyzer_.analyzeDependencies(accesses, loop);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[ParallelizationController] 分析到 " + std::to_string(dependencies.size()) + " 个依赖关系");

    // 3. 查找归约变量
    info.reductionVars = dependenceAnalyzer_.findReductionVars(loop);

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

double ParallelizationController::calculateBenefit(const ParallelizationInfo& info) {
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

ParallelStrategy ParallelizationController::selectStrategy(const ParallelizationInfo& info) {
    if (info.benefitScore < 10.0) {
        return ParallelStrategy::None;
    }

    if (!info.reductionVars.empty()) {
        return ParallelStrategy::ReductionParallel;
    }

    return ParallelStrategy::SimpleParallel;
}

} // namespace IRpass
