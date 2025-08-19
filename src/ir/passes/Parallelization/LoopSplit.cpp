#include "ir/passes/Parallelization/LoopSplit.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/DominatorTree.h"
#include <set>
#include <cassert>
#include <map>
#include <vector>
#include <queue>
#include <algorithm>
#include <iostream>

using namespace sysy;

namespace IRpass {

bool LoopSplit::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopSplit] 开始循环分裂分析..." << std::endl;

    if (!function || function->isExternal()) {
        std::cout << "[LoopSplit] 跳过外部函数或空函数" << std::endl;
        return false;
    }

    // 获取循环分析信息
    LoopInfo* loopInfo = nullptr;
    if (passInfo) {
        passInfo->ensureFresh(function);
        loopInfo = passInfo->getLoopInfo(function);
    }

    if (!loopInfo) {
        std::cout << "[LoopSplit] ❌ 无法获取LoopInfo，跳过循环分裂" << std::endl;
        return false;
    }

    bool changed = false;

    // 遍历所有循环，寻找可以分裂的循环
    for (auto* loop : loopInfo->getLoops()) {
        if (canSplitLoop(loop)) {
            std::cout << "[LoopSplit] 发现可分裂循环，尝试分裂..." << std::endl;
            if (performLoopSplit(loop)) {
                changed = true;
                std::cout << "[LoopSplit] ✅ 循环分裂成功" << std::endl;
            } else {
                std::cout << "[LoopSplit] ❌ 循环分裂失败" << std::endl;
            }
        }
    }

    if (!changed) {
        std::cout << "[LoopSplit] 未发现可分裂的循环" << std::endl;
    }

    std::cout << "[LoopSplit] 循环分裂分析完成" << std::endl;
    return changed;
}

// 检查循环是否可以分裂
bool LoopSplit::canSplitLoop(const Loop* loop) {
    if (!loop || !loop->header) {
        return false;
    }

    // 只处理简单循环（无嵌套）
    if (!loop->getSubLoops().empty()) {
        return false;
    }

    // 检查是否有条件分支
    // return hasConditionalBranch(loop) && isSimpleLoop(loop);
}

// 执行循环分裂
bool LoopSplit::performLoopSplit(Loop* loop) {
    std::cout << "[LoopSplit] 尝试分裂循环..." << std::endl;

    // 找到条件分支块
    // BasicBlock* condBlock = findConditionalBlock(loop);
    // if (!condBlock) {
    //     std::cout << "[LoopSplit] 未找到合适的条件分支块" << std::endl;
    //     return false;
    // }

    // std::cout << "[LoopSplit] 找到条件分支块: " << condBlock->getName() << std::endl;

    // 检查条件分支是否适合分裂
    // if (!isLoopSplittable(loop, condBlock)) {
    //     std::cout << "[LoopSplit] 循环不适合分裂" << std::endl;
    //     return false;
    // }

    // 执行实际的循环分裂
    // if (splitLoopAtCondition(loop, condBlock)) {
    //     std::cout << "[LoopSplit] ✅ 循环分裂成功！" << std::endl;
    //     return true;
    // } else {
    //     std::cout << "[LoopSplit] ❌ 循环分裂失败" << std::endl;
    //     return false;
    // }
}

// 检查循环是否有条件分支
bool LoopSplit::hasConditionalBranch(const Loop* loop) {
    if (!loop || !loop->header) {
        return false;
    }

    // 遍历循环中的所有基本块，寻找条件分支
    for (auto* block : loop->getBlocks()) {
        if (!block || block->getInstructions().empty()) {
            continue;
        }

        // 检查最后一条指令是否是条件分支
        auto& instructions = block->getInstructions();
        auto* lastInst = instructions.back().get();

        if (lastInst && lastInst->getKind() == Value::kCondBr) {
            return true;
        }
    }

    return false;
}

} // namespace IRpass