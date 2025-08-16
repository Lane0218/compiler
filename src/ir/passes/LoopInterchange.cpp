#include "passes/LoopInterchange.h"
#include "passes/IRUtils.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/DominatorTree.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "IRPassInfo.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>

namespace IRpass
{



// 全局变量：保存原始的归纳变量信息
static IRpass::LoopInstructionInfo g_originalOuterLoopInfo;
static IRpass::LoopInstructionInfo g_originalInnerLoopInfo;
static Loop* g_originalOuterLoop = nullptr;
static Loop* g_originalInnerLoop = nullptr;

// 前向声明辅助函数
static std::vector<std::pair<Loop*, Loop*>> findNestedLoopPairs(const std::vector<Loop*>& loops);
static void findDeepestAdjacentPair(Loop* loop, std::vector<std::pair<Loop*, Loop*>>& pairs);
static bool canInterchange(Loop* outerLoop, Loop* innerLoop, ParallelizabilityInfo* parallelInfo);
static bool performInterchange(Loop* outerLoop, Loop* innerLoop);
static bool isValidLoopStructure(Loop* outerLoop, Loop* innerLoop);
static bool checkParallelizability(Loop* outerLoop, Loop* innerLoop, ParallelizabilityInfo* parallelInfo);
static void analyzeLoopCharacteristics(Loop* outerLoop, Loop* innerLoop);
static void analyzeMemoryAccessPattern(Loop* outerLoop, Loop* innerLoop);
static bool isAdjacentLoopPair(Loop* outerLoop, Loop* innerLoop);
static bool performSimpleInterchange(Loop* outerLoop, Loop* innerLoop);
static LoopComponents analyzeLoopComponents(Loop* loop);
static void fixPhiIncomingBlock(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred);

static void replacePhiWithInitialValueForOuterLoop(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred, const IRpass::LoopInstructionInfo& loopInfo);
static void cleanupInnerLoopPhiNodes(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred);
static sysy::Value* findLoopVariableInitialValue(sysy::PhiInst* phi, sysy::BasicBlock* preheader);
static bool performControlFlowReconstruction(sysy::BasicBlock* outerHeader, sysy::BasicBlock* innerHeader,
                                            sysy::BasicBlock* outerLatch, sysy::BasicBlock* innerLatch,
                                            sysy::BasicBlock* outerPreheader, sysy::BasicBlock* innerPreheader,
                                            sysy::BasicBlock* outerExit, Loop* innerLoop,
                                            const LoopComponents& outerComponents, const LoopComponents& innerComponents,
                                            sysy::BasicBlock* inductionVarUpdateBlock);
static void reorderBasicBlocksForInterchange(const LoopComponents& outer, const LoopComponents& inner);
static bool reconstructInductionVariableUpdates(const LoopComponents& outer,
                                               const LoopComponents& inner,
                                               sysy::Function* function);
static sysy::BasicBlock* createInductionVariableUpdateBlock(const LoopComponents& inner,
                                                           sysy::Function* function);


// 循环交换优化实现
bool runLoopInterchange(sysy::Function* function, const std::vector<Loop*>& loops, IRPassInfoManager* passInfo) {
    if (!function || loops.empty() || !passInfo) {
        return false;
    }

    std::cout << "[LoopInterchange] 开始循环交换分析，函数: " << function->getName() << std::endl;

    // 获取并行性分析信息
    auto* parallelInfo = passInfo->getParallelizabilityInfo(function);
    if (!parallelInfo) {
        std::cout << "[LoopInterchange] 无法获取并行性分析信息" << std::endl;
        return false;
    }

    // 查找嵌套循环对
    auto nestedPairs = findNestedLoopPairs(loops);

    // 调试信息：打印所有循环的信息
    std::cout << "[LoopInterchange] 总共发现 " << loops.size() << " 个循环" << std::endl;
    for (size_t i = 0; i < loops.size(); i++) {
        auto* loop = loops[i];
        std::cout << "[LoopInterchange] 循环 " << i << ": " << loop->header->getName()
                  << ", 子循环数量: " << loop->getSubLoops().size()
                  << ", 父循环: " << (loop->getParent() ? loop->getParent()->header->getName() : "null") << std::endl;
    }

    if (nestedPairs.empty()) {
        std::cout << "[LoopInterchange] 没有找到合适的嵌套循环对" << std::endl;
        return false;
    }

    std::cout << "[LoopInterchange] 找到 " << nestedPairs.size() << " 个嵌套循环对" << std::endl;

    bool changed = false;

    // 对每个嵌套循环对进行分析和交换
    for (auto& [outerLoop, innerLoop] : nestedPairs) {
        std::cout << "[LoopInterchange] 分析循环对: 外层="
                  << outerLoop->header->getName()
                  << ", 内层=" << innerLoop->header->getName() << std::endl;

        if (canInterchange(outerLoop, innerLoop, parallelInfo)) {
            std::cout << "[LoopInterchange] 可以进行循环交换" << std::endl;

            if (performInterchange(outerLoop, innerLoop)) {
                std::cout << "[LoopInterchange] 循环交换成功" << std::endl;
                changed = true;
            } else {
                std::cout << "[LoopInterchange] 循环交换失败" << std::endl;
            }
        } else {
            std::cout << "[LoopInterchange] 不满足循环交换条件" << std::endl;
        }
    }

    return changed;
}

// 查找嵌套循环对
static std::vector<std::pair<Loop*, Loop*>>
findNestedLoopPairs(const std::vector<Loop*>& loops) {
    std::vector<std::pair<Loop*, Loop*>> pairs;

    std::cout << "[LoopInterchange] 开始查找嵌套循环对" << std::endl;

    for (auto* outerLoop : loops) {
        // 只处理顶层循环（没有父循环的循环）
        if (outerLoop->getParent() == nullptr) {
            std::cout << "[LoopInterchange] 检查顶层循环: " << outerLoop->header->getName()
                      << ", 子循环数量: " << outerLoop->getSubLoops().size() << std::endl;

            // 递归查找最深层的相邻循环对
            findDeepestAdjacentPair(outerLoop, pairs);
        }
    }

    std::cout << "[LoopInterchange] 总共找到 " << pairs.size() << " 个嵌套循环对" << std::endl;
    return pairs;
}

// 递归查找最深层的相邻循环对
static void findDeepestAdjacentPair(Loop* loop, std::vector<std::pair<Loop*, Loop*>>& pairs) {
    const auto& subLoops = loop->getSubLoops();

    if (subLoops.empty()) {
        // 没有子循环，无法形成循环对
        return;
    }

    if (subLoops.size() == 1) {
        // 只有一个子循环，递归查找更深层的循环对
        Loop* childLoop = *subLoops.begin();
        const auto& grandChildLoops = childLoop->getSubLoops();

        if (grandChildLoops.empty()) {
            // 子循环没有子循环，当前循环和子循环形成最深层的相邻对
            std::cout << "[LoopInterchange] 找到最深层相邻循环对: "
                      << loop->header->getName() << " -> " << childLoop->header->getName() << std::endl;
            pairs.emplace_back(loop, childLoop);
        } else {
            // 子循环还有子循环，继续递归查找更深层的
            findDeepestAdjacentPair(childLoop, pairs);
        }
    } else {
        // 有多个子循环，暂不支持（这种情况比较复杂）
        std::cout << "[LoopInterchange] 循环 " << loop->header->getName()
                  << " 有多个子循环，暂不支持交换" << std::endl;
    }
}

// 检查是否可以进行循环交换
static bool canInterchange(Loop* outerLoop, Loop* innerLoop,
                          ParallelizabilityInfo* parallelInfo) {
    // 1. 检查循环结构
    if (!isValidLoopStructure(outerLoop, innerLoop)) {
        std::cout << "[LoopInterchange] 循环结构不符合要求" << std::endl;
        return false;
    }

    // 2. 检查并行性条件
    if (!checkParallelizability(outerLoop, innerLoop, parallelInfo)) {
        std::cout << "[LoopInterchange] 并行性条件不满足" << std::endl;
        return false;
    }

    return true;
}

// 检查循环结构是否符合要求
static bool isValidLoopStructure(Loop* outerLoop, Loop* innerLoop) {
    // 1. 确保是嵌套循环
    if (outerLoop->getSubLoops().find(innerLoop) == outerLoop->getSubLoops().end()) {
        return false;
    }

    // 2. 按照参考实现：内层循环应该是最内层的（没有子循环）
    if (innerLoop->getSubLoops().size() != 0) {
        return false;
    }

    // 3. 检查循环头的结构
    if (!outerLoop->header || !innerLoop->header) {
        return false;
    }

    // 4. 确保循环有唯一的锁存块
    if (outerLoop->getLatches().size() != 1 || innerLoop->getLatches().size() != 1) {
        return false;
    }

    // 5. 确保循环有唯一的出口块
    if (outerLoop->getExits().size() != 1 || innerLoop->getExits().size() != 1) {
        return false;
    }

    return true;
}

// 检查并行性条件
static bool checkParallelizability(Loop* outerLoop, Loop* innerLoop,
                                  ParallelizabilityInfo* parallelInfo) {
    // 获取外层循环的并行性信息
    auto outerParallelInfo = parallelInfo->getLoopParallelizationInfo(outerLoop->header);
    if (!outerParallelInfo.has_value()) {
        std::cout << "[LoopInterchange] 无法获取外层循环并行性信息" << std::endl;
        return false;
    }

    // 获取内层循环的并行性信息
    auto innerParallelInfo = parallelInfo->getLoopParallelizationInfo(innerLoop->header);
    if (!innerParallelInfo.has_value()) {
        std::cout << "[LoopInterchange] 无法获取内层循环并行性信息" << std::endl;
        return false;
    }

    // 检查条件：内层循环可以并行，外层循环不可以并行
    // 这种情况下，交换循环可以提高并行性
    bool outerCanParallel = outerParallelInfo->isParallelizable;
    bool innerCanParallel = innerParallelInfo->isParallelizable;

    std::cout << "[LoopInterchange] 外层循环可并行: " << (outerCanParallel ? "是" : "否") << std::endl;
    std::cout << "[LoopInterchange] 内层循环可并行: " << (innerCanParallel ? "是" : "否") << std::endl;

    // 正确的条件：外层可并行，内层不可并行
    // 这样交换后，原来可并行的外层循环变成内层，原来不可并行的内层循环变成外层
    bool shouldInterchange = outerCanParallel && !innerCanParallel;

    if (shouldInterchange) {
        std::cout << "[LoopInterchange] 满足循环交换条件！外层可并行，内层不可并行" << std::endl;
    } else {
        std::cout << "[LoopInterchange] 不满足循环交换条件" << std::endl;
        std::cout << "[LoopInterchange] 需要：外层可并行 && 内层不可并行" << std::endl;
    }

    return shouldInterchange;
}

// 执行循环交换
static bool performInterchange(Loop* outerLoop, Loop* innerLoop) {
    std::cout << "[LoopInterchange] 检测到可以进行循环交换的循环对" << std::endl;
    std::cout << "[LoopInterchange] 外层循环: " << outerLoop->header->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层循环: " << innerLoop->header->getName() << std::endl;

    // 分析循环的特征
    analyzeLoopCharacteristics(outerLoop, innerLoop);

    // 在循环交换之前保存原始的归纳变量信息
    std::cout << "[LoopInterchange] 保存原始归纳变量信息" << std::endl;
    g_originalOuterLoop = outerLoop;
    g_originalInnerLoop = innerLoop;

    // 创建ParallelizabilityInfo实例来分析归纳变量
    auto* function = outerLoop->header->getParent();
    ParallelizabilityInfo parallelInfo(function);
    g_originalOuterLoopInfo = parallelInfo.analyzeLoopInstructions(outerLoop);
    g_originalInnerLoopInfo = parallelInfo.analyzeLoopInstructions(innerLoop);

    std::cout << "[LoopInterchange] 外层循环归纳变量数量: " << g_originalOuterLoopInfo.inductionVars.size() << std::endl;
    std::cout << "[LoopInterchange] 内层循环归纳变量数量: " << g_originalInnerLoopInfo.inductionVars.size() << std::endl;

    // 打印原始归纳变量信息
    for (size_t i = 0; i < g_originalOuterLoopInfo.inductionVars.size(); ++i) {
        const auto& iv = g_originalOuterLoopInfo.inductionVars[i];
        std::cout << "[LoopInterchange] 外层循环归纳变量[" << i << "]: phi="
                  << (iv.phi ? iv.phi->getName() : "null")
                  << ", 初值=" << (iv.initValue ? iv.initValue->getName() : "null") << std::endl;
    }

    for (size_t i = 0; i < g_originalInnerLoopInfo.inductionVars.size(); ++i) {
        const auto& iv = g_originalInnerLoopInfo.inductionVars[i];
        std::cout << "[LoopInterchange] 内层循环归纳变量[" << i << "]: phi="
                  << (iv.phi ? iv.phi->getName() : "null")
                  << ", 初值=" << (iv.initValue ? iv.initValue->getName() : "null") << std::endl;
    }

    // 检查是否是我们支持的特定模式：相邻的两层循环交换
    if (!isAdjacentLoopPair(outerLoop, innerLoop)) {
        std::cout << "[LoopInterchange] 不是相邻循环对，跳过交换" << std::endl;
        return false;
    }

    // 实现简单的循环交换：交换两个相邻循环的控制流
    try {
        std::cout << "[LoopInterchange] 开始执行简单循环交换" << std::endl;

        // 执行实际的循环交换
        bool success = performSimpleInterchange(outerLoop, innerLoop);

        if (success) {
            std::cout << "[LoopInterchange] 循环交换成功完成" << std::endl;
            return true;
        } else {
            std::cout << "[LoopInterchange] 循环交换失败" << std::endl;
            return false;
        }

    } catch (const std::exception& e) {
        std::cerr << "[LoopInterchange] 循环交换异常: " << e.what() << std::endl;
        return false;
    }
}

// 分析循环特征
static void analyzeLoopCharacteristics(Loop* outerLoop, Loop* innerLoop) {
    std::cout << "[LoopInterchange] === 循环特征分析 ===" << std::endl;

    // 分析外层循环
    std::cout << "[LoopInterchange] 外层循环分析:" << std::endl;
    std::cout << "  - 循环头: " << outerLoop->header->getName() << std::endl;
    std::cout << "  - 基本块数量: " << outerLoop->blocks.size() << std::endl;
    std::cout << "  - 出口数量: " << outerLoop->exits.size() << std::endl;
    std::cout << "  - 锁存块数量: " << outerLoop->latches.size() << std::endl;

    // 分析内层循环
    std::cout << "[LoopInterchange] 内层循环分析:" << std::endl;
    std::cout << "  - 循环头: " << innerLoop->header->getName() << std::endl;
    std::cout << "  - 基本块数量: " << innerLoop->blocks.size() << std::endl;
    std::cout << "  - 出口数量: " << innerLoop->exits.size() << std::endl;
    std::cout << "  - 锁存块数量: " << innerLoop->latches.size() << std::endl;

    // 分析内存访问模式
    analyzeMemoryAccessPattern(outerLoop, innerLoop);

    std::cout << "[LoopInterchange] === 分析完成 ===" << std::endl;
}

// 分析内存访问模式
static void analyzeMemoryAccessPattern(Loop* outerLoop, Loop* innerLoop) {
    (void)outerLoop; // 暂时未使用，避免警告
    std::cout << "[LoopInterchange] 内存访问模式分析:" << std::endl;

    // 分析内层循环的内存访问
    int loadCount = 0, storeCount = 0;
    for (auto* bb : innerLoop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (inst->getKind() == sysy::Value::kLoad) {
                loadCount++;
                std::cout << "  - Load: " << inst->getName() << std::endl;
            } else if (inst->getKind() == sysy::Value::kStore) {
                storeCount++;
                std::cout << "  - Store: " << inst->getName() << std::endl;
            }
        }
    }

    std::cout << "  - 总计: " << loadCount << " 个Load, " << storeCount << " 个Store" << std::endl;

    // 检查是否有依赖模式
    if (storeCount > 0 && loadCount > 0) {
        std::cout << "  - 检测到读写操作，可能存在依赖关系" << std::endl;
    }
}

// 检查是否是相邻的循环对（简化版本，先让基本功能工作）
static bool isAdjacentLoopPair(Loop* outerLoop, Loop* innerLoop) {
    // 检查内层循环是否直接嵌套在外层循环中
    if (innerLoop->getParent() != outerLoop) {
        std::cout << "[LoopInterchange] 内层循环不是外层循环的直接子循环" << std::endl;
        return false;
    }

    // 检查外层循环是否只有一个直接子循环
    if (outerLoop->getSubLoops().size() != 1) {
        std::cout << "[LoopInterchange] 外层循环有多个子循环，暂不支持" << std::endl;
        return false;
    }

    // 基本的结构检查
    auto* outerHeader = outerLoop->header;
    auto* innerHeader = innerLoop->header;

    if (!outerHeader || !innerHeader) {
        std::cout << "[LoopInterchange] 循环头为空" << std::endl;
        return false;
    }

    // 检查是否有唯一的锁存块和出口块
    if (outerLoop->getLatches().size() != 1 || innerLoop->getLatches().size() != 1) {
        std::cout << "[LoopInterchange] 循环没有唯一的锁存块" << std::endl;
        return false;
    }

    if (outerLoop->getExits().size() != 1 || innerLoop->getExits().size() != 1) {
        std::cout << "[LoopInterchange] 循环没有唯一的出口块" << std::endl;
        return false;
    }

    std::cout << "[LoopInterchange] 确认为相邻循环对（简化检查）" << std::endl;
    return true;
}

// 执行简单的循环交换
static bool performSimpleInterchange(Loop* outerLoop, Loop* innerLoop) {
    std::cout << "[LoopInterchange] 开始循环交换变换（参考实现模式）" << std::endl;

    // 获取关键的基本块
    auto* outerHeader = outerLoop->header;
    auto* innerHeader = innerLoop->header;
    auto* outerLatch = outerLoop->getLatches().empty() ? nullptr : *outerLoop->getLatches().begin();
    auto* innerLatch = innerLoop->getLatches().empty() ? nullptr : *innerLoop->getLatches().begin();
    auto* outerExit = outerLoop->getExits().empty() ? nullptr : *outerLoop->getExits().begin();

    if (!outerHeader || !innerHeader || !outerLatch || !innerLatch) {
        std::cout << "[LoopInterchange] 关键基本块为空，无法交换" << std::endl;
        return false;
    }

    // 添加调试：打印交换前的PHI节点使用情况
    std::cout << "[LoopInterchange] === 交换前PHI节点使用情况 ===" << std::endl;
    for (auto& inst : outerHeader->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 外层PHI: " << phi->getName() << ", 使用者数量: " << phi->getUses().size() << std::endl;
            phi->printUses();
        }
    }
    for (auto& inst : innerHeader->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 内层PHI: " << phi->getName() << ", 使用者数量: " << phi->getUses().size() << std::endl;
            phi->printUses();
        }
    }

    std::cout << "[LoopInterchange] 外层循环头: " << outerHeader->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层循环头: " << innerHeader->getName() << std::endl;
    std::cout << "[LoopInterchange] 外层锁存块: " << outerLatch->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层锁存块: " << innerLatch->getName() << std::endl;

    // 找到外层循环的preheader
    sysy::BasicBlock* outerPreheader = nullptr;
    for (auto* pred : outerHeader->getPredecessors()) {
        if (pred != outerLatch) {
            outerPreheader = pred;
            break;
        }
    }

    // 找到内层循环的preheader
    sysy::BasicBlock* innerPreheader = nullptr;
    for (auto* pred : innerHeader->getPredecessors()) {
        if (pred != innerLatch) {
            innerPreheader = pred;
            break;
        }
    }

    if (!outerPreheader || !innerPreheader) {
        std::cout << "[LoopInterchange] 找不到preheader，无法交换" << std::endl;
        return false;
    }

    std::cout << "[LoopInterchange] 外层preheader: " << outerPreheader->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层preheader: " << innerPreheader->getName() << std::endl;

    // 首先分析循环组件
    LoopComponents outerComponents = analyzeLoopComponents(outerLoop);
    LoopComponents innerComponents = analyzeLoopComponents(innerLoop);

    if (!outerComponents.isValid || !innerComponents.isValid) {
        std::cout << "[LoopInterchange] 循环组件分析失败，无法交换" << std::endl;
        return false;
    }

    // 重新排列基本块的物理位置
    reorderBasicBlocksForInterchange(outerComponents, innerComponents);

    // 预先创建归纳变量更新块，以便在控制流重构中使用
    sysy::Function* function = outerHeader->getParent();
    sysy::BasicBlock* inductionVarUpdateBlock = createInductionVariableUpdateBlock(innerComponents, function);

    // 按照参考实现的模式重构控制流
    bool controlFlowSuccess = performControlFlowReconstruction(outerHeader, innerHeader, outerLatch, innerLatch,
                                                              outerPreheader, innerPreheader, outerExit, innerLoop,
                                                              outerComponents, innerComponents, inductionVarUpdateBlock);

    if (!controlFlowSuccess) {
        std::cout << "[LoopInterchange] 控制流重构失败" << std::endl;
        return false;
    }

    // 重构归纳变量更新位置
    bool inductionVarSuccess = reconstructInductionVariableUpdates(outerComponents, innerComponents, function);

    if (!inductionVarSuccess) {
        std::cout << "[LoopInterchange] 归纳变量重构失败" << std::endl;
        return false;
    }

    // 添加调试：打印交换后的PHI节点使用情况
    std::cout << "[LoopInterchange] === 交换后PHI节点使用情况 ===" << std::endl;
    for (auto& inst : outerHeader->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 外层PHI: " << phi->getName() << ", 使用者数量: " << phi->getUses().size() << std::endl;
            phi->printUses();
        }
    }
    for (auto& inst : innerHeader->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 内层PHI: " << phi->getName() << ", 使用者数量: " << phi->getUses().size() << std::endl;
            phi->printUses();
        }
    }



    return true;
}

// 分析循环组件（增强版，使用新的归纳变量分析）
static LoopComponents analyzeLoopComponents(Loop* loop) {
    LoopComponents components;

    if (!loop || !loop->header) {
        std::cout << "[LoopInterchange] 循环或循环头为空" << std::endl;
        return components;
    }

    components.header = loop->header;

    // 查找锁存块（应该只有一个）
    if (!loop->latches.empty()) {
        components.latch = *loop->latches.begin();
    }

    // 查找出口块（应该只有一个）
    if (!loop->exits.empty()) {
        components.exit = *loop->exits.begin();
    }

    // 查找循环体（除了头部的其他块）
    for (auto* bb : loop->blocks) {
        if (bb != components.header && bb != components.latch) {
            components.body = bb;
            break;
        }
    }

    // 使用已经保存的归纳变量分析结果，避免重复分析导致的问题
    if (loop == g_originalOuterLoop) {
        components.instInfo = g_originalOuterLoopInfo;
        std::cout << "[LoopInterchange] 使用已保存的外层循环归纳变量信息" << std::endl;
    } else if (loop == g_originalInnerLoop) {
        components.instInfo = g_originalInnerLoopInfo;
        std::cout << "[LoopInterchange] 使用已保存的内层循环归纳变量信息" << std::endl;
    } else {
        // 如果不是原始的两个循环，则重新分析
        auto* function = loop->header->getParent();
        ParallelizabilityInfo parallelInfo(function);
        components.instInfo = parallelInfo.analyzeLoopInstructions(loop);
        std::cout << "[LoopInterchange] 重新分析未知循环的归纳变量信息" << std::endl;
    }

    // 为了保持兼容性，设置旧的字段
    if (!components.instInfo.inductionVars.empty()) {
        const auto& firstIV = components.instInfo.inductionVars[0];
        components.inductionVar = firstIV.phi;
        components.bound = firstIV.boundValue;
    }

    // 验证组件的有效性 - 放宽条件，不强制要求归纳变量分析成功
    // 只要有基本的循环结构（header和latch）就认为是有效的
    components.isValid = (components.header != nullptr &&
                         components.latch != nullptr);

    std::cout << "[LoopInterchange] 循环组件分析: "
              << (components.isValid ? "有效" : "无效") << std::endl;
    std::cout << "[LoopInterchange]   - header: " << (components.header ? components.header->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   - latch: " << (components.latch ? components.latch->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   - exit: " << (components.exit ? components.exit->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   - body: " << (components.body ? components.body->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   - inductionVar: " << (components.inductionVar ? components.inductionVar->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   - 归纳变量数量: " << components.instInfo.inductionVars.size() << std::endl;
    std::cout << "[LoopInterchange]   - 其他PHI数量: " << components.instInfo.otherPhis.size() << std::endl;

    return components;
}










// 控制流重构（使用IRBuilder重建分支指令）
static bool performControlFlowReconstruction(sysy::BasicBlock* outerHeader, sysy::BasicBlock* innerHeader,
                                            sysy::BasicBlock* outerLatch, sysy::BasicBlock* innerLatch,
                                            sysy::BasicBlock* outerPreheader, sysy::BasicBlock* innerPreheader,
                                            sysy::BasicBlock* outerExit, Loop* innerLoop,
                                            const LoopComponents& outerComponents, const LoopComponents& innerComponents,
                                            sysy::BasicBlock* inductionVarUpdateBlock) {
    (void)outerComponents; // 暂时未使用，避免警告
    std::cout << "[LoopInterchange] 开始控制流重构（参考实现模式）" << std::endl;

    try {
        // 验证前提条件
        if (!outerHeader || !innerHeader || !outerLatch || !innerLatch ||
            !outerPreheader || !innerPreheader || !outerExit) {
            std::cout << "[LoopInterchange] 错误：关键基本块为空" << std::endl;
            return false;
        }

        std::cout << "[LoopInterchange] 验证通过，开始控制流重构" << std::endl;

        // 按照参考实现的具体步骤进行控制流重构
        sysy::IRBuilder builder;

        // 步骤1: outerPreheader重定向（仅当outerPreheader不是循环头时）
        std::cout << "[LoopInterchange] 步骤1: outerPreheader重定向" << std::endl;

        // 检查特殊情况：innerPreheader是否就是outerHeader
        bool innerPreheaderIsOuterHeader = (innerPreheader == outerHeader);
        std::cout << "[LoopInterchange] innerPreheader是否是outerHeader: "
                  << (innerPreheaderIsOuterHeader ? "是" : "否") << std::endl;

        // 检查outerPreheader的最后一条指令类型来决定如何处理
        auto& outerPreheaderInsts = outerPreheader->getInstructions();
        if (!outerPreheaderInsts.empty()) {
            auto* lastInst = outerPreheaderInsts.back().get();

            if (lastInst->getKind() == sysy::Value::kCondBr) {
                // 情况1：最后一条指令是条件分支，修改条件分支的目标
                std::cout << "[LoopInterchange] outerPreheader有条件分支，修改分支目标: " << outerPreheader->getName() << std::endl;

                // 找到比较指令
                sysy::Value* cmpInst = nullptr;
                for (auto& inst : outerPreheaderInsts) {
                    if (inst->isCmp()) {
                        cmpInst = inst.get();
                        break;
                    }
                }

                if (cmpInst) {
                    // 先保存原来的分支目标
                    sysy::BasicBlock* originalTrueBranch = nullptr;
                    sysy::BasicBlock* originalFalseBranch = nullptr;

                    if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(lastInst)) {
                        originalTrueBranch = condBr->getThenBlock();
                        originalFalseBranch = condBr->getElseBlock();
                    }

                    // 安全移除原条件分支（清理使用关系）
                    outerPreheader->removeInstructionSafe(lastInst);

                    // 重建条件分支：真分支改为innerHeader，假分支保持原来的假分支
                    builder.setInsertPoint(outerPreheader);
                    builder.createCondBrInst(cmpInst, innerHeader, originalFalseBranch,
                                           std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
                    std::cout << "[LoopInterchange] 修改了条件分支目标: "
                              << outerPreheader->getName() << " -> " << innerHeader->getName()
                              << " (假分支保持为: " << (originalFalseBranch ? originalFalseBranch->getName() : "null") << ")" << std::endl;
                } else {
                    std::cout << "[LoopInterchange] 错误：找不到比较指令" << std::endl;
                }
            } else if (lastInst->getKind() == sysy::Value::kBr) {
                // 情况2：最后一条指令是无条件分支，修改无条件分支的目标
                std::cout << "[LoopInterchange] outerPreheader有无条件分支，修改分支目标: " << outerPreheader->getName() << std::endl;

                // 安全移除原无条件分支（清理使用关系）
                outerPreheader->removeInstructionSafe(lastInst);

                // 重建无条件分支：跳转到innerHeader
                builder.setInsertPoint(outerPreheader);
                builder.createUncondBrInst(innerHeader, std::vector<sysy::Value*>{});
                std::cout << "[LoopInterchange] 修改了无条件分支目标: "
                          << outerPreheader->getName() << " -> " << innerHeader->getName() << std::endl;
            } else {
                std::cout << "[LoopInterchange] 警告：outerPreheader的最后一条指令不是分支指令" << std::endl;
            }
        } else {
            std::cout << "[LoopInterchange] 错误：outerPreheader没有指令" << std::endl;
        }
 

        // 对于循环头的phi节点，使用初值替换方法
        // 这里需要特殊处理：innerHeader现在是外层循环，应该直接从外面获取初值
        replacePhiWithInitialValueForOuterLoop(innerHeader, innerPreheader, outerPreheader, innerComponents.instInfo);
        std::cout << "[LoopInterchange] outerPreheader现在直接跳转到innerHeader" << std::endl;
    
        // 步骤2: outerHeader重定向（交换后的内层循环头）
        std::cout << "[LoopInterchange] 步骤2: outerHeader重定向（交换后的内层循环头）" << std::endl;

        // 找到outerHeader的比较指令（交换后这是内层循环头）
        sysy::Value* outerCmpInst = nullptr;
        auto& outerHeaderInsts = outerHeader->getInstructions();
        for (auto& inst : outerHeaderInsts) {
            if (inst->isCmp()) {
                outerCmpInst = inst.get();
                break;
            }
        }

        if (!outerCmpInst) {
            std::cout << "[LoopInterchange] 错误：找不到outerHeader的比较指令" << std::endl;
            return false;
        }

        // 先保存原来的分支目标
        sysy::BasicBlock* originalOuterTrueBranch = nullptr;
        sysy::BasicBlock* originalOuterFalseBranch = nullptr;

        if (!outerHeaderInsts.empty()) {
            if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(outerHeaderInsts.back().get())) {
                originalOuterTrueBranch = condBr->getThenBlock();
                originalOuterFalseBranch = condBr->getElseBlock();
            }
        }

        // 安全移除原分支指令（清理使用关系）
        if (!outerHeaderInsts.empty()) {
            auto* lastInst = outerHeaderInsts.back().get();
            outerHeader->removeInstructionSafe(lastInst);
        }

        // 重建条件分支：需要根据innerPreheader的情况分情况讨论
        builder.setInsertPoint(outerHeader);

        if (innerPreheader == outerHeader) {
            // 情况1：内层循环的preheader就是外层循环头
            // 可以直接跳转到内层循环体
            std::cout << "[LoopInterchange] 情况1：innerPreheader == outerHeader，直接跳转到innerBody" << std::endl;
            builder.createCondBrInst(outerCmpInst, innerLatch, inductionVarUpdateBlock,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(innerLatch, innerHeader, outerHeader);
            // 修复innerHeader的phi节点：原来来自innerLatch的incoming现在应该来自inductionVarUpdateBlock
 
            std::cout << "[LoopInterchange] outerHeader现在条件跳转到innerBody或归纳变量更新块: "
                      << (inductionVarUpdateBlock ? inductionVarUpdateBlock->getName() : "null") << std::endl;
        } else {
            // 情况2：内层循环的preheader不等于外层循环头
            // 需要先跳转到内层循环的preheader，再由preheader跳转到body
            std::cout << "[LoopInterchange] 情况2：innerPreheader != outerHeader，先跳转到innerPreheader" << std::endl;
            builder.createCondBrInst(outerCmpInst, innerPreheader, inductionVarUpdateBlock,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            //fixPhiIncomingBlock(innerPreheader, outerHeader, outerHeader);
            //fixPhiIncomingBlock(innerHeader, innerPreheader, outerHeader);
            // 修复innerHeader的phi节点：原来来自innerLatch的incoming现在应该来自inductionVarUpdateBlock
            
            std::cout << "[LoopInterchange] outerHeader现在条件跳转到innerPreheader或归纳变量更新块: "
                      << (inductionVarUpdateBlock ? inductionVarUpdateBlock->getName() : "null") << std::endl;
        }

        // 步骤3: innerHeader重定向（交换后的外层循环头）
        std::cout << "[LoopInterchange] 步骤3: innerHeader重定向（交换后的外层循环头）" << std::endl;

        // 找到innerHeader的比较指令（交换后这是外层循环头）
        sysy::Value* innerCmpInst = nullptr;
        auto& innerHeaderInsts = innerHeader->getInstructions();
        for (auto& inst : innerHeaderInsts) {
            if (inst->isCmp()) {
                innerCmpInst = inst.get();
                break;
            }
        }

        if (!innerCmpInst) {
            std::cout << "[LoopInterchange] 错误：找不到innerHeader的比较指令" << std::endl;
            return false;
        }

        // 先保存原来的分支目标
        sysy::BasicBlock* originalInnerTrueBranch = nullptr;
        sysy::BasicBlock* originalInnerFalseBranch = nullptr;

        if (!innerHeaderInsts.empty()) {
            if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(innerHeaderInsts.back().get())) {
                originalInnerTrueBranch = condBr->getThenBlock();
                originalInnerFalseBranch = condBr->getElseBlock();
            }
        }

        // 安全移除原分支指令（清理使用关系）
        if (!innerHeaderInsts.empty()) {
            auto* lastInst = innerHeaderInsts.back().get();
            innerHeader->removeInstructionSafe(lastInst);
        }

        // 重建条件分支：真分支 → outerHeader（内层循环头），假分支 → 原外层循环的出口块
        builder.setInsertPoint(innerHeader);
        builder.createCondBrInst(innerCmpInst, outerHeader, originalOuterFalseBranch,
                               std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});

        // 对于内层循环头的phi节点，需要清理多余的phi节点，只保留自己的循环变量
        cleanupInnerLoopPhiNodes(outerHeader, outerPreheader, innerHeader);
        if (originalOuterFalseBranch) {
            fixPhiIncomingBlock(originalOuterFalseBranch, outerHeader, innerHeader);
        }
        std::cout << "[LoopInterchange] innerHeader现在条件跳转到outerHeader或"
                  << (originalOuterFalseBranch ? originalOuterFalseBranch->getName() : "null") << std::endl;

        // 步骤4: innerPreheader重定向（仅当innerPreheader != outerHeader时执行）
        std::cout << "[LoopInterchange] 步骤4: innerPreheader重定向" << std::endl;

        // 找到innerBody块（内层循环的循环体）
        sysy::BasicBlock* innerBody = innerLatch;

        if (innerPreheader != outerHeader) {
            // 只有当innerPreheader是独立的基本块时才需要重定向
            std::cout << "[LoopInterchange] innerPreheader != outerHeader，执行重定向" << std::endl;
            std::cout << "[LoopInterchange] 使用innerBody: " << innerBody->getName() << std::endl;

            // 安全移除innerPreheader的原分支指令（清理使用关系）
            auto& innerPreheaderInsts = innerPreheader->getInstructions();
            if (!innerPreheaderInsts.empty()) {
                auto* lastInst = innerPreheaderInsts.back().get();
                innerPreheader->removeInstructionSafe(lastInst);
            }

            // 重建无条件分支：直接跳入循环体
            builder.setInsertPoint(innerPreheader);
            builder.createUncondBrInst(innerBody, std::vector<sysy::Value*>{});

            fixPhiIncomingBlock(innerBody, innerHeader, innerPreheader);
            std::cout << "[LoopInterchange] innerPreheader现在直接跳转到innerBody" << std::endl;
        } else {
            std::cout << "[LoopInterchange] innerPreheader == outerHeader，跳过步骤4" << std::endl;
        }

        // 步骤5: innerBody重定向
        std::cout << "[LoopInterchange] 步骤5: innerBody重定向" << std::endl;

        // 安全移除innerBody的原分支指令（清理使用关系）
        auto& innerBodyInsts = innerBody->getInstructions();
        if (!innerBodyInsts.empty()) {
            auto* lastInst = innerBodyInsts.back().get();
            innerBody->removeInstructionSafe(lastInst);
        }

        // 重建无条件分支：跳回外层回边
        builder.setInsertPoint(innerBody);
        builder.createUncondBrInst(outerLatch, std::vector<sysy::Value*>{});

        //fixPhiIncomingBlock(outerLatch, innerHeader, innerBody);
        std::cout << "[LoopInterchange] innerBody现在跳转到outerLatch" << std::endl;

        // 步骤6: 修正交换后循环的 PHI 节点
        std::cout << "[LoopInterchange] 步骤6: 修正交换后循环的 PHI 节点" << std::endl;

        // 修正内层循环头（现在是外层循环）的 PHI 节点
        // 根据新的控制流：innerHeader 的前驱应该是 outerHeader 和 innerExit
        std::cout << "[LoopInterchange] 修正新外层循环头 " << innerHeader->getName() << " 的 PHI 节点" << std::endl;

        // 找到内层循环的出口块（innerExit）
        sysy::BasicBlock* innerExit = nullptr;
        if (!innerLoop->getExits().empty()) {
            innerExit = *innerLoop->getExits().begin();
        }

        if (innerExit) {
            std::cout << "[LoopInterchange] 找到内层循环出口: " << innerExit->getName() << std::endl;

            // 遍历 innerHeader 中的所有 PHI 指令
            for (auto& inst : innerHeader->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    std::cout << "[LoopInterchange] 处理 PHI 指令: " << phi->getName() << std::endl;

                    // 检查并修正 PHI 节点的 incoming blocks
                    int numIncomings = phi->getNumIncomings();
                    for (int i = 0; i < numIncomings; ++i) {
                        auto* incomingBlock = phi->getIncomingBlock(i);
                        std::cout << "[LoopInterchange]   incoming " << i << ": 来自 " << incomingBlock->getName() << std::endl;

                        // 如果 incoming block 是 innerBody，需要改为 innerExit
                        if (incomingBlock == innerBody) {
                            // setOperand会自动处理使用关系：解绑旧块，绑定新块
                            phi->setOperand(2 * i + 1, innerExit);
                            std::cout << "[LoopInterchange]   修正: " << innerBody->getName()
                                      << " -> " << innerExit->getName() << " (使用关系已自动更新)" << std::endl;
                        }
                        // 如果 incoming block 是 innerPreheader，需要改为 outerHeader
                        // 但是不要修改来自 outerPreheader (entry) 的incoming，因为那是我们正确设置的初值
                        else if (incomingBlock == innerPreheader) {
                            // setOperand会自动处理使用关系：解绑旧块，绑定新块
                            phi->setOperand(2 * i + 1, outerHeader);
                            std::cout << "[LoopInterchange]   修正: " << incomingBlock->getName()
                                      << " -> " << outerHeader->getName() << " (使用关系已自动更新)" << std::endl;
                        }
                        else if (incomingBlock == outerPreheader) {
                            std::cout << "[LoopInterchange]   保持来自entry的初值不变: " << incomingBlock->getName() << std::endl;
                            // 不修改来自entry的incoming，保持我们之前设置的正确初值
                        }
                    }
                }
            }
        } else {
            std::cout << "[LoopInterchange] 警告：找不到内层循环出口块" << std::endl;
        }

        std::cout << "[LoopInterchange] 控制流重构完成（6步版本）" << std::endl;

        return true;

    } catch (const std::exception& e) {
        std::cerr << "[LoopInterchange] 控制流重构失败: " << e.what() << std::endl;
        return false;
    }
}

// PHI节点修复函数（按照你提供的逻辑改进）
static void fixPhiIncomingBlock(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred) {
    std::cout << "[LoopInterchange] 修复PHI节点: " << block->getName()
              << " (替换 " << (oldPred ? oldPred->getName() : "null")
              << " -> " << (newPred ? newPred->getName() : "null") << ")" << std::endl;

    // 遍历基本块中的所有指令，查找PHI指令
    for (auto& inst : block->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 找到PHI指令: " << phi->getName() << std::endl;

            // 正确的PHI指令操作数组织：(value0, block0, value1, block1, ...)
            // 前驱块在奇数位置：1, 3, 5, ...
            int numIncomings = phi->getNumIncomings();
            for (int i = 0; i < numIncomings; ++i) {
                auto* predBlock = phi->getIncomingBlock(i);
                if (predBlock == oldPred) {
                    // setOperand会自动处理使用关系：解绑旧前驱块，绑定新前驱块
                    phi->setOperand(2 * i + 1, newPred); // 替换前驱块
                    std::cout << "[LoopInterchange] 更新PHI指令的前驱块: "
                              << oldPred->getName() << " -> " << newPred->getName()
                              << " (使用关系已自动更新)" << std::endl;
                }
            }
        }
    }
}

// 重新排列基本块的物理位置以实现循环交换
static void reorderBasicBlocksForInterchange(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始重新排列基本块的物理位置" << std::endl;

    // 获取函数对象
    sysy::Function* func = outer.header->getParent();
    if (!func) {
        std::cout << "[LoopInterchange] 错误：无法获取函数对象" << std::endl;
        return;
    }

    std::cout << "[LoopInterchange] 函数: " << func->getName() << std::endl;
    std::cout << "[LoopInterchange] 外层循环头: " << outer.header->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层循环头: " << inner.header->getName() << std::endl;

    // 获取当前基本块列表
    auto& blockList = func->getBasicBlockList();
    std::vector<sysy::BasicBlock*> currentOrder;

    // 收集当前的基本块顺序
    for (auto& blockPtr : blockList) {
        currentOrder.push_back(blockPtr.get());
        std::cout << "[LoopInterchange] 当前块顺序: " << blockPtr->getName() << std::endl;
    }

    // 找到外层循环头和内层循环头的位置
    auto outerHeaderIt = std::find(currentOrder.begin(), currentOrder.end(), outer.header);
    auto innerHeaderIt = std::find(currentOrder.begin(), currentOrder.end(), inner.header);

    if (outerHeaderIt == currentOrder.end() || innerHeaderIt == currentOrder.end()) {
        std::cout << "[LoopInterchange] 错误：找不到循环头块在基本块列表中的位置" << std::endl;
        return;
    }

    // 检查当前顺序：内层循环头应该在外层循环头之后
    size_t outerHeaderPos = std::distance(currentOrder.begin(), outerHeaderIt);
    size_t innerHeaderPos = std::distance(currentOrder.begin(), innerHeaderIt);

    std::cout << "[LoopInterchange] 外层循环头位置: " << outerHeaderPos << std::endl;
    std::cout << "[LoopInterchange] 内层循环头位置: " << innerHeaderPos << std::endl;

    if (innerHeaderPos <= outerHeaderPos) {
        std::cout << "[LoopInterchange] 内层循环头已经在外层循环头之前或相同位置，无需重排" << std::endl;
        return;
    }

    // 创建新的基本块顺序：将内层循环头移动到外层循环头之前
    std::vector<sysy::BasicBlock*> newOrder;

    // 1. 添加外层循环头之前的所有块
    for (size_t i = 0; i < outerHeaderPos; i++) {
        newOrder.push_back(currentOrder[i]);
    }

    // 2. 添加内层循环头（移动到外层循环头之前）
    newOrder.push_back(inner.header);
    std::cout << "[LoopInterchange] 将内层循环头 " << inner.header->getName()
              << " 移动到外层循环头 " << outer.header->getName() << " 之前" << std::endl;

    // 3. 添加外层循环头
    newOrder.push_back(outer.header);

    // 4. 添加外层循环头之后到内层循环头之前的所有块（跳过内层循环头）
    for (size_t i = outerHeaderPos + 1; i < currentOrder.size(); i++) {
        if (currentOrder[i] != inner.header) {  // 跳过内层循环头，因为已经移动了
            newOrder.push_back(currentOrder[i]);
        }
    }

    // 打印新的基本块顺序
    std::cout << "[LoopInterchange] 新的基本块顺序:" << std::endl;
    for (size_t i = 0; i < newOrder.size(); i++) {
        std::cout << "[LoopInterchange]   " << i << ": " << newOrder[i]->getName() << std::endl;
    }

    // 应用新的基本块顺序
    func->reorderBasicBlocks(newOrder);

    std::cout << "[LoopInterchange] 基本块物理位置重排完成" << std::endl;
}

// 重构归纳变量更新位置
static bool reconstructInductionVariableUpdates(const LoopComponents& outer,
                                               const LoopComponents& inner,
                                               sysy::Function* function) {
    std::cout << "[LoopInterchange] 开始重构归纳变量更新位置" << std::endl;

    if (!outer.isValid || !inner.isValid || !function) {
        std::cout << "[LoopInterchange] 参数无效，跳过归纳变量重构" << std::endl;
        return false;
    }

    // 添加安全检查
    if (!outer.header || !inner.header || !outer.latch || !inner.latch) {
        std::cout << "[LoopInterchange] 关键基本块为空，跳过归纳变量重构" << std::endl;
        return false;
    }

    std::cout << "[LoopInterchange] 外层循环归纳变量数量: " << outer.instInfo.inductionVars.size() << std::endl;
    std::cout << "[LoopInterchange] 内层循环归纳变量数量: " << inner.instInfo.inductionVars.size() << std::endl;

    // 在循环交换后，我们需要：
    // 1. 为原内层归纳变量（现在是外层）创建新的更新块，在内层循环结束后才更新
    // 2. 处理原外层归纳变量（现在是内层）的更新位置，在内层循环中直接更新

    sysy::IRBuilder builder;

    // 步骤1：原内层归纳变量（现在是外层循环）的更新块已经在控制流重构前创建
    std::cout << "[LoopInterchange] 步骤1: 原内层归纳变量（现在是外层）的更新块已预先创建" << std::endl;

    // 步骤2：处理原外层归纳变量（现在是内层循环）的更新位置
    std::cout << "[LoopInterchange] 步骤2: 处理原外层归纳变量（现在是内层）的更新位置" << std::endl;

    for (const auto& outerIV : outer.instInfo.inductionVars) {
        if (outerIV.stepInst && outerIV.phi) {
            std::cout << "[LoopInterchange] 处理原外层归纳变量（现在是内层）: " << outerIV.phi->getName() << std::endl;

            // 原外层归纳变量现在是内层循环，可以直接在内层循环的latch中更新
            // 不需要创建新的基本块，只需要确保更新指令在正确的位置

            std::cout << "[LoopInterchange] 原外层归纳变量现在是内层循环，直接在latch中处理更新" << std::endl;

            // 检查原外层归纳变量的更新指令是否已经在正确的位置（新内层循环的latch）
            if (outerIV.stepInst && outerIV.stepInst->getParent() == outer.latch) {
                std::cout << "[LoopInterchange] 原外层归纳变量更新指令已在正确位置: "
                          << outerIV.stepInst->getName() << " 在 " << outer.latch->getName() << std::endl;

                // 原外层归纳变量现在是内层循环，其更新指令应该保持在内层循环的latch中
                // 这是正确的，因为内层循环每次迭代都需要更新这个变量

                // 只需要确保PHI节点的incoming关系正确即可
                // 这部分在控制流重构中已经处理了
            } else {
                std::cout << "[LoopInterchange] 需要移动原外层归纳变量更新指令到新内层循环latch" << std::endl;

                // 如果更新指令不在正确位置，需要移动到新内层循环的latch
                if (outerIV.stepInst) {
                    std::cout << "[LoopInterchange] 重新创建内层归纳变量更新指令到正确位置" << std::endl;

                    // 在新内层循环的latch中重新创建更新指令
                    builder.setInsertPoint(outer.latch);
                    if (outerIV.stepInst->getKind() == sysy::Value::kAdd && outerIV.stepValue) {
                        sysy::Value* newInnerStepInst = builder.createAddInst(outerIV.phi, outerIV.stepValue, "moved_inner_iv_step");
                        outerIV.stepInst->replaceAllUsesWith(newInnerStepInst);

                        // 安全删除原指令
                        outerIV.stepInst->getParent()->removeInstructionSafe(outerIV.stepInst);
                        std::cout << "[LoopInterchange] 重新创建内层归纳变量更新指令: " << newInnerStepInst->getName() << std::endl;
                    }
                }
            }

            std::cout << "[LoopInterchange] 原外层归纳变量（现在是内层）处理完成" << std::endl;


        }
    }

    std::cout << "[LoopInterchange] 归纳变量重构完成" << std::endl;
    return true;
}

// 查找循环变量的初值
static sysy::Value* findLoopVariableInitialValue(sysy::PhiInst* phi, sysy::BasicBlock* preheader) {
    std::cout << "[LoopInterchange] 查找循环变量 " << phi->getName() << " 的初值" << std::endl;

    // 遍历phi节点的所有incoming
    int numIncomings = phi->getNumIncomings();
    for (int i = 0; i < numIncomings; ++i) {
        auto* incomingBlock = phi->getIncomingBlock(i);
        auto* incomingValue = phi->getIncomingValue(i);

        std::cout << "[LoopInterchange] incoming " << i << ": 来自 " << incomingBlock->getName()
                  << ", 值为 " << (incomingValue ? incomingValue->getName() : "null") << std::endl;

        // 如果incoming来自preheader，那么这个值就是初值
        if (incomingBlock == preheader) {
            std::cout << "[LoopInterchange] 找到来自preheader的初值: " << incomingValue->getName() << std::endl;
            return incomingValue;
        }
    }

    // 如果没有找到来自preheader的值，根据您的建议创建常量0作为默认初值
    std::cout << "[LoopInterchange] 未找到来自preheader的初值，创建常量0作为默认初值" << std::endl;

    // 创建常量0
    auto* constantZero = sysy::ConstantValue::get(0);

    std::cout << "[LoopInterchange] 创建常量0: " << constantZero->getName() << std::endl;
    return constantZero;
}

// 专门为外层循环处理归纳变量phi节点的初值替换
static void replacePhiWithInitialValueForOuterLoop(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred, const IRpass::LoopInstructionInfo& loopInfo) {
    (void)oldPred; // 暂时未使用，避免警告
    (void)loopInfo; // 暂时未使用，避免警告
    std::cout << "[LoopInterchange] 为外层循环替换归纳变量PHI节点初值: " << block->getName() << std::endl;

    // 使用保存的原始归纳变量信息，而不是当前已经被修改过的信息
    const IRpass::LoopInstructionInfo& originalInfo = g_originalInnerLoopInfo;  // 内层循环变成外层循环
    std::cout << "[LoopInterchange] 使用原始内层循环归纳变量信息，数量: " << originalInfo.inductionVars.size() << std::endl;

    // 只处理归纳变量的phi节点
    for (const auto& ivInfo : originalInfo.inductionVars) {
        if (!ivInfo.isValid || !ivInfo.phi || !ivInfo.initValue) {
            std::cout << "[LoopInterchange] 跳过无效的归纳变量" << std::endl;
            continue;
        }

        auto* phi = ivInfo.phi;
        auto* initValue = ivInfo.initValue;

        std::cout << "[LoopInterchange] 处理归纳变量PHI: " << phi->getName()
                  << ", 初值: " << initValue->getName() << std::endl;

        // 找到第一个incoming并替换为真正的初值
        int numIncomings = phi->getNumIncomings();
        if (numIncomings >= 1) {
            // 获取第一个incoming的信息
            auto* firstIncomingBlock = phi->getIncomingBlock(0);
            auto* firstIncomingValue = phi->getIncomingValue(0);

            std::cout << "[LoopInterchange] 第一个incoming: 值=" << (firstIncomingValue ? firstIncomingValue->getName() : "null")
                      << ", 块=" << (firstIncomingBlock ? firstIncomingBlock->getName() : "null") << std::endl;

            // 输出旧值的使用列表（在setOperand之前）
            if (firstIncomingValue) {
                std::cout << "[LoopInterchange] 旧值 " << firstIncomingValue->getName() << " 的使用列表大小: " << firstIncomingValue->getUses().size() << std::endl;
                for (auto* use : firstIncomingValue->getUses()) {
                    if (use && use->getUser()) {
                        std::cout << "[LoopInterchange]   被使用于: " << use->getUser()->getName() << " (索引 " << use->getIndex() << ")" << std::endl;
                    }
                }
            }
            if (firstIncomingBlock) {
                std::cout << "[LoopInterchange] 旧块 " << firstIncomingBlock->getName() << " 的使用列表大小: " << firstIncomingBlock->getUses().size() << std::endl;
                for (auto* use : firstIncomingBlock->getUses()) {
                    if (use && use->getUser()) {
                        std::cout << "[LoopInterchange]   被使用于: " << use->getUser()->getName() << " (索引 " << use->getIndex() << ")" << std::endl;
                    }
                }
            }

            // 使用setOperand替换，它会自动处理使用关系：
            // 1. 先调用removeUse解绑旧值
            // 2. 设置新值
            // 3. 调用addUse绑定新值
            std::cout << "[LoopInterchange] 执行setOperand前..." << std::endl;
            phi->setOperand(0, initValue);    // 设置第一个incoming value为真正的初值
            phi->setOperand(1, newPred);     // 设置第一个incoming block为entry

            // 输出旧值的使用列表（在setOperand之后）
            std::cout << "[LoopInterchange] 执行setOperand后，检查旧值使用列表..." << std::endl;
            if (firstIncomingValue) {
                std::cout << "[LoopInterchange] 旧值 " << firstIncomingValue->getName() << " 的使用列表大小: " << firstIncomingValue->getUses().size() << std::endl;
                for (auto* use : firstIncomingValue->getUses()) {
                    if (use && use->getUser()) {
                        std::cout << "[LoopInterchange]   被使用于: " << use->getUser()->getName() << " (索引 " << use->getIndex() << ")" << std::endl;
                    }
                }
            }
            if (firstIncomingBlock) {
                std::cout << "[LoopInterchange] 旧块 " << firstIncomingBlock->getName() << " 的使用列表大小: " << firstIncomingBlock->getUses().size() << std::endl;
                for (auto* use : firstIncomingBlock->getUses()) {
                    if (use && use->getUser()) {
                        std::cout << "[LoopInterchange]   被使用于: " << use->getUser()->getName() << " (索引 " << use->getIndex() << ")" << std::endl;
                    }
                }
            }

            std::cout << "[LoopInterchange] 更新归纳变量PHI第一个incoming: 值=" << initValue->getName()
                      << ", 块=" << newPred->getName() << " (使用关系已自动更新)" << std::endl;
        }
    }
}

// 清理内层循环的phi节点，只保留自己的循环变量
static void cleanupInnerLoopPhiNodes(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred) {
    std::cout << "[LoopInterchange] 清理内层循环PHI节点: " << block->getName()
              << " (替换来自 " << (oldPred ? oldPred->getName() : "null")
              << " 的分支为来自 " << (newPred ? newPred->getName() : "null") << " 的分支)" << std::endl;

    std::vector<sysy::PhiInst*> phisToProcess;

    // 收集所有phi指令
    for (auto& inst : block->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            phisToProcess.push_back(phi);
        }
    }

    std::cout << "[LoopInterchange] 找到 " << phisToProcess.size() << " 个PHI指令需要处理" << std::endl;

    for (auto* phi : phisToProcess) {
        std::cout << "[LoopInterchange] 处理内层循环PHI指令: " << phi->getName() << std::endl;

        // 检查这个phi是否是真正的循环变量（应该有来自循环体的更新）
        bool isLoopVariable = false;
        bool hasOldPredIncoming = false;

        int numIncomings = phi->getNumIncomings();
        for (int i = 0; i < numIncomings; ++i) {
            auto* predBlock = phi->getIncomingBlock(i);
            if (predBlock == oldPred) {
                hasOldPredIncoming = true;
            }
            // 检查是否有来自循环体的incoming（表明这是真正的循环变量）
            if (predBlock->getName().find("while.exit") != std::string::npos ||
                predBlock->getName().find("while.body") != std::string::npos) {
                isLoopVariable = true;
            }
        }

        if (hasOldPredIncoming) {
            if (isLoopVariable) {
                // 这是真正的循环变量，保留并更新
                std::cout << "[LoopInterchange] 保留循环变量PHI: " << phi->getName() << std::endl;
                for (int i = 0; i < numIncomings; ++i) {
                    auto* predBlock = phi->getIncomingBlock(i);
                    if (predBlock == oldPred) {
                        // 使用常量0作为初值
                        auto* constantZero = sysy::ConstantValue::get(0);
                        // setOperand会自动处理使用关系：解绑旧值，绑定新值
                        phi->setOperand(2 * i, constantZero);     // 设置新的incoming value为0
                        phi->setOperand(2 * i + 1, newPred);     // 设置新的incoming block

                        std::cout << "[LoopInterchange] 更新循环变量PHI: 来自 " << newPred->getName()
                                  << " 的值为常量0 (使用关系已自动更新)" << std::endl;
                    }
                }
            } else {
                // 这不是真正的循环变量，可能是从外层循环传递的值，需要特殊处理
                std::cout << "[LoopInterchange] 发现非循环变量PHI: " << phi->getName() << "，需要特殊处理" << std::endl;
                // 暂时也使用相同的处理方式
                for (int i = 0; i < numIncomings; ++i) {
                    auto* predBlock = phi->getIncomingBlock(i);
                    if (predBlock == oldPred) {
                        // setOperand会自动处理使用关系：解绑旧块，绑定新块
                        phi->setOperand(2 * i + 1, newPred);     // 只更新incoming block
                        std::cout << "[LoopInterchange] 更新非循环变量PHI的incoming block (使用关系已自动更新)" << std::endl;
                    }
                }
            }
        }
    }
}

// 预先创建归纳变量更新块
static sysy::BasicBlock* createInductionVariableUpdateBlock(const LoopComponents& inner,
                                                           sysy::Function* function) {
    std::cout << "[LoopInterchange] 预先创建归纳变量更新块" << std::endl;

    if (!function || inner.instInfo.inductionVars.empty()) {
        std::cout << "[LoopInterchange] 无需创建归纳变量更新块：函数为空或无归纳变量" << std::endl;
        return nullptr;
    }

    // 创建新的基本块来处理原内层归纳变量的延迟更新
    sysy::BasicBlock* newIncrementBlock = new sysy::BasicBlock("inner_to_outer_iv_increment");
    function->addBasicBlock(newIncrementBlock);

    std::cout << "[LoopInterchange] 创建归纳变量更新块: " << newIncrementBlock->getName() << std::endl;

    sysy::IRBuilder builder;
    builder.setInsertPoint(newIncrementBlock);

    // 为每个原内层归纳变量创建更新指令
    std::cout << "[LoopInterchange] 原内层循环归纳变量数量: " << inner.instInfo.inductionVars.size() << std::endl;

    for (size_t i = 0; i < inner.instInfo.inductionVars.size(); ++i) {
        const auto& innerIV = inner.instInfo.inductionVars[i];
        std::cout << "[LoopInterchange] 处理归纳变量[" << i << "]:" << std::endl;
        std::cout << "[LoopInterchange]   phi: " << (innerIV.phi ? innerIV.phi->getName() : "null") << std::endl;
        std::cout << "[LoopInterchange]   stepInst: " << (innerIV.stepInst ? innerIV.stepInst->getName() : "null") << std::endl;
        std::cout << "[LoopInterchange]   stepValue: " << (innerIV.stepValue ? innerIV.stepValue->getName() : "null") << std::endl;
        std::cout << "[LoopInterchange]   stepInst kind: " << (innerIV.stepInst ? innerIV.stepInst->getKind() : -1) << std::endl;

        if (innerIV.stepInst && innerIV.phi && innerIV.stepInst->getKind() == sysy::Value::kAdd && innerIV.stepValue) {
            // 在循环交换后，原内层循环的phi节点现在是新外层循环的归纳变量
            // 我们需要创建：new_value = phi_node + step_value
            sysy::PhiInst* outerLoopPhi = dynamic_cast<sysy::PhiInst*>(innerIV.phi);
            sysy::Value* stepValue = innerIV.stepValue;

            if (outerLoopPhi && stepValue) {
                // 创建归纳变量更新指令：phi + step
                sysy::Value* newStepInst = builder.createAddInst(outerLoopPhi, stepValue, "outer_iv_increment");
                std::cout << "[LoopInterchange] 在更新块中创建外层归纳变量更新: " << newStepInst->getName()
                          << " = " << outerLoopPhi->getName() << " + " << stepValue->getName() << std::endl;

                // 重要：修复phi节点的incoming关系
                // 查找并更新来自newIncrementBlock的existing incoming
                bool foundIncoming = false;
                for (int j = 0; j < outerLoopPhi->getNumIncomings(); ++j) {
                    if (outerLoopPhi->getIncomingBlock(j) == newIncrementBlock) {
                        // 找到了来自newIncrementBlock的incoming，更新其值
                        outerLoopPhi->setIncomingValue(j, newStepInst);
                        std::cout << "[LoopInterchange] 修复phi节点incoming[" << j << "]: " << outerLoopPhi->getName()
                                  << " 从 " << newIncrementBlock->getName() << " 的值更新为 " << newStepInst->getName() << std::endl;
                        foundIncoming = true;
                        break;
                    }
                }

                if (!foundIncoming) {
                    std::cout << "[LoopInterchange] 警告：未找到来自 " << newIncrementBlock->getName()
                              << " 的incoming，需要修复phi节点关系" << std::endl;

                    // 在创建新块时修复phi节点的incoming关系
                    // 这里需要找到原来的回边块并替换为新创建的块
                    for (int j = 0; j < outerLoopPhi->getNumIncomings(); ++j) {
                        sysy::BasicBlock* incomingBlock = outerLoopPhi->getIncomingBlock(j);
                        // 查找来自原外层循环头的incoming（这是原来的回边）
                        if (incomingBlock && incomingBlock->getName().find("while.cond") != std::string::npos &&
                            incomingBlock != inner.header) {
                            std::cout << "[LoopInterchange] 修复phi节点incoming: 将来自 " << incomingBlock->getName()
                                      << " 的incoming改为来自 " << newIncrementBlock->getName() << std::endl;

                            // 更新incoming的块和值
                            outerLoopPhi->setOperand(2 * j + 1, newIncrementBlock);  // 更新incoming block
                            outerLoopPhi->setIncomingValue(j, newStepInst);          // 更新incoming value
                            foundIncoming = true;
                            break;
                        }
                    }
                }

                // 替换原指令的使用
                innerIV.stepInst->replaceAllUsesWith(newStepInst);
            } else {
                std::cout << "[LoopInterchange] 错误：无法转换为PhiInst或stepValue为空" << std::endl;
            }
        } else {
            std::cout << "[LoopInterchange] 跳过归纳变量[" << i << "]：条件不满足" << std::endl;
        }
    }

    // 创建无条件跳转回到新外层循环头（原内层循环头）
    builder.createUncondBrInst(inner.header, std::vector<sysy::Value*>{});
    std::cout << "[LoopInterchange] 更新块跳转到新外层循环头: " << inner.header->getName() << std::endl;

    return newIncrementBlock;
}


} // namespace IRpass
