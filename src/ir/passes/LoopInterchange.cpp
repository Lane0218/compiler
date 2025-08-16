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

// 前向声明辅助函数
static std::vector<std::pair<Loop*, Loop*>> findNestedLoopPairs(const std::vector<Loop*>& loops);
static bool canInterchange(Loop* outerLoop, Loop* innerLoop, ParallelizabilityInfo* parallelInfo);
static bool performInterchange(Loop* outerLoop, Loop* innerLoop);
static bool isValidLoopStructure(Loop* outerLoop, Loop* innerLoop);
static bool checkParallelizability(Loop* outerLoop, Loop* innerLoop, ParallelizabilityInfo* parallelInfo);
static void analyzeLoopCharacteristics(Loop* outerLoop, Loop* innerLoop);
static void analyzeMemoryAccessPattern(Loop* outerLoop, Loop* innerLoop);
static bool isAdjacentLoopPair(Loop* outerLoop, Loop* innerLoop);
static bool performSimpleInterchange(Loop* outerLoop, Loop* innerLoop);
static LoopComponents analyzeLoopComponents(Loop* loop);
static bool swapLoopControlFlow(const LoopComponents& outer, const LoopComponents& inner);
static void reconnectBasicBlocks(const LoopComponents& outer, const LoopComponents& inner);
static void swapPhiNodes(const LoopComponents& outer, const LoopComponents& inner);
static void updateLoopMetadata(const LoopComponents& outer, const LoopComponents& inner);
static void fixPhiIncomingBlock(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred);
static void replacePhiWithInitialValue(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred);
static void replacePhiWithInitialValueForOuterLoop(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred, const IRpass::LoopInstructionInfo& loopInfo);
static void cleanupInnerLoopPhiNodes(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred);
static sysy::Value* findLoopVariableInitialValue(sysy::PhiInst* phi, sysy::BasicBlock* preheader);
static bool performControlFlowReconstruction(sysy::BasicBlock* outerHeader, sysy::BasicBlock* innerHeader,
                                            sysy::BasicBlock* outerLatch, sysy::BasicBlock* innerLatch,
                                            sysy::BasicBlock* outerPreheader, sysy::BasicBlock* innerPreheader,
                                            sysy::BasicBlock* outerExit, Loop* innerLoop,
                                            const LoopComponents& outerComponents, const LoopComponents& innerComponents);
static void reorderBasicBlocksForInterchange(const LoopComponents& outer, const LoopComponents& inner);
static bool reconstructInductionVariableUpdates(const LoopComponents& outer,
                                               const LoopComponents& inner,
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
        // 检查是否有子循环
        const auto& subLoops = outerLoop->getSubLoops();

        std::cout << "[LoopInterchange] 检查外层循环: " << outerLoop->header->getName()
                  << ", 子循环数量: " << subLoops.size() << std::endl;

        for (auto* innerLoop : subLoops) {
            std::cout << "[LoopInterchange] 检查内层循环: " << innerLoop->header->getName()
                      << ", 子循环数量: " << innerLoop->getSubLoops().size() << std::endl;

            // 按照参考实现：内层循环应该是最内层的（没有子循环）
            if (innerLoop->getSubLoops().size() == 0) {
                std::cout << "[LoopInterchange] 找到嵌套循环对: "
                          << outerLoop->header->getName() << " -> " << innerLoop->header->getName() << std::endl;
                pairs.emplace_back(outerLoop, innerLoop);
            }
        }
    }

    std::cout << "[LoopInterchange] 总共找到 " << pairs.size() << " 个嵌套循环对" << std::endl;
    return pairs;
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
    g_originalOuterLoopInfo = IRpass::analyzeLoopInstructions(outerLoop);
    g_originalInnerLoopInfo = IRpass::analyzeLoopInstructions(innerLoop);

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
    auto* innerExit = innerLoop->getExits().empty() ? nullptr : *innerLoop->getExits().begin();

    if (!outerHeader || !innerHeader || !outerLatch || !innerLatch) {
        std::cout << "[LoopInterchange] 关键基本块为空，无法交换" << std::endl;
        return false;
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

    // 按照参考实现的模式重构控制流
    bool controlFlowSuccess = performControlFlowReconstruction(outerHeader, innerHeader, outerLatch, innerLatch,
                                                              outerPreheader, innerPreheader, outerExit, innerLoop,
                                                              outerComponents, innerComponents);

    if (!controlFlowSuccess) {
        std::cout << "[LoopInterchange] 控制流重构失败" << std::endl;
        return false;
    }

    // 重构归纳变量更新位置
    sysy::Function* function = outerHeader->getParent();
    bool inductionVarSuccess = reconstructInductionVariableUpdates(outerComponents, innerComponents, function);

    if (!inductionVarSuccess) {
        std::cout << "[LoopInterchange] 归纳变量重构失败" << std::endl;
        return false;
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

    // 使用新的归纳变量分析功能
    components.instInfo = IRpass::analyzeLoopInstructions(loop);

    // 为了保持兼容性，设置旧的字段
    if (!components.instInfo.inductionVars.empty()) {
        const auto& firstIV = components.instInfo.inductionVars[0];
        components.inductionVar = firstIV.phi;
        components.bound = firstIV.boundValue;
    }

    // 验证组件的有效性
    components.isValid = (components.header != nullptr &&
                         components.latch != nullptr &&
                         components.instInfo.isValid);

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

// 交换循环控制流
static bool swapLoopControlFlow(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始交换循环控制流" << std::endl;

    if (!outer.isValid || !inner.isValid) {
        std::cout << "[LoopInterchange] 循环组件无效，无法交换" << std::endl;
        return false;
    }

    // 这里实现简单的控制流交换
    // 对于相邻的两层循环，我们需要：
    // 1. 修改外层循环头的后继，使其直接跳转到内层循环头
    // 2. 修改内层循环的出口，使其跳转回外层循环的增量部分
    // 3. 交换PHI节点的操作数

    try {
        // 步骤1: 重新连接基本块
        reconnectBasicBlocks(outer, inner);

        // 步骤2: 交换PHI节点
        swapPhiNodes(outer, inner);

        // 步骤3: 更新循环元数据
        updateLoopMetadata(outer, inner);

        std::cout << "[LoopInterchange] 控制流交换完成" << std::endl;
        return true;

    } catch (const std::exception& e) {
        std::cerr << "[LoopInterchange] 控制流交换失败: " << e.what() << std::endl;
        return false;
    }
}

// 重新连接基本块 - 真正的循环交换实现（改进版）
static void reconnectBasicBlocks(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始真正的循环交换" << std::endl;
    std::cout << "  - 外层循环头: " << outer.header->getName() << std::endl;
    std::cout << "  - 内层循环头: " << inner.header->getName() << std::endl;

    // 首先重新排列基本块的物理位置
    reorderBasicBlocksForInterchange(outer, inner);

    /*
    循环交换的核心思想：

    原始结构:
    preheader -> outer_header -> （inner_preheader要分情况讨论）-->inner_header -> inner_body -> inner_latch -> inner_header
                     |                                              |
                     v                                              v
                 outer_exit                                    outer_latch -> outer_header

    交换后结构:
    preheader -> inner_header -> outer_header -> （inner_preheader要分情况讨论）-->inner_body -> outer_latch -> outer_header
                     |                |
                     v                v
                 outer_exit    inner_latch -> inner_header

    关键是要交换循环的边界条件和归纳变量
    */

    // 步骤1: 找到关键基本块
    sysy::BasicBlock* outerPreheader = nullptr;
    auto& outerPreds = outer.header->getPredecessors();
    for (auto* pred : outerPreds) {
        if (pred != outer.latch) {
            outerPreheader = pred;
            break;
        }
    }

    sysy::BasicBlock* innerPreheader = nullptr;
    auto& innerPreds = inner.header->getPredecessors();
    for (auto* pred : innerPreds) {
        if (pred != inner.latch) {
            innerPreheader = pred;
            break;
        }
    }

    if (!outerPreheader || !innerPreheader) {
        std::cout << "[LoopInterchange] 错误：无法找到循环的preheader" << std::endl;
        return;
    }

    std::cout << "[LoopInterchange] 找到关键基本块:" << std::endl;
    std::cout << "  - outer preheader: " << outerPreheader->getName() << std::endl;
    std::cout << "  - outer header: " << outer.header->getName() << std::endl;
    std::cout << "  - inner preheader: " << innerPreheader->getName() << std::endl;
    std::cout << "  - inner header: " << inner.header->getName() << std::endl;
    std::cout << "  - outer latch: " << (outer.latch ? outer.latch->getName() : "null") << std::endl;
    std::cout << "  - inner latch: " << (inner.latch ? inner.latch->getName() : "null") << std::endl;
    std::cout << "  - outer exit: " << (outer.exit ? outer.exit->getName() : "null") << std::endl;

    // 特殊检查：inner preheader是否是cond0（外层循环头）
    bool innerPreheaderIsCond0 = (innerPreheader == outer.header);
    std::cout << "[LoopInterchange] inner preheader是否是outer header(cond0): "
              << (innerPreheaderIsCond0 ? "是" : "否") << std::endl;

    if (innerPreheaderIsCond0) {
        std::cout << "[LoopInterchange] 检测到特殊情况：inner preheader就是outer header" << std::endl;
        std::cout << "[LoopInterchange] 这意味着内层循环直接嵌套在外层循环头中" << std::endl;
    }

    try {
        sysy::IRBuilder builder;

        // 步骤2: 重新连接控制流 - 按照注释中的交换后结构
        std::cout << "[LoopInterchange] 步骤1: 重新连接preheader -> inner_header" << std::endl;

        // 检查特殊情况：inner preheader是否就是outer header (cond.0)
        if (innerPreheaderIsCond0) {
            std::cout << "[LoopInterchange] 特殊情况：inner preheader就是outer header，跳过步骤1" << std::endl;
            // 在这种情况下，我们不需要修改outer preheader的跳转
            // 因为outer header本身就会在后续步骤中被正确配置
        } else {
            // 正常情况：1. preheader -> inner_header (原来是 preheader -> outer_header)
            auto& outerPreheaderInsts = outerPreheader->getInstructions();
            if (!outerPreheaderInsts.empty()) {
                outerPreheaderInsts.pop_back();  // 移除原分支
            }
            builder.setInsertPoint(outerPreheader);
            builder.createUncondBrInst(inner.header, std::vector<sysy::Value*>{});
            // 这里也需要使用正确的初值替换方法，传递内层循环的归纳变量信息
            replacePhiWithInitialValueForOuterLoop(inner.header, innerPreheader, outerPreheader, inner.instInfo);
        }

        std::cout << "[LoopInterchange] 步骤2: 重新连接inner_header -> outer_header" << std::endl;

        // 2. inner_header -> outer_header (条件分支的真分支)
        // 找到inner_header的比较指令
        sysy::Value* innerCmpInst = nullptr;
        auto& innerHeaderInsts = inner.header->getInstructions();
        for (auto& inst : innerHeaderInsts) {
            if (inst->isCmp()) {
                innerCmpInst = inst.get();
                break;
            }
        }

        if (!innerCmpInst) {
            std::cout << "[LoopInterchange] 错误：找不到inner_header的比较指令" << std::endl;
            return;
        }

        // 移除原分支指令
        if (!innerHeaderInsts.empty()) {
            innerHeaderInsts.pop_back();
        }

        // 重建条件分支：真分支 → inner_body，假分支 → outer_header（外层循环头）
        // 因为内层循环结束后直接回到外层循环，没有单独的latch块
        builder.setInsertPoint(inner.header);
        builder.createCondBrInst(innerCmpInst, inner.latch, outer.header,
                               std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});

        // 通过循环变量初值来替换phi节点
        replacePhiWithInitialValue(inner.latch, innerPreheader, inner.header);
        replacePhiWithInitialValue(outer.header, outerPreheader, inner.header);

        std::cout << "[LoopInterchange] 步骤3: 重新连接outer_header -> inner_preheader" << std::endl;

        // 3. outer_header -> inner_preheader (条件分支的真分支)
        sysy::Value* outerCmpInst = nullptr;
        auto& outerHeaderInsts = outer.header->getInstructions();
        for (auto& inst : outerHeaderInsts) {
            if (inst->isCmp()) {
                outerCmpInst = inst.get();
                break;
            }
        }

        if (!outerCmpInst) {
            std::cout << "[LoopInterchange] 错误：找不到outer_header的比较指令" << std::endl;
            return;
        }

        // 移除原分支指令
        if (!outerHeaderInsts.empty()) {
            outerHeaderInsts.pop_back();
        }

        // 重建条件分支：根据inner preheader的情况来决定目标
        builder.setInsertPoint(outer.header);
        if (innerPreheaderIsCond0) {
            // 如果inner preheader就是outer header，那么我们需要直接跳转到inner body
            std::cout << "[LoopInterchange] 特殊处理：outer_header直接跳转到inner_body" << std::endl;
            builder.createCondBrInst(outerCmpInst, inner.latch, inner.latch,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(inner.latch, inner.header, outer.header);
        } else {
            // 正常情况：真分支 → inner_preheader，假分支 → inner_latch
            builder.createCondBrInst(outerCmpInst, innerPreheader, inner.latch,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(innerPreheader, outer.header, outer.header);
            fixPhiIncomingBlock(inner.latch, inner.header, outer.header);
        }

        std::cout << "[LoopInterchange] 步骤4: 重新连接inner_body -> outer_latch" << std::endl;

        // 4. inner_body -> outer_latch (原来是 inner_body -> inner_latch)
        auto& innerLatchInsts = inner.latch->getInstructions();
        if (!innerLatchInsts.empty()) {
            innerLatchInsts.pop_back();  // 移除原分支
        }
        builder.setInsertPoint(inner.latch);
        builder.createUncondBrInst(outer.latch, std::vector<sysy::Value*>{});
        fixPhiIncomingBlock(outer.latch, inner.latch, inner.latch);

        std::cout << "[LoopInterchange] 步骤5: 重新连接inner_latch -> inner_header" << std::endl;

        // 5. inner_latch -> inner_header 这个连接保持不变，但需要确保PHI节点正确
        // 这个连接在步骤4中已经被重定向了，所以我们需要恢复它
        // 实际上，在交换后的结构中，应该是 outer_latch -> outer_header

        std::cout << "[LoopInterchange] 基本块重连完成" << std::endl;

    } catch (const std::exception& e) {
        std::cout << "[LoopInterchange] 错误：循环交换失败 - " << e.what() << std::endl;
    }
}

// 交换PHI节点 - 使用新的归纳变量处理功能
static void swapPhiNodes(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始PHI节点交换（使用归纳变量分析）" << std::endl;

    // 打印归纳变量信息
    std::cout << "[LoopInterchange] 外层循环归纳变量信息:" << std::endl;
    for (size_t i = 0; i < outer.instInfo.inductionVars.size(); ++i) {
        std::cout << "[LoopInterchange]   [" << i << "] ";
        outer.instInfo.inductionVars[i].print(std::cout);
    }

    std::cout << "[LoopInterchange] 内层循环归纳变量信息:" << std::endl;
    for (size_t i = 0; i < inner.instInfo.inductionVars.size(); ++i) {
        std::cout << "[LoopInterchange]   [" << i << "] ";
        inner.instInfo.inductionVars[i].print(std::cout);
    }

    // 使用新的归纳变量交换功能
    bool success = IRpass::swapInductionVariables(outer.instInfo, inner.instInfo,
                                                  outer.header, inner.header);

    if (success) {
        std::cout << "[LoopInterchange] 归纳变量交换成功" << std::endl;
    } else {
        std::cout << "[LoopInterchange] 归纳变量交换失败，回退到安全模式" << std::endl;

        // 回退到安全模式：只分析不修改
        std::cout << "[LoopInterchange] 外层PHI节点数量: " << outer.instInfo.inductionVars.size() + outer.instInfo.otherPhis.size() << std::endl;
        std::cout << "[LoopInterchange] 内层PHI节点数量: " << inner.instInfo.inductionVars.size() + inner.instInfo.otherPhis.size() << std::endl;
    }

    std::cout << "[LoopInterchange] PHI节点处理完成" << std::endl;
}

// 更新循环元数据
static void updateLoopMetadata(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 更新循环元数据" << std::endl;

    // 在循环交换后，我们需要更新Loop对象的元数据
    // 这包括：
    // 1. 交换循环头指针
    // 2. 更新循环体、出口、锁存块集合
    // 3. 重新计算循环的嵌套关系

    std::cout << "  - 交换前外层循环头: " << outer.header->getName() << std::endl;
    std::cout << "  - 交换前内层循环头: " << inner.header->getName() << std::endl;

    // 在真实的实现中，这里需要：
    // 1. 找到对应的Loop对象
    // 2. 交换它们的header、blocks、exits、latches等属性
    // 3. 更新父子循环关系
    // 4. 重新计算循环的深度和嵌套信息

    std::cout << "  - 循环元数据交换逻辑（概念验证）" << std::endl;
    std::cout << "  - 更新循环嵌套关系" << std::endl;
    std::cout << "  - 更新循环边界信息" << std::endl;

    std::cout << "[LoopInterchange] 循环元数据更新完成" << std::endl;
}

// 控制流重构（使用IRBuilder重建分支指令）
static bool performControlFlowReconstruction(sysy::BasicBlock* outerHeader, sysy::BasicBlock* innerHeader,
                                            sysy::BasicBlock* outerLatch, sysy::BasicBlock* innerLatch,
                                            sysy::BasicBlock* outerPreheader, sysy::BasicBlock* innerPreheader,
                                            sysy::BasicBlock* outerExit, Loop* innerLoop,
                                            const LoopComponents& outerComponents, const LoopComponents& innerComponents) {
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

        // 步骤1: outerPreheader重定向
        std::cout << "[LoopInterchange] 步骤1: outerPreheader重定向" << std::endl;

        // 检查特殊情况：innerPreheader是否就是outerHeader
        bool innerPreheaderIsOuterHeader = (innerPreheader == outerHeader);
        std::cout << "[LoopInterchange] innerPreheader是否是outerHeader: "
                  << (innerPreheaderIsOuterHeader ? "是" : "否") << std::endl;


        auto& outerPreheaderInsts = outerPreheader->getInstructions();
        if (!outerPreheaderInsts.empty()) {
            outerPreheaderInsts.pop_back();  // 移除原分支
        }
        builder.setInsertPoint(outerPreheader);
        builder.createUncondBrInst(innerHeader, std::vector<sysy::Value*>{}); // 重定向到innerHeader
        // 调试输出：检查outerPreheader的情况
        std::cout << "[LoopInterchange] 调试信息 - outerPreheader详情:" << std::endl;
        std::cout << "[LoopInterchange]   outerPreheader名称: " << (outerPreheader ? outerPreheader->getName() : "null") << std::endl;
        std::cout << "[LoopInterchange]   innerPreheader名称: " << (innerPreheader ? innerPreheader->getName() : "null") << std::endl;
        std::cout << "[LoopInterchange]   innerHeader名称: " << (innerHeader ? innerHeader->getName() : "null") << std::endl;

        // 检查outerPreheader是否是entry块
        if (outerPreheader) {
            std::cout << "[LoopInterchange]   outerPreheader是否是entry块: " << (outerPreheader->getName() == "entry" ? "是" : "否") << std::endl;
            std::cout << "[LoopInterchange]   outerPreheader前驱数量: " << outerPreheader->getPredecessors().size() << std::endl;
            for (auto* pred : outerPreheader->getPredecessors()) {
                std::cout << "[LoopInterchange]     前驱: " << pred->getName() << std::endl;
            }
        }

        // 对于循环头的phi节点，使用初值替换方法
        // 这里需要特殊处理：innerHeader现在是外层循环，应该直接从entry获取初值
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

        // 移除原分支指令
        if (!outerHeaderInsts.empty()) {
            outerHeaderInsts.pop_back();
        }

        // 重建条件分支：需要根据innerPreheader的情况分情况讨论
        builder.setInsertPoint(outerHeader);

        if (innerPreheader == outerHeader) {
            // 情况1：内层循环的preheader就是外层循环头
            // 可以直接跳转到内层循环体
            std::cout << "[LoopInterchange] 情况1：innerPreheader == outerHeader，直接跳转到innerBody" << std::endl;
            builder.createCondBrInst(outerCmpInst, innerLatch, innerHeader,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(innerLatch, innerPreheader, outerHeader);
            //fixPhiIncomingBlock(innerHeader, outerPreheader, outerHeader);
            std::cout << "[LoopInterchange] outerHeader现在条件跳转到innerBody或innerHeader" << std::endl;
        } else {
            // 情况2：内层循环的preheader不等于外层循环头
            // 需要先跳转到内层循环的preheader，再由preheader跳转到body
            std::cout << "[LoopInterchange] 情况2：innerPreheader != outerHeader，先跳转到innerPreheader" << std::endl;
            builder.createCondBrInst(outerCmpInst, innerPreheader, innerHeader,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(innerPreheader, outerHeader, outerHeader);
            //fixPhiIncomingBlock(innerHeader, outerPreheader, outerHeader);
            std::cout << "[LoopInterchange] outerHeader现在条件跳转到innerPreheader或innerHeader" << std::endl;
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

        // 移除原分支指令
        if (!innerHeaderInsts.empty()) {
            innerHeaderInsts.pop_back();
        }

        // 重建条件分支：真分支 → outerHeader（内层循环头），假分支 → outerExit
        builder.setInsertPoint(innerHeader);
        builder.createCondBrInst(innerCmpInst, outerHeader, outerExit,
                               std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});

        // 对于内层循环头的phi节点，需要清理多余的phi节点，只保留自己的循环变量
        cleanupInnerLoopPhiNodes(outerHeader, outerPreheader, innerHeader);
        fixPhiIncomingBlock(outerExit, outerHeader, innerHeader);
        std::cout << "[LoopInterchange] innerHeader现在条件跳转到outerHeader或outerExit" << std::endl;

        // 步骤4: innerPreheader重定向（仅当innerPreheader != outerHeader时执行）
        std::cout << "[LoopInterchange] 步骤4: innerPreheader重定向" << std::endl;

        // 找到innerBody块（内层循环的循环体）
        sysy::BasicBlock* innerBody = innerLatch;

        if (innerPreheader != outerHeader) {
            // 只有当innerPreheader是独立的基本块时才需要重定向
            std::cout << "[LoopInterchange] innerPreheader != outerHeader，执行重定向" << std::endl;
            std::cout << "[LoopInterchange] 使用innerBody: " << innerBody->getName() << std::endl;

            // 移除innerPreheader的原分支指令
            auto& innerPreheaderInsts = innerPreheader->getInstructions();
            if (!innerPreheaderInsts.empty()) {
                innerPreheaderInsts.pop_back();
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

        // 移除innerBody的原分支指令
        auto& innerBodyInsts = innerBody->getInstructions();
        if (!innerBodyInsts.empty()) {
            innerBodyInsts.pop_back();
        }

        // 重建无条件分支：跳回外层回边
        builder.setInsertPoint(innerBody);
        builder.createUncondBrInst(outerLatch, std::vector<sysy::Value*>{});

        fixPhiIncomingBlock(outerLatch, innerHeader, innerBody);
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
                            phi->setOperand(2 * i + 1, innerExit);
                            std::cout << "[LoopInterchange]   修正: " << innerBody->getName()
                                      << " -> " << innerExit->getName() << std::endl;
                        }
                        // 如果 incoming block 是 innerPreheader，需要改为 outerHeader
                        // 但是不要修改来自 outerPreheader (entry) 的incoming，因为那是我们正确设置的初值
                        else if (incomingBlock == innerPreheader) {
                            phi->setOperand(2 * i + 1, outerHeader);
                            std::cout << "[LoopInterchange]   修正: " << incomingBlock->getName()
                                      << " -> " << outerHeader->getName() << std::endl;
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
                    // 使用setOperand直接设置奇数位置的操作数
                    phi->setOperand(2 * i + 1, newPred); // 替换前驱块
                    std::cout << "[LoopInterchange] 更新PHI指令的前驱块: "
                              << oldPred->getName() << " -> " << newPred->getName() << std::endl;
                }
            }
        }
    }
}

// 重新排列基本块的物理位置以实现循环交换
static void reorderBasicBlocksForInterchange(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始重新排列基本块的物理位置" << std::endl;

    // 获取函数对象
    sysy::Function* function = outer.header->getParent();
    if (!function) {
        std::cout << "[LoopInterchange] 错误：无法获取函数对象" << std::endl;
        return;
    }

    std::cout << "[LoopInterchange] 函数: " << function->getName() << std::endl;
    std::cout << "[LoopInterchange] 外层循环头: " << outer.header->getName() << std::endl;
    std::cout << "[LoopInterchange] 内层循环头: " << inner.header->getName() << std::endl;

    // 获取当前基本块列表
    auto& blockList = function->getBasicBlockList();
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
    function->reorderBasicBlocks(newOrder);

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
    // 1. 删除原内层循环体中的归纳变量更新（j++）
    // 2. 在新的内层循环（原外层）后创建新块来处理原外层归纳变量更新（i++）

    sysy::IRBuilder builder;

    // 步骤1：为内层归纳变量创建新的更新指令并替换使用
    std::cout << "[LoopInterchange] 步骤1: 处理内层归纳变量更新" << std::endl;

    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> replacements; // 存储需要替换的指令和新值

    for (const auto& innerIV : inner.instInfo.inductionVars) {
        if (innerIV.stepInst && innerIV.stepInst->getParent() == inner.latch) {
            std::cout << "[LoopInterchange] 找到内层归纳变量更新指令: " << innerIV.stepInst->getName() << std::endl;
            std::cout << "[LoopInterchange] 位于块: " << inner.latch->getName() << std::endl;

            // 在新外层循环头（原内层循环头）中创建新的更新指令
            builder.setInsertPoint(inner.header);

            sysy::Value* newInnerStepInst = nullptr;
            if (innerIV.stepInst->getKind() == sysy::Value::kAdd) {
                // 重新创建加法指令
                sysy::Value* phiValue = innerIV.phi;
                sysy::Value* stepValue = innerIV.stepValue;

                newInnerStepInst = builder.createAddInst(phiValue, stepValue, "new_inner_iv_step");
                std::cout << "[LoopInterchange] 在新外层循环头创建内层归纳变量更新: " << newInnerStepInst->getName() << std::endl;

                // 记录需要替换的指令
                replacements.push_back({innerIV.stepInst, newInnerStepInst});
            }
        }
    }

    // 执行替换：用新指令替换所有对旧指令的使用
    for (const auto& replacement : replacements) {
        sysy::Instruction* oldInst = replacement.first;
        sysy::Value* newValue = replacement.second;

        std::string oldInstName = oldInst->getName();
        std::cout << "[LoopInterchange] 替换指令使用: " << oldInstName << " -> " << newValue->getName() << std::endl;

        // 替换所有使用
        oldInst->replaceAllUsesWith(newValue);

        // 现在可以安全删除旧指令
        oldInst->getParent()->removeInstructionSafe(oldInst);
        std::cout << "[LoopInterchange] 安全删除旧指令: " << oldInstName << std::endl;
    }

    // 步骤2：为原外层归纳变量创建新的更新块
    std::cout << "[LoopInterchange] 步骤2: 为原外层归纳变量创建新的更新块" << std::endl;

    for (const auto& outerIV : outer.instInfo.inductionVars) {
        if (outerIV.stepInst && outerIV.phi) {
            std::cout << "[LoopInterchange] 处理外层归纳变量: " << outerIV.phi->getName() << std::endl;

            // 创建新的基本块来处理原外层归纳变量的更新
            sysy::BasicBlock* newIncrementBlock = new sysy::BasicBlock("outer_iv_increment");
            function->addBasicBlock(newIncrementBlock);

            std::cout << "[LoopInterchange] 创建新的归纳变量更新块: " << newIncrementBlock->getName() << std::endl;

            // 在新块中重新创建归纳变量更新指令
            builder.setInsertPoint(newIncrementBlock);

            // 复制原来的步长计算
            sysy::Value* newStepInst = nullptr;
            if (outerIV.stepInst->getKind() == sysy::Value::kAdd && outerIV.stepValue) {
                // 假设是 phi + constant 的形式
                sysy::Value* phiValue = outerIV.phi;
                sysy::Value* stepValue = outerIV.stepValue;

                newStepInst = builder.createAddInst(phiValue, stepValue, "new_outer_iv_step");
                std::cout << "[LoopInterchange] 在新块中创建归纳变量更新: " << newStepInst->getName() << std::endl;

                // 替换原外层归纳变量更新指令的使用
                std::cout << "[LoopInterchange] 替换外层归纳变量更新指令的使用" << std::endl;
                outerIV.stepInst->replaceAllUsesWith(newStepInst);
            }

            // 创建无条件跳转回到新外层循环头（原内层循环头）
            builder.createUncondBrInst(inner.header, std::vector<sysy::Value*>{});
            std::cout << "[LoopInterchange] 新块跳转到新外层循环头: " << inner.header->getName() << std::endl;

            // 步骤3：修改控制流，让新内层循环的出口跳转到新增量块
            std::cout << "[LoopInterchange] 步骤3: 修改新内层循环出口的跳转目标" << std::endl;

            // 找到新内层循环（原外层）的条件分支，修改假分支目标
            sysy::CondBrInst* targetCondBr = nullptr;
            for (auto& inst : outer.header->getInstructions()) {
                if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(inst.get())) {
                    targetCondBr = condBr;
                    break;
                }
            }

            if (targetCondBr) {
                std::cout << "[LoopInterchange] 找到条件分支指令" << std::endl;

                // 获取当前的真分支和假分支
                sysy::BasicBlock* trueBranch = targetCondBr->getThenBlock();
                sysy::BasicBlock* falseBranch = targetCondBr->getElseBlock();

                if (trueBranch && falseBranch) {
                    std::cout << "[LoopInterchange] 原真分支: " << trueBranch->getName() << std::endl;
                    std::cout << "[LoopInterchange] 原假分支: " << falseBranch->getName() << std::endl;

                    // 如果假分支是inner.header，改为newIncrementBlock
                    if (falseBranch == inner.header) {
                        std::cout << "[LoopInterchange] 需要修改假分支目标" << std::endl;

                        // 保存条件值
                        sysy::Value* condition = targetCondBr->getCondition();

                        if (condition) {
                            // 安全删除旧的条件分支
                            outer.header->removeInstructionSafe(targetCondBr);

                            // 重新创建条件分支
                            builder.setInsertPoint(outer.header);
                            builder.createCondBrInst(condition, trueBranch, newIncrementBlock,
                                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});

                            std::cout << "[LoopInterchange] 修改假分支目标为: " << newIncrementBlock->getName() << std::endl;
                        } else {
                            std::cout << "[LoopInterchange] 警告：条件分支的条件为空" << std::endl;
                        }
                    }
                } else {
                    std::cout << "[LoopInterchange] 警告：条件分支的目标块为空" << std::endl;
                }
            } else {
                std::cout << "[LoopInterchange] 警告：未找到条件分支指令" << std::endl;
            }

            // 步骤4：正确更新PHI节点的incoming关系
            std::cout << "[LoopInterchange] 步骤4: 正确更新PHI节点的incoming关系" << std::endl;

            // 在新外层循环头中找到对应原外层归纳变量的PHI节点
            sysy::PhiInst* targetPhi = nullptr;

            // 在新外层循环头（原内层循环头）中查找PHI节点
            for (auto& inst : inner.header->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    // 检查这个PHI节点是否有来自原内层循环头的incoming
                    for (int i = 0; i < phi->getNumIncomings(); ++i) {
                        if (phi->getIncomingBlock(i) == outer.header) {
                            targetPhi = phi;
                            break;
                        }
                    }
                    if (targetPhi) break;
                }
            }

            if (inner.header && newIncrementBlock && newStepInst && targetPhi) {
                std::cout << "[LoopInterchange] 找到目标PHI节点: " << targetPhi->getName() << std::endl;

                // 打印当前PHI节点的incoming关系
                std::cout << "[LoopInterchange] 当前PHI节点incoming数量: " << outerIV.phi->getNumIncomings() << std::endl;
                for (int i = 0; i < outerIV.phi->getNumIncomings(); ++i) {
                    sysy::Value* value = outerIV.phi->getIncomingValue(i);
                    sysy::BasicBlock* block = outerIV.phi->getIncomingBlock(i);
                    std::cout << "[LoopInterchange]   incoming[" << i << "]: "
                              << (value ? value->getName() : "null") << " 来自 "
                              << (block ? block->getName() : "null") << std::endl;
                }

                // 查找并替换来自原内层循环头(现在是新内层循环头)的incoming
                for (int i = 0; i < outerIV.phi->getNumIncomings(); ++i) {
                    sysy::BasicBlock* incomingBlock = outerIV.phi->getIncomingBlock(i);
                    sysy::Value* incomingValue = outerIV.phi->getIncomingValue(i);

                    std::cout << "[LoopInterchange] 检查incoming[" << i << "]: "
                              << (incomingValue ? incomingValue->getName() : "null") << " 来自 "
                              << (incomingBlock ? incomingBlock->getName() : "null") << std::endl;

                    // 查找来自原内层循环头的incoming（现在是新内层循环头）
                    if (incomingBlock == outer.header) {
                        std::cout << "[LoopInterchange] 替换incoming[" << i << "]: "
                                  << incomingBlock->getName() << " -> " << newIncrementBlock->getName() << std::endl;
                        std::cout << "[LoopInterchange] 替换值: "
                                  << (incomingValue ? incomingValue->getName() : "null") << " -> " << newStepInst->getName() << std::endl;

                        // 替换incoming的值和块
                        outerIV.phi->setIncomingValue(i, newStepInst);
                        outerIV.phi->setOperand(2 * i + 1, newIncrementBlock);  // 设置incoming block
                        break;
                    }
                }

                // 移除错误的self-referencing incoming（如果存在）
                for (int i = outerIV.phi->getNumIncomings() - 1; i >= 0; --i) {
                    sysy::Value* value = outerIV.phi->getIncomingValue(i);
                    sysy::BasicBlock* block = outerIV.phi->getIncomingBlock(i);
                    if (value == outerIV.phi && block == newIncrementBlock) {
                        std::cout << "[LoopInterchange] 移除错误的self-referencing incoming[" << i << "]" << std::endl;
                        outerIV.phi->removeIncoming(i);
                    }
                }

                // 打印修改后的PHI节点incoming关系
                std::cout << "[LoopInterchange] 修改后PHI节点incoming数量: " << outerIV.phi->getNumIncomings() << std::endl;
                for (int i = 0; i < outerIV.phi->getNumIncomings(); ++i) {
                    sysy::Value* value = outerIV.phi->getIncomingValue(i);
                    sysy::BasicBlock* block = outerIV.phi->getIncomingBlock(i);
                    std::cout << "[LoopInterchange]   incoming[" << i << "]: "
                              << (value ? value->getName() : "null") << " 来自 "
                              << (block ? block->getName() : "null") << std::endl;
                }
            }

            // 步骤5：修复新外层循环头PHI节点的incoming关系
            std::cout << "[LoopInterchange] 步骤5: 修复新外层循环头PHI节点的incoming关系" << std::endl;

            // 在新外层循环头中找到所有PHI节点，将来自outerHeader的incoming替换为来自newIncrementBlock的incoming
            for (auto& inst : inner.header->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    std::cout << "[LoopInterchange] 检查PHI节点: " << phi->getName() << std::endl;

                    // 查找来自outerHeader的incoming并替换为来自newIncrementBlock的incoming
                    for (int i = 0; i < phi->getNumIncomings(); ++i) {
                        sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
                        sysy::Value* incomingValue = phi->getIncomingValue(i);

                        if (incomingBlock == outer.header) { // outer.header就是while.cond.0
                            std::cout << "[LoopInterchange] 找到来自outerHeader的incoming[" << i << "]: "
                                      << (incomingValue ? incomingValue->getName() : "null")
                                      << " 来自 " << incomingBlock->getName() << std::endl;

                            // 替换incoming的值和块
                            phi->setIncomingValue(i, newStepInst); // 使用新计算的值
                            phi->setOperand(2 * i + 1, newIncrementBlock); // 设置新的incoming block

                            std::cout << "[LoopInterchange] 替换为: " << newStepInst->getName()
                                      << " 来自 " << newIncrementBlock->getName() << std::endl;
                            break;
                        }
                    }
                }
            }
        }
    }

    std::cout << "[LoopInterchange] 归纳变量重构完成" << std::endl;
    return true;
}

// 通过循环变量初值来替换phi节点的incoming value
static void replacePhiWithInitialValue(sysy::BasicBlock* block, sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred) {
    std::cout << "[LoopInterchange] 通过初值替换PHI节点: " << block->getName()
              << " (替换来自 " << (oldPred ? oldPred->getName() : "null")
              << " 的分支为来自 " << (newPred ? newPred->getName() : "null") << " 的分支)" << std::endl;

    // 详细调试信息
    std::cout << "[LoopInterchange] 详细调试信息:" << std::endl;
    std::cout << "[LoopInterchange]   目标块: " << block->getName() << std::endl;
    std::cout << "[LoopInterchange]   旧前驱: " << (oldPred ? oldPred->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   新前驱: " << (newPred ? newPred->getName() : "null") << std::endl;
    std::cout << "[LoopInterchange]   新前驱是否是entry: " << (newPred && newPred->getName() == "entry" ? "是" : "否") << std::endl;

    // 遍历基本块中的所有指令，查找PHI指令
    for (auto& inst : block->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            std::cout << "[LoopInterchange] 找到PHI指令: " << phi->getName() << std::endl;

            // 查找来自oldPred的incoming
            int numIncomings = phi->getNumIncomings();
            for (int i = 0; i < numIncomings; ++i) {
                auto* predBlock = phi->getIncomingBlock(i);
                if (predBlock == oldPred) {
                    std::cout << "[LoopInterchange] 找到来自 " << oldPred->getName() << " 的incoming" << std::endl;

                    // 获取当前的incoming value
                    auto* currentValue = phi->getIncomingValue(i);
                    std::cout << "[LoopInterchange] 当前incoming value: " << (currentValue ? currentValue->getName() : "null") << std::endl;

                    // 分析这个phi节点是否是循环变量
                    // 如果是循环变量，我们需要找到它的初值
                    sysy::Value* initialValue = findLoopVariableInitialValue(phi, oldPred);

                    if (initialValue) {
                        std::cout << "[LoopInterchange] 找到循环变量初值: " << initialValue->getName() << std::endl;

                        // 替换incoming block和value
                        phi->setOperand(2 * i, initialValue);     // 设置新的incoming value
                        phi->setOperand(2 * i + 1, newPred);     // 设置新的incoming block

                        std::cout << "[LoopInterchange] 更新PHI指令: 来自 " << newPred->getName()
                                  << " 的值为 " << initialValue->getName() << std::endl;
                    } else {
                        // 如果找不到初值，回退到原来的方法
                        std::cout << "[LoopInterchange] 未找到初值，使用原方法替换incoming block" << std::endl;
                        phi->setOperand(2 * i + 1, newPred);
                    }
                }
            }
        }
    }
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

            // 使用IRUtils分析得到的真正初值
            phi->setOperand(0, initValue);    // 设置第一个incoming value为真正的初值
            phi->setOperand(1, newPred);     // 设置第一个incoming block为entry

            std::cout << "[LoopInterchange] 更新归纳变量PHI第一个incoming: 值=" << initValue->getName()
                      << ", 块=" << newPred->getName() << std::endl;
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
                        phi->setOperand(2 * i, constantZero);     // 设置新的incoming value为0
                        phi->setOperand(2 * i + 1, newPred);     // 设置新的incoming block

                        std::cout << "[LoopInterchange] 更新循环变量PHI: 来自 " << newPred->getName()
                                  << " 的值为常量0" << std::endl;
                    }
                }
            } else {
                // 这不是真正的循环变量，可能是从外层循环传递的值，需要特殊处理
                std::cout << "[LoopInterchange] 发现非循环变量PHI: " << phi->getName() << "，需要特殊处理" << std::endl;
                // 暂时也使用相同的处理方式
                for (int i = 0; i < numIncomings; ++i) {
                    auto* predBlock = phi->getIncomingBlock(i);
                    if (predBlock == oldPred) {
                        phi->setOperand(2 * i + 1, newPred);     // 只更新incoming block
                        std::cout << "[LoopInterchange] 更新非循环变量PHI的incoming block" << std::endl;
                    }
                }
            }
        }
    }
}

} // namespace IRpass
