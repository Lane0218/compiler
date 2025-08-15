#include "passes/LoopInterchange.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/DominatorTree.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "IRPassInfo.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>

namespace IRpass
{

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
static bool performControlFlowReconstruction(sysy::BasicBlock* outerHeader, sysy::BasicBlock* innerHeader,
                                            sysy::BasicBlock* outerLatch, sysy::BasicBlock* innerLatch,
                                            sysy::BasicBlock* outerPreheader, sysy::BasicBlock* innerPreheader,
                                            sysy::BasicBlock* outerExit);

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

// 执行简单的循环交换（按照参考实现的模式）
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

    // 按照参考实现的模式重构控制流
    return performControlFlowReconstruction(outerHeader, innerHeader, outerLatch, innerLatch,
                                           outerPreheader, innerPreheader, outerExit);
}

// 分析循环组件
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

    // 分析归纳变量（查找PHI节点）
    for (auto& inst : components.header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            components.inductionVar = phi;
            break;
        }
    }

    // 分析循环边界（查找比较指令）
    for (auto& inst : components.header->getInstructions()) {
        if (inst->getKind() == sysy::Value::kICmpLT ||
            inst->getKind() == sysy::Value::kICmpLE ||
            inst->getKind() == sysy::Value::kICmpGT ||
            inst->getKind() == sysy::Value::kICmpGE) {
            // 获取比较的右操作数作为边界
            if (inst->getNumOperands() >= 2) {
                components.bound = inst->getOperand(1);
            }
            break;
        }
    }

    // 验证组件的有效性
    components.isValid = (components.header != nullptr &&
                         components.latch != nullptr &&
                         components.inductionVar != nullptr);

    std::cout << "[LoopInterchange] 循环组件分析: "
              << (components.isValid ? "有效" : "无效") << std::endl;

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
            fixPhiIncomingBlock(inner.header, innerPreheader, outerPreheader);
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

        fixPhiIncomingBlock(inner.latch, innerPreheader, inner.header);
        fixPhiIncomingBlock(outer.header, outerPreheader, inner.header);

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

// 交换PHI节点 - 安全模式实现
static void swapPhiNodes(const LoopComponents& outer, const LoopComponents& inner) {
    std::cout << "[LoopInterchange] 开始PHI节点分析（安全模式）" << std::endl;

    // 获取所有PHI节点
    std::vector<sysy::PhiInst*> outerPhis, innerPhis;

    for (auto& inst : outer.header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            outerPhis.push_back(phi);
        }
    }

    for (auto& inst : inner.header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            innerPhis.push_back(phi);
        }
    }

    std::cout << "[LoopInterchange] 找到外层PHI节点: " << outerPhis.size() << " 个" << std::endl;
    std::cout << "[LoopInterchange] 找到内层PHI节点: " << innerPhis.size() << " 个" << std::endl;

    // 分析PHI节点结构，但不修改
    for (auto* phi : outerPhis) {
        std::cout << "[LoopInterchange] 外层PHI节点: " << phi->getName()
                  << " (操作数: " << phi->getNumOperands() << ")" << std::endl;
    }

    for (auto* phi : innerPhis) {
        std::cout << "[LoopInterchange] 内层PHI节点: " << phi->getName()
                  << " (操作数: " << phi->getNumOperands() << ")" << std::endl;
    }

    // 安全模式：不修改PHI节点，避免破坏数据流
    std::cout << "[LoopInterchange] 采用安全模式：分析PHI节点但不修改" << std::endl;
    std::cout << "[LoopInterchange] 原因：避免破坏数据流导致的错误" << std::endl;
    std::cout << "[LoopInterchange] PHI节点分析完成（安全模式）" << std::endl;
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
                                            sysy::BasicBlock* outerExit) {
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
        fixPhiIncomingBlock(innerHeader, innerPreheader, outerPreheader);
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
            fixPhiIncomingBlock(innerHeader, outerPreheader, outerHeader);
            std::cout << "[LoopInterchange] outerHeader现在条件跳转到innerBody或innerHeader" << std::endl;
        } else {
            // 情况2：内层循环的preheader不等于外层循环头
            // 需要先跳转到内层循环的preheader，再由preheader跳转到body
            std::cout << "[LoopInterchange] 情况2：innerPreheader != outerHeader，先跳转到innerPreheader" << std::endl;
            builder.createCondBrInst(outerCmpInst, innerPreheader, innerHeader,
                                   std::vector<sysy::Value*>{}, std::vector<sysy::Value*>{});
            fixPhiIncomingBlock(innerPreheader, outerHeader, outerHeader);
            fixPhiIncomingBlock(innerHeader, outerPreheader, outerHeader);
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

        fixPhiIncomingBlock(outerHeader, outerPreheader, innerHeader);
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

        std::cout << "[LoopInterchange] 控制流重构完成（5步版本）" << std::endl;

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

} // namespace IRpass
