/**
 * @file ARMInstructionScheduling.cpp
 * @brief ARM指令调度Pass实现
 *
 * 本文件实现了ARM指令调度Pass，在寄存器分配前对指令进行重排序优化，
 * 以提升指令级并行度和执行效率。
 */

#include "passes/preOpt/ARMInstructionScheduling.h"
#include "ARMInstruction.h"
#include "ARMInstructionSet.h"
#include "Debug.h"
#include <algorithm>
#include <exception>
#include <unordered_map>
#include <unordered_set>

namespace Target
{
namespace ARM
{
    // ============================================================================
    // 主调度流程
    // ============================================================================

    bool ARMInstructionScheduling::runOnFunction(ARMFunction *func)
    {
        Utils::Debug::debug("ARMInstructionScheduling: 开始处理函数 " + (func ? func->getName() : "nullptr"));

        if (!func || func->getExternal())
        {
            return false;
        }

        // 执行控制流分析
        controlFlowInfo = controlFlowAnalyzer.analyze(func);
        if (!controlFlowInfo)
        {
            Utils::Debug::error("ARMInstructionScheduling: 控制流分析失败，继续执行但控制依赖分析将受限");
        }

        bool changed = false;

        // 对每个基本块进行调度
        for (auto &bb : func->getBasicBlocks())
        {
            if (shouldScheduleBlock(bb.get()))
            {
                if (processBasicBlock(bb.get()))
                {
                    changed = true;
                }
            }
        }

        return changed;
    }

    bool ARMInstructionScheduling::processBasicBlock(ARMBasicBlock *block)
    {
        if (!block)
        {
            return false;
        }

        Utils::Debug::debug("ARMInstructionScheduling: 开始List Scheduling - 基本块: " + block->getName());

        // 创建依赖图
        DependencyGraph graph;

        // 分析数据依赖
        Utils::Debug::debug("ARMInstructionScheduling: 开始数据依赖分析");
        analyzeDataDependencies(block, graph);

        // 分析控制依赖
        Utils::Debug::debug("ARMInstructionScheduling: 开始控制依赖分析");
        analyzeControlDependencies(block, graph);

        // 分析内存依赖
        Utils::Debug::debug("ARMInstructionScheduling: 开始内存依赖分析");
        analyzeMemoryDependencies(block, graph);

        // 分析函数调用依赖
        Utils::Debug::debug("ARMInstructionScheduling: 开始函数调用依赖分析");
        analyzeFunctionCallDependencies(block, graph);

        // 执行List Scheduling算法
        Utils::Debug::debug("ARMInstructionScheduling: 开始执行List Scheduling算法");
        bool success = runSchedulingAlgorithm(graph);

        if (success)
        {
            // 应用调度结果到基本块
            bool applySuccess = applySchedulingResults(block, graph);

            if (!applySuccess)
            {
                Utils::Debug::error("ARMInstructionScheduling: 调度结果应用失败 - 基本块: " + block->getName());
                success = false;
            }
        }
        else
        {
            Utils::Debug::error("ARMInstructionScheduling: List Scheduling失败 - 基本块: " + block->getName());
        }

        return success;
    }

    bool ARMInstructionScheduling::runSchedulingAlgorithm(DependencyGraph &graph)
    {

        // 初始化资源使用表
        resourceUsage.clear();
        resourceUsage.resize(maxScheduleTime, std::vector<bool>(static_cast<int>(ARMResourceType::UNKNOWN) + 1, false));
        currentScheduleTime = 0;

        // 重置所有节点的调度状态（内联原resetScheduleState逻辑）
        for (auto &node : graph.getNodes())
        {
            node->reset();
        }

        // 初始化Ready List
        std::vector<ScheduleNode *> readyList = initializeReadyList(graph);

        int scheduledCount = 0;
        int totalNodes = static_cast<int>(graph.getNodes().size());

        // 主调度循环
        while (!readyList.empty() && currentScheduleTime < maxScheduleTime)
        {

            // 选择下一个要调度的节点
            ScheduleNode *selectedNode = selectNextNode(readyList);
            if (!selectedNode)
            {
                Utils::Debug::error("ARMInstructionScheduling: 无法选择节点，调度失败");
                return false;
            }

            // 计算最早可调度时间
            int earliestTime = calculateEarliestTime(selectedNode);
            int scheduleTime = std::max(currentScheduleTime, earliestTime);

            // 检查资源可用性
            if (!isResourceAvailable(selectedNode, scheduleTime))
            {
                // 寻找下一个可用时间
                while (scheduleTime < maxScheduleTime && !isResourceAvailable(selectedNode, scheduleTime))
                {
                    scheduleTime++;
                }

                if (scheduleTime >= maxScheduleTime)
                {
                    Utils::Debug::error("ARMInstructionScheduling: 无法找到可用资源，调度失败");
                    return false;
                }
            }

            // 调度节点
            scheduleNode(selectedNode, scheduleTime);
            scheduledCount++;

            // 更新Ready List
            updateReadyList(readyList, selectedNode);

            // 更新当前时间
            currentScheduleTime = scheduleTime + 1;
        }

        // 检查是否所有节点都被调度
        if (scheduledCount == totalNodes)
        {
            return true;
        }
        else
        {
            Utils::Debug::error("ARMInstructionScheduling: List Scheduling失败，仅调度了 " + std::to_string(scheduledCount) + "/"
                + std::to_string(totalNodes) + " 个节点");
            return false;
        }
    }

    bool ARMInstructionScheduling::applySchedulingResults(ARMBasicBlock *block, DependencyGraph &graph)
    {
        if (!block)
        {
            return false;
        }

        // 1. 获取按调度时间排序的节点
        std::vector<ScheduleNode *> sortedNodes = getSortedScheduledNodes(graph);

        if (sortedNodes.empty())
        {
            return true;
        }

        // 3. 重新排列基本块中的指令序列

        // 获取基本块的指令向量引用
        auto &instructions = block->getInstructions();

        if (instructions.size() != sortedNodes.size())
        {
            Utils::Debug::error("ARMInstructionScheduling: 指令数量不匹配 - 基本块: " + std::to_string(instructions.size())
                + ", 调度节点: " + std::to_string(sortedNodes.size()));
            return false;
        }

        // 创建新的指令序列，按调度顺序排列
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        newInstructions.reserve(sortedNodes.size());

        // 创建指令指针到索引的映射
        std::unordered_map<ARMInstruction *, size_t> instrToIndex;
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            instrToIndex[instructions[i].get()] = i;
        }

        // 按调度顺序重新排列指令
        int reorderedCount = 0; // 统计真正重排的指令数量

        for (size_t i = 0; i < sortedNodes.size(); ++i)
        {
            ScheduleNode *node = sortedNodes[i];
            if (!node || !node->instruction)
            {
                continue;
            }

            // 找到对应的指令在原序列中的位置
            auto it = instrToIndex.find(node->instruction);
            if (it == instrToIndex.end())
            {
                Utils::Debug::error("ARMInstructionScheduling: 无法找到指令在原序列中的位置");
                return false;
            }

            size_t originalIndex = it->second;

            // 只有当新位置与原位置不同时才输出重排信息
            if (i != originalIndex)
            {
                // 获取指令类型的可读名称
                std::string instName = ::ARM::InstructionSet::getOpcodeName(node->instruction->getType());

                Utils::Debug::debug("ARMInstructionScheduling: 重排指令 " + std::to_string(i) + " - " + instName
                    + " (类型:" + std::to_string(static_cast<int>(node->instruction->getType())) + ")"
                    + ", 调度时间: " + std::to_string(node->scheduleTime) + ", 原位置: " + std::to_string(originalIndex));
                reorderedCount++;
            }

            // 移动指令到新序列
            newInstructions.push_back(std::move(instructions[originalIndex]));
        }

        // 输出总结性日志
        if (reorderedCount > 0)
        {
            Utils::Debug::debug("ARMInstructionScheduling: 指令重排完成，共重排了 " + std::to_string(reorderedCount) + " 条指令");
        }
        else
        {
            Utils::Debug::debug("ARMInstructionScheduling: 指令顺序已是最优，无需重排");
        }

        // 4. 更新基本块的指令序列
        try
        {
            // 用新序列替换原序列
            instructions = std::move(newInstructions);
        }
        catch (const std::exception &e)
        {
            Utils::Debug::error("ARMInstructionScheduling: 基本块更新失败: " + std::string(e.what()));
            return false;
        }

        return true;
    }

    // ============================================================================
    // InstructionProperties
    // ============================================================================
    /**
     * @brief 指令属性结构体
     * 包含指令调度所需的所有属性信息
     */
    struct InstructionProperties
    {
        int             latency; // 指令延迟（周期数）
        ARMResourceType resourceType; // 使用的执行单元类型
        int             throughput; // 吞吐量（每周期可发射数量）
        bool            canDualIssue; // 是否支持双发射
        bool            affectsFlags; // 是否影响标志位
        bool            dependsOnFlags; // 是否依赖标志位
        bool            hasSideEffects; // 是否有副作用
        int             typePriority; // 指令类型优先级
    };

    /**
     * @brief 指令属性表
     * 基于ARM Cortex-A53的性能特征定义
     */
    static const std::unordered_map<ARMInstrType, InstructionProperties> INSTRUCTION_PROPS = {
        // 简单整数算术指令 - 1周期，可双发射
        { ARMInstrType::ADD, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::SUB, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::MOV, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::MOVZ, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::MOVK, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::MOVN, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::NEG, { 1, ARMResourceType::INTEGER_ALU0, 2, true, false, false, false, 10 } },
        { ARMInstrType::ADRP, { 1, ARMResourceType::LOAD_STORE, 1, true, false, false, true, 10 } },

        // 比较和条件指令
        { ARMInstrType::CMP, { 1, ARMResourceType::INTEGER_ALU0, 2, true, true, false, true, 8 } },
        { ARMInstrType::FCMP, { 1, ARMResourceType::INTEGER_ALU1, 1, true, true, false, true, 8 } },
        { ARMInstrType::CSET, { 1, ARMResourceType::INTEGER_ALU0, 1, false, false, true, false, 10 } },

        // 乘法和除法指令 - 高延迟，不可双发射
        { ARMInstrType::MUL, { 2, ARMResourceType::INTEGER_MUL, 1, false, false, false, false, 50 } },
        { ARMInstrType::SDIV, { 19, ARMResourceType::INTEGER_MUL, 1, false, false, false, false, 100 } },

        // 内存访问指令 - 2周期延迟，有副作用
        { ARMInstrType::LDR, { 2, ARMResourceType::LOAD_STORE, 1, true, false, false, true, 30 } },
        { ARMInstrType::STR, { 1, ARMResourceType::LOAD_STORE, 1, true, false, false, true, 5 } },
        { ARMInstrType::LDP, { 2, ARMResourceType::LOAD_STORE, 1, false, false, false, true, 30 } },
        { ARMInstrType::STP, { 1, ARMResourceType::LOAD_STORE, 1, false, false, false, true, 5 } },

        // 分支指令 - 最低优先级，有副作用
        { ARMInstrType::B, { 1, ARMResourceType::BRANCH, 1, false, false, false, true, 1 } },
        { ARMInstrType::BCOND, { 1, ARMResourceType::BRANCH, 1, false, false, true, true, 1 } },
        { ARMInstrType::BL, { 1, ARMResourceType::BRANCH, 1, false, false, false, true, 1 } },
        { ARMInstrType::RET, { 1, ARMResourceType::BRANCH, 1, false, false, false, true, 1 } },
        { ARMInstrType::CBZ, { 1, ARMResourceType::BRANCH, 1, false, false, false, true, 1 } },
        { ARMInstrType::CBNZ, { 1, ARMResourceType::BRANCH, 1, false, false, false, true, 1 } },

        // NEON/SIMD指令
        { ARMInstrType::LD1, { 2, ARMResourceType::NEON_SIMD, 1, true, false, false, true, 30 } },
        { ARMInstrType::ST1, { 1, ARMResourceType::NEON_SIMD, 1, true, false, false, true, 5 } },
        { ARMInstrType::VFADD, { 3, ARMResourceType::NEON_SIMD, 1, true, false, false, false, 20 } },
        { ARMInstrType::VFSUB, { 3, ARMResourceType::NEON_SIMD, 1, true, false, false, false, 20 } },
        { ARMInstrType::VFMUL, { 4, ARMResourceType::NEON_SIMD, 1, true, false, false, false, 20 } },
        { ARMInstrType::VFDIV, { 10, ARMResourceType::NEON_SIMD, 1, false, false, false, false, 20 } },

        // 浮点指令 - 使用浮点单元（映射到ALU1）
        { ARMInstrType::FADD, { 2, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FSUB, { 2, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FMUL, { 3, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FDIV, { 8, ARMResourceType::INTEGER_ALU1, 1, false, false, false, false, 20 } },
        { ARMInstrType::FMOV, { 2, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FABS, { 2, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FNEG, { 2, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FCVT, { 3, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::SCVTF, { 3, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
        { ARMInstrType::FCVTZS, { 3, ARMResourceType::INTEGER_ALU1, 1, true, false, false, false, 20 } },
    };

    /**
     * @brief 获取指令属性
     * @param type 指令类型
     * @return 指令属性引用，如果未找到则报错
     */
    inline const InstructionProperties &getProps(ARMInstrType type)
    {
        auto it = INSTRUCTION_PROPS.find(type);
        if (it != INSTRUCTION_PROPS.end())
        {
            return it->second;
        }

        // 未定义的指令类型，报错并返回默认值
        Utils::Debug::error("ARMInstructionScheduling: 未定义的指令类型: " + std::to_string(static_cast<int>(type)));
    }

    // ============================================================================
    // ScheduleNode
    // ============================================================================

    int ScheduleNode::calculatePathToEnd() const
    {
        if (successors.empty())
        {
            return latency;
        }

        int maxPath = 0;
        for (const ScheduleNode *succ : successors)
        {
            maxPath = std::max(maxPath, succ->calculatePathToEnd());
        }

        return latency + maxPath;
    }

    // ============================================================================
    // DependencyGraph
    // ============================================================================

    DependencyGraph::~DependencyGraph()
    {
        clear();
    }

    ScheduleNode *DependencyGraph::addNode(ARMInstruction *inst)
    {
        if (!inst)
        {
            return nullptr;
        }

        // 检查是否已存在
        auto it = instToNode.find(inst);
        if (it != instToNode.end())
        {
            return it->second;
        }

        // 创建新节点
        auto          node = std::make_unique<ScheduleNode>(inst);
        ScheduleNode *nodePtr = node.get();

        nodes.push_back(std::move(node));
        instToNode[inst] = nodePtr;

        return nodePtr;
    }

    void DependencyGraph::addDependency(ScheduleNode *producer, ScheduleNode *consumer, DependencyType type, int latency)
    {
        if (!producer || !consumer)
        {
            return;
        }

        // 检查是否已存在相同的依赖关系
        for (const auto &dep : dependencies)
        {
            if (dep.producer == producer && dep.consumer == consumer && dep.type == type)
            {
                return; // 避免重复依赖
            }
        }

        // 添加依赖关系
        dependencies.emplace_back(producer, consumer, type, latency);

        // 更新节点的前驱后继关系
        producer->successors.push_back(consumer);
        consumer->predecessors.push_back(producer);

        // 更新依赖统计
        switch (type)
        {
        case DependencyType::DATA_RAW:
        case DependencyType::DATA_WAR:
        case DependencyType::DATA_WAW:
            consumer->numDataDeps++;
            break;
        case DependencyType::MEMORY:
            consumer->numMemoryDeps++;
            break;
        case DependencyType::CONTROL:
            consumer->numControlDeps++;
            break;
        default:
            break;
        }

        // 使缓存失效
        criticalPathValid = false;
        cachedCriticalPath = -1;
    }

    ScheduleNode *DependencyGraph::getNode(ARMInstruction *inst) const
    {
        auto it = instToNode.find(inst);
        return (it != instToNode.end()) ? it->second : nullptr;
    }

    void DependencyGraph::clear()
    {
        nodes.clear();
        dependencies.clear();
        instToNode.clear();
        criticalPathValid = false;
        cachedCriticalPath = -1;
    }

    int DependencyGraph::calculateCriticalPathLength(ScheduleNode *node) const
    {
        if (!node)
        {
            return 0;
        }

        // 使用动态规划计算关键路径
        static std::unordered_map<ScheduleNode *, int> memo;

        auto it = memo.find(node);
        if (it != memo.end())
        {
            return it->second;
        }

        int maxPath = node->latency;
        for (ScheduleNode *successor : node->successors)
        {
            maxPath = std::max(maxPath, node->latency + calculateCriticalPathLength(successor));
        }

        memo[node] = maxPath;
        return maxPath;
    }

    bool DependencyGraph::hasCycleDFS(
        ScheduleNode *node, std::unordered_set<ScheduleNode *> &visited, std::unordered_set<ScheduleNode *> &recursionStack) const
    {
        visited.insert(node);
        recursionStack.insert(node);

        for (ScheduleNode *successor : node->successors)
        {
            if (recursionStack.find(successor) != recursionStack.end())
            {
                return true; // 发现环
            }

            if (visited.find(successor) == visited.end())
            {
                if (hasCycleDFS(successor, visited, recursionStack))
                {
                    return true;
                }
            }
        }

        recursionStack.erase(node);
        return false;
    }

    // ============================================================================
    // 依赖分析：数据依赖
    // ============================================================================

    void ARMInstructionScheduling::analyzeDataDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        if (!bb)
        {
            return;
        }

        const auto &instructions = bb->getInstructions();

        // 为每条指令创建节点
        std::vector<ScheduleNode *> nodes;
        for (const auto &inst : instructions)
        {
            ScheduleNode *node = graph.addNode(inst.get());
            if (node)
            {
                nodes.push_back(node);
                // 设置节点属性
                node->latency = inst.get() ? getProps(inst.get()->getType()).latency : 1;
                node->resourceType = inst.get() ? getProps(inst.get()->getType()).resourceType : ARMResourceType::INTEGER_ALU0;
                node->canDualIssue = inst.get() ? getProps(inst.get()->getType()).canDualIssue : false;
            }
        }

        // 分析指令间的数据依赖
        int dependencyCount = 0;
        for (size_t i = 0; i < nodes.size(); ++i)
        {
            for (size_t j = i + 1; j < nodes.size(); ++j)
            {
                DependencyType depType = checkDataDependency(nodes[i]->instruction, nodes[j]->instruction);

                if (depType == DependencyType::DATA_RAW || depType == DependencyType::DATA_WAR || depType == DependencyType::DATA_WAW)
                {

                    // 计算依赖延迟
                    int depLatency = 0;
                    if (depType == DependencyType::DATA_RAW)
                    {
                        depLatency = nodes[i]->latency; // RAW依赖需要等待前一条指令完成
                    }

                    graph.addDependency(nodes[i], nodes[j], depType, depLatency);
                    dependencyCount++;
                }
            }
        }
    }

    std::unordered_set<int> ARMInstructionScheduling::getDefinedRegisters(ARMInstruction *inst) const
    {
        std::unordered_set<int> definedRegs;

        if (!inst)
        {
            return definedRegs;
        }

        // 根据ARM指令的特点，通常第一个操作数是目标寄存器（定义）
        const auto &operands = inst->getOperands();

        switch (inst->getType())
        {
        // 1. 核心整数指令 - 第一个操作数是目标寄存器
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
        case ARMInstrType::NEG:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // 数据移动指令 - 第一个操作数是目标寄存器
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // Load指令 - 第一个操作数是目标寄存器
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);

                // LDP指令定义两个寄存器
                if (inst->getType() == ARMInstrType::LDP && operands.size() > 1 && operands[1].isRegister())
                {
                    int regNum2 = static_cast<int>(operands[1].getValue());
                    definedRegs.insert(regNum2);
                }
            }
            break;

        // 条件设置指令 - 第一个操作数是目标寄存器
        case ARMInstrType::CSET:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // 地址计算指令 - 第一个操作数是目标寄存器
        case ARMInstrType::ADRP:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // 浮点指令 - 第一个操作数是目标寄存器
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // NEON向量指令 - 第一个操作数是目标寄存器
        case ARMInstrType::LD1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
            }
            break;

        // Store指令 - 不定义寄存器
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::ST1:
            break;

        // 比较指令 - 定义标志位（这里简化处理）
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            // 标志位用特殊编号表示，这里暂时不处理
            break;

        // 分支指令 - 通常不定义寄存器
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::RET:
            break;

        // 函数调用指令 - 定义返回值寄存器和链接寄存器
        case ARMInstrType::BL:
            // 这里可以添加链接寄存器(X30)和返回值寄存器(X0)的处理
            // 为了简化，暂时不处理
            break;

        default:
            Utils::Debug::error(
                "ARMInstructionScheduling: 未识别的指令类型在getDefinedRegisters: " + std::to_string(static_cast<int>(inst->getType())));
            break;
        }

        return definedRegs;
    }

    std::unordered_set<int> ARMInstructionScheduling::getUsedRegisters(ARMInstruction *inst) const
    {
        std::unordered_set<int> usedRegs;

        if (!inst)
        {
            return usedRegs;
        }

        const auto &operands = inst->getOperands();

        switch (inst->getType())
        {
        // 1. 核心整数指令 - 除第一个操作数外，其他寄存器操作数都是使用
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
            for (size_t i = 1; i < operands.size(); ++i)
            {
                if (operands[i].isRegister())
                {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        // NEG指令 - 使用第二个操作数
        case ARMInstrType::NEG:
            if (operands.size() > 1 && operands[1].isRegister())
            {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
            }
            break;

        // 数据移动指令 - 第二个操作数是源
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
            if (operands.size() > 1 && operands[1].isRegister())
            {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
            }
            break;

        // Load指令 - 地址寄存器是使用
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
            for (size_t i = 1; i < operands.size(); ++i)
            {
                if (operands[i].isRegister())
                {
                    // 直接的寄存器操作数
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                }
                else if (operands[i].isMemory())
                {
                    // 内存操作数，提取基址寄存器
                    int baseReg = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(baseReg);
                }
            }
            break;

        // Store指令 - 所有寄存器操作数都是使用
        case ARMInstrType::STR:
        case ARMInstrType::STP:
            Utils::Debug::debug("ARMInstructionScheduling: 分析STR/STP指令的使用寄存器");
            for (size_t i = 0; i < operands.size(); ++i)
            {
                const auto &operand = operands[i];
                if (operand.isRegister())
                {
                    // 直接的寄存器操作数
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: STR操作数[" + std::to_string(i) +
                        "] - 寄存器: vreg" + std::to_string(regNum));
                }
                else if (operand.isMemory())
                {
                    // 内存操作数，提取基址寄存器
                    int baseReg = static_cast<int>(operand.getValue());
                    int offset = operand.getOffset();
                    usedRegs.insert(baseReg);
                    Utils::Debug::debug("ARMInstructionScheduling: STR操作数[" + std::to_string(i) +
                        "] - 内存: [vreg" + std::to_string(baseReg) + ", #" + std::to_string(offset) + "]");

                    // 关键问题：这里可能遗漏了偏移寄存器！
                    // ARMOperand的内存操作数只存储了基址寄存器和立即数偏移
                    // 但是对于 [base, offset_reg] 这样的寻址，offset_reg信息可能丢失
                }
                else
                {
                    Utils::Debug::debug("ARMInstructionScheduling: STR操作数[" + std::to_string(i) +
                        "] - 其他类型: " + std::to_string(static_cast<int>(operand.getType())));
                }
            }
            break;

        // 条件设置指令 - 不使用寄存器（基于标志位）
        case ARMInstrType::CSET:
            break;

        // 地址计算指令 - 不使用寄存器（基于PC）
        case ARMInstrType::ADRP:
            break;

        // 浮点算术指令 - 除第一个操作数外，其他寄存器操作数都是使用
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
            for (size_t i = 1; i < operands.size(); ++i)
            {
                if (operands[i].isRegister())
                {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        // 浮点单操作数指令 - 使用第二个操作数
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            if (operands.size() > 1 && operands[1].isRegister())
            {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
            }
            break;

        // NEON向量指令
        case ARMInstrType::LD1:
            // LD1使用地址寄存器
            for (size_t i = 1; i < operands.size(); ++i)
            {
                if (operands[i].isRegister())
                {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        case ARMInstrType::ST1:
            // ST1使用所有寄存器操作数
            for (const auto &operand : operands)
            {
                if (operand.isRegister())
                {
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            // 向量算术指令使用除第一个操作数外的所有寄存器
            for (size_t i = 1; i < operands.size(); ++i)
            {
                if (operands[i].isRegister())
                {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        // 比较指令 - 所有寄存器操作数都是使用
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            for (const auto &operand : operands)
            {
                if (operand.isRegister())
                {
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                }
            }
            break;

        // 无条件分支指令 - 通常不使用寄存器
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
            break;

        // 条件分支指令 - 使用第一个操作数作为条件寄存器
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            if (!operands.empty() && operands[0].isRegister())
            {
                int regNum = static_cast<int>(operands[0].getValue());
                usedRegs.insert(regNum);
            }
            break;

        default:
            Utils::Debug::error("ARMInstructionScheduling: 未识别的指令类型在getUsedRegisters: " + std::to_string(static_cast<int>(inst->getType())));
            break;
        }

        return usedRegs;
    }

    DependencyType ARMInstructionScheduling::checkDataDependency(ARMInstruction *inst1, ARMInstruction *inst2) const
    {
        if (!inst1 || !inst2)
        {
            return DependencyType::RESOURCE; // 返回一个默认值表示无依赖
        }

        auto def1 = getDefinedRegisters(inst1);
        auto use1 = getUsedRegisters(inst1);
        auto def2 = getDefinedRegisters(inst2);
        auto use2 = getUsedRegisters(inst2);

        // 添加详细的debug信息
        std::string inst1_name = ::ARM::InstructionSet::getOpcodeName(inst1->getType());
        std::string inst2_name = ::ARM::InstructionSet::getOpcodeName(inst2->getType());

        Utils::Debug::debug("ARMInstructionScheduling: 检查数据依赖 " + inst1_name + " -> " + inst2_name);

        // 输出定义和使用的寄存器
        std::string def1_str = "def1: {";
        for (int reg : def1) def1_str += "vreg" + std::to_string(reg) + " ";
        def1_str += "}";

        std::string use1_str = "use1: {";
        for (int reg : use1) use1_str += "vreg" + std::to_string(reg) + " ";
        use1_str += "}";

        std::string def2_str = "def2: {";
        for (int reg : def2) def2_str += "vreg" + std::to_string(reg) + " ";
        def2_str += "}";

        std::string use2_str = "use2: {";
        for (int reg : use2) use2_str += "vreg" + std::to_string(reg) + " ";
        use2_str += "}";

        Utils::Debug::debug("ARMInstructionScheduling: " + def1_str + " " + use1_str);
        Utils::Debug::debug("ARMInstructionScheduling: " + def2_str + " " + use2_str);

        // 检查RAW依赖 (Read After Write) - 真依赖
        for (int reg : def1)
        {
            if (use2.find(reg) != use2.end())
            {
                Utils::Debug::debug("ARMInstructionScheduling: 发现RAW依赖 - vreg" + std::to_string(reg) +
                    " 由 " + inst1_name + " 定义，被 " + inst2_name + " 使用");
                return DependencyType::DATA_RAW;
            }
        }

        // 检查WAR依赖 (Write After Read) - 反依赖
        for (int reg : use1)
        {
            if (def2.find(reg) != def2.end())
            {
                Utils::Debug::debug("ARMInstructionScheduling: 发现WAR依赖 - vreg" + std::to_string(reg) +
                    " 被 " + inst1_name + " 使用，由 " + inst2_name + " 定义");
                return DependencyType::DATA_WAR;
            }
        }

        // 检查WAW依赖 (Write After Write) - 输出依赖
        for (int reg : def1)
        {
            if (def2.find(reg) != def2.end())
            {
                Utils::Debug::debug("ARMInstructionScheduling: 发现WAW依赖 - vreg" + std::to_string(reg) +
                    " 被 " + inst1_name + " 和 " + inst2_name + " 都定义");
                return DependencyType::DATA_WAW;
            }
        }

        Utils::Debug::debug("ARMInstructionScheduling: 未发现数据依赖 " + inst1_name + " -> " + inst2_name);
        return DependencyType::RESOURCE; // 表示无数据依赖
    }

    // ============================================================================
    // 依赖分析：控制依赖
    // ============================================================================

    void ARMInstructionScheduling::analyzeControlDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        if (!bb)
        {
            return;
        }

        const auto &instructions = bb->getInstructions();

        int controlDependencyCount = 0;

        // 1. 分析标志位依赖（CMP -> 条件指令）
        controlDependencyCount += analyzeConditionCodeDependencies(bb, graph);

        // 2. 分析分支指令的控制依赖
        controlDependencyCount += analyzeBranchControlDependencies(bb, graph);

        // 3. 利用控制流分析的结果进行更精确的控制依赖分析
        if (controlFlowInfo)
        {
            controlDependencyCount += analyzeControlFlowDependencies(bb, graph);
        }
    }

    int ARMInstructionScheduling::analyzeConditionCodeDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        const auto &instructions = bb->getInstructions();
        int         dependencyCount = 0;

        // 查找影响标志位的指令和依赖标志位的指令
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            ARMInstruction *inst1 = instructions[i].get();
            if (!inst1 || !getProps(inst1->getType()).affectsFlags)
            {
                continue;
            }

            ScheduleNode *producer = graph.getNode(inst1);
            if (!producer)
            {
                continue;
            }

            // 查找后续依赖标志位的指令
            for (size_t j = i + 1; j < instructions.size(); ++j)
            {
                ARMInstruction *inst2 = instructions[j].get();
                if (!inst2 || !getProps(inst2->getType()).dependsOnFlags)
                {
                    continue;
                }

                ScheduleNode *consumer = graph.getNode(inst2);
                if (!consumer)
                {
                    continue;
                }

                // 添加控制依赖
                graph.addDependency(producer, consumer, DependencyType::CONTROL, 1);
                dependencyCount++;

                Utils::Debug::debug("ARMInstructionScheduling: 添加条件码依赖 - 生产者类型: " + std::to_string(static_cast<int>(inst1->getType()))
                    + ", 消费者类型: " + std::to_string(static_cast<int>(inst2->getType())));

                // 标志位依赖通常只影响下一个条件指令
                break;
            }
        }

        return dependencyCount;
    }

    int ARMInstructionScheduling::analyzeBranchControlDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        const auto &instructions = bb->getInstructions();
        int         dependencyCount = 0;

        // 分析分支指令的控制依赖
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            ARMInstruction *inst = instructions[i].get();
            if (!::ARM::InstructionSet::isControlFlow(static_cast<::ARM::Opcode>(inst->getType())))
            {
                continue;
            }

            ScheduleNode *branchNode = graph.getNode(inst);
            if (!branchNode)
            {
                continue;
            }

            // 简单而优雅的规则：分支指令必须按照其在基本块中的原始顺序执行
            // 这是因为分支指令的重排可能改变程序的控制流语义
            for (size_t j = i + 1; j < instructions.size(); ++j)
            {
                ARMInstruction *laterInst = instructions[j].get();
                ScheduleNode   *laterNode = graph.getNode(laterInst);

                if (laterNode)
                {
                    graph.addDependency(branchNode, laterNode, DependencyType::CONTROL, 0);
                    dependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加分支控制依赖 - " + std::to_string(static_cast<int>(inst->getType())) + " → "
                        + std::to_string(static_cast<int>(laterInst->getType())));
                }
            }
        }

        return dependencyCount;
    }

    int ARMInstructionScheduling::analyzeControlFlowDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        if (!controlFlowInfo)
        {
            return 0;
        }

        int         dependencyCount = 0;
        const auto &instructions = bb->getInstructions();

        // 利用控制流分析的结果
        const auto &blockInfo = controlFlowInfo->getBlockInfo(bb);

        // 1. 基于执行频率的调度约束
        if (blockInfo.executionFrequency > 1.0)
        {

            // 高频基本块中，减少投机性重排，优先保证正确性
            dependencyCount += addConservativeSchedulingConstraints(bb, graph);
        }

        // 2. 循环相关的调度约束
        if (blockInfo.loopNestingLevel > 0)
        {

            dependencyCount += addLoopSchedulingConstraints(bb, graph, blockInfo);
        }

        // 3. 循环头的特殊约束
        if (blockInfo.isLoopHeader)
        {
            dependencyCount += addLoopHeaderConstraints(bb, graph);
        }

        // 4. 基于前驱后继关系的约束
        dependencyCount += addSuccessorBasedConstraints(bb, graph, blockInfo);

        return dependencyCount;
    }

    int ARMInstructionScheduling::addConservativeSchedulingConstraints(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        const auto &instructions = bb->getInstructions();
        int         dependencyCount = 0;

        // 在高频基本块中，对所有可能有副作用的指令添加顺序依赖
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            for (size_t j = i + 1; j < instructions.size(); ++j)
            {
                ARMInstruction *inst1 = instructions[i].get();
                ARMInstruction *inst2 = instructions[j].get();

                // 如果任一指令可能有副作用，添加依赖
                if ((inst1 && getProps(inst1->getType()).hasSideEffects) || (inst2 && getProps(inst2->getType()).hasSideEffects))
                {
                    ScheduleNode *node1 = graph.getNode(inst1);
                    ScheduleNode *node2 = graph.getNode(inst2);

                    if (node1 && node2)
                    {
                        graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                        dependencyCount++;

                        Utils::Debug::debug("ARMInstructionScheduling: 添加保守约束 - 指令" + std::to_string(i) + " -> 指令" + std::to_string(j));
                    }
                }
            }
        }

        return dependencyCount;
    }

    int ARMInstructionScheduling::addLoopSchedulingConstraints(ARMBasicBlock *bb, DependencyGraph &graph, const Analysis::BlockCFGInfo &blockInfo)
    {
        const auto &instructions = bb->getInstructions();
        int         dependencyCount = 0;

        // 在循环中，内存操作需要更保守的调度
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            for (size_t j = i + 1; j < instructions.size(); ++j)
            {
                ARMInstruction *inst1 = instructions[i].get();
                ARMInstruction *inst2 = instructions[j].get();

                // 循环中的内存操作保持顺序
                if (::ARM::InstructionSet::isMemoryOperation(static_cast<::ARM::Opcode>(inst1->getType()))
                    && ::ARM::InstructionSet::isMemoryOperation(static_cast<::ARM::Opcode>(inst2->getType())))
                {
                    ScheduleNode *node1 = graph.getNode(inst1);
                    ScheduleNode *node2 = graph.getNode(inst2);

                    if (node1 && node2)
                    {
                        graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                        dependencyCount++;
                    }
                }

                // 深度嵌套循环中，所有指令都保持相对顺序
                if (blockInfo.loopNestingLevel >= 2)
                {
                    ScheduleNode *node1 = graph.getNode(inst1);
                    ScheduleNode *node2 = graph.getNode(inst2);

                    if (node1 && node2)
                    {
                        graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                        dependencyCount++;
                    }
                }
            }
        }

        return dependencyCount;
    }

    int ARMInstructionScheduling::addLoopHeaderConstraints(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        const auto &instructions = bb->getInstructions();
        int         dependencyCount = 0;

        // 循环头中的分支指令必须最后执行
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            ARMInstruction *inst = instructions[i].get();
            if (::ARM::InstructionSet::isControlFlow(static_cast<::ARM::Opcode>(inst->getType())))
            {
                ScheduleNode *branchNode = graph.getNode(inst);
                if (!branchNode)
                    continue;

                // 所有非分支指令必须在分支指令之前执行
                for (size_t j = 0; j < instructions.size(); ++j)
                {
                    if (i == j)
                        continue;

                    ARMInstruction *otherInst = instructions[j].get();
                    if (!::ARM::InstructionSet::isControlFlow(static_cast<::ARM::Opcode>(otherInst->getType())))
                    {
                        ScheduleNode *otherNode = graph.getNode(otherInst);
                        if (otherNode)
                        {
                            graph.addDependency(otherNode, branchNode, DependencyType::CONTROL, 0);
                            dependencyCount++;

                            Utils::Debug::debug("ARMInstructionScheduling: 添加循环头分支约束");
                        }
                    }
                }
            }
        }

        return dependencyCount;
    }

    int ARMInstructionScheduling::addSuccessorBasedConstraints(ARMBasicBlock *bb, DependencyGraph &graph, const Analysis::BlockCFGInfo &blockInfo)
    {
        int dependencyCount = 0;

        // 如果基本块有多个后继，说明有分支，需要保守调度
        if (blockInfo.successors.size() > 1)
        {

            const auto &instructions = bb->getInstructions();

            // 在有分支的基本块中，确保条件设置指令在分支指令之前
            for (size_t i = 0; i < instructions.size(); ++i)
            {
                ARMInstruction *inst1 = instructions[i].get();
                if (inst1 && getProps(inst1->getType()).affectsFlags)
                {
                    ScheduleNode *producer = graph.getNode(inst1);
                    if (!producer)
                        continue;

                    // 查找后续的分支指令
                    for (size_t j = i + 1; j < instructions.size(); ++j)
                    {
                        ARMInstruction *inst2 = instructions[j].get();
                        if (::ARM::InstructionSet::isControlFlow(static_cast<::ARM::Opcode>(inst2->getType())))
                        {
                            ScheduleNode *consumer = graph.getNode(inst2);
                            if (consumer)
                            {
                                graph.addDependency(producer, consumer, DependencyType::CONTROL, 1);
                                dependencyCount++;

                                Utils::Debug::debug("ARMInstructionScheduling: 添加分支条件依赖");
                            }
                        }
                    }
                }
            }
        }

        return dependencyCount;
    }

    // ============================================================================
    // 依赖分析：内存依赖
    // ============================================================================

    void ARMInstructionScheduling::analyzeMemoryDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        if (!bb)
        {
            return;
        }

        const auto &instructions = bb->getInstructions();
        ARMFunction *func = bb->getParent();

        // 收集所有内存指令及其访问信息
        std::vector<std::tuple<size_t, ScheduleNode *, MemoryAccessInfo>> memoryInstructions;

        for (size_t i = 0; i < instructions.size(); ++i)
        {
            ARMInstruction *inst = instructions[i].get();
            if (::ARM::InstructionSet::isMemoryOperation(static_cast<::ARM::Opcode>(inst->getType())))
            {
                ScheduleNode *node = graph.getNode(inst);
                if (node)
                {
                    MemoryAccessInfo memInfo = extractMemoryInfo(inst, func);
                    memoryInstructions.emplace_back(i, node, memInfo);
                }
            }
        }

        int realDependencies = 0;
        int eliminatedDependencies = 0;
        int totalPairs = 0;

        // 精确的内存依赖分析
        for (size_t i = 0; i < memoryInstructions.size(); ++i)
        {
            for (size_t j = i + 1; j < memoryInstructions.size(); ++j)
            {
                auto [idx1, node1, memInfo1] = memoryInstructions[i];
                auto [idx2, node2, memInfo2] = memoryInstructions[j];
                totalPairs++;

                ARMInstruction *inst1 = instructions[idx1].get();
                ARMInstruction *inst2 = instructions[idx2].get();

                bool isStore1 = (inst1->getType() == ARMInstrType::STR || inst1->getType() == ARMInstrType::STP);
                bool isStore2 = (inst2->getType() == ARMInstrType::STR || inst2->getType() == ARMInstrType::STP);
                bool isLoad1 = (inst1->getType() == ARMInstrType::LDR || inst1->getType() == ARMInstrType::LDP);
                bool isLoad2 = (inst2->getType() == ARMInstrType::LDR || inst2->getType() == ARMInstrType::LDP);

                // 使用改进的精确别名分析（针对数组访问做特殊处理）
                bool mayAlias = analyzeMemoryAlias(memInfo1, memInfo2);

                if (!mayAlias)
                {
                    eliminatedDependencies++;
                    Utils::Debug::debug("ARMInstructionScheduling: 消除假依赖 - 指令" +
                        std::to_string(idx1) + " 和 " + std::to_string(idx2) + " 不别名");
                    continue; // 不别名，跳过依赖添加
                }

                // 确定是否需要依赖
                bool           needsDependency = false;
                DependencyType depType = DependencyType::MEMORY;

                if (isStore1 && isLoad2)
                {
                    // Store -> Load: RAW依赖
                    needsDependency = true;
                }
                else if (isLoad1 && isStore2)
                {
                    // Load -> Store: WAR依赖
                    needsDependency = true;
                }
                else if (isStore1 && isStore2)
                {
                    // Store -> Store: WAW依赖
                    needsDependency = true;
                }
                // Load -> Load: 通常不需要依赖

                if (needsDependency)
                {
                    graph.addDependency(node1, node2, depType, 0);
                    realDependencies++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加真实内存依赖 - 指令" +
                        std::to_string(idx1) + "(" + std::to_string(static_cast<int>(inst1->getType())) +
                        ") -> 指令" + std::to_string(idx2) + "(" +
                        std::to_string(static_cast<int>(inst2->getType())) + ")");
                }
            }
        }

        // 输出统计信息
        Utils::Debug::debug("ARMInstructionScheduling: 内存依赖分析完成 - 总指令对:" +
            std::to_string(totalPairs) + ", 真实依赖:" + std::to_string(realDependencies) +
            ", 消除假依赖:" + std::to_string(eliminatedDependencies) +
            " (消除率:" + std::to_string(totalPairs > 0 ? (eliminatedDependencies * 100 / totalPairs) : 0) + "%)");
    }

    // ============================================================================
    // 依赖分析：函数调用依赖
    // ============================================================================

    void ARMInstructionScheduling::analyzeFunctionCallDependencies(ARMBasicBlock *bb, DependencyGraph &graph)
    {
        if (!bb)
        {
            return;
        }

        const auto &instructions = bb->getInstructions();

        int callDependencyCount = 0;

        // 查找函数调用指令
        for (size_t i = 0; i < instructions.size(); ++i)
        {
            ARMInstruction *inst = instructions[i].get();
            if (inst->getType() != ARMInstrType::BL)
            {
                continue;
            }

            ScheduleNode *callNode = graph.getNode(inst);
            if (!callNode)
            {
                continue;
            }

            // 函数调用的依赖规则：
            // 1. 函数调用前的所有内存操作必须完成
            // 2. 函数调用后的所有操作必须等待调用完成

            // 规则1：调用前的内存操作
            for (size_t j = 0; j < i; ++j)
            {
                ARMInstruction *prevInst = instructions[j].get();
                if (::ARM::InstructionSet::isMemoryOperation(static_cast<::ARM::Opcode>(prevInst->getType())))
                {
                    ScheduleNode *prevNode = graph.getNode(prevInst);
                    if (prevNode)
                    {
                        graph.addDependency(prevNode, callNode, DependencyType::CONTROL, 0);
                        callDependencyCount++;

                        Utils::Debug::debug(
                            "ARMInstructionScheduling: 添加调用前内存依赖 - 内存指令" + std::to_string(j) + " -> 调用指令" + std::to_string(i));
                    }
                }
            }

            // 规则2：调用后的操作
            for (size_t j = i + 1; j < instructions.size(); ++j)
            {
                ARMInstruction *nextInst = instructions[j].get();
                ScheduleNode   *nextNode = graph.getNode(nextInst);

                if (nextNode)
                {
                    // 所有后续指令都依赖函数调用的完成
                    graph.addDependency(callNode, nextNode, DependencyType::CONTROL, 0);
                    callDependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加调用后依赖 - 调用指令" + std::to_string(i) + " -> 后续指令" + std::to_string(j)
                        + "(" + std::to_string(static_cast<int>(nextInst->getType())) + ")");
                }
            }
        }
    }

    // ============================================================================
    // 优先级计算
    // ============================================================================

    int ARMInstructionScheduling::calculateARMSchedulingPriority(const ARMInstruction *inst) const
    {
        if (!inst)
        {
            return 0;
        }

        int priority = 0;

        // 1. 基础优先级：基于指令类型
        int baseTypePriority = inst ? getProps(inst->getType()).typePriority : 0;
        priority += baseTypePriority;

        // 2. 延迟优先级：高延迟指令优先调度
        int latency = inst ? getProps(inst->getType()).latency : 1;
        int latencyPriority = latency * 5;
        priority += latencyPriority;

        // 3. 资源平衡优先级：平衡不同执行单元的使用
        int resourcePriority = calculateResourceBalancePriority(inst);
        priority += resourcePriority;

        // 4. 双发射优先级：优先调度可以双发射的指令
        int dualIssuePriority = calculateDualIssuePriority(inst);
        priority += dualIssuePriority;

        return priority;
    }

    // 资源平衡优先级查找表
    static const std::unordered_map<ARMResourceType, int> RESOURCE_PRIORITY_MAP = {
        { ARMResourceType::INTEGER_MUL, 15 }, // 乘法器资源稀缺，优先使用
        { ARMResourceType::LOAD_STORE, 10 }, // Load/Store单元独立，中等优先级
        { ARMResourceType::INTEGER_ALU0, 5 }, // ALU资源相对充足，低优先级
        { ARMResourceType::INTEGER_ALU1, 5 }, // ALU资源相对充足，低优先级
        { ARMResourceType::BRANCH, 2 }, // 分支单元独立，但通常在最后执行
        { ARMResourceType::NEON_SIMD, 8 }, // NEON单元独立，中等优先级
        { ARMResourceType::UNKNOWN, 5 } // 默认优先级
    };

    int ARMInstructionScheduling::calculateResourceBalancePriority(const ARMInstruction *inst) const
    {
        if (!inst)
        {
            return 0;
        }

        ARMResourceType resourceType = inst ? getProps(inst->getType()).resourceType : ARMResourceType::INTEGER_ALU0;

        auto it = RESOURCE_PRIORITY_MAP.find(resourceType);
        int  resourcePriority = (it != RESOURCE_PRIORITY_MAP.end()) ? it->second : 5;

        return resourcePriority;
    }

    int ARMInstructionScheduling::calculateDualIssuePriority(const ARMInstruction *inst) const
    {
        if (!inst)
        {
            return 0;
        }

        bool canDualIssue = inst ? getProps(inst->getType()).canDualIssue : false;
        int  dualIssuePriority = canDualIssue ? 8 : 0;

        return dualIssuePriority;
    }

    // ============================================================================
    // 调度辅助方法实现
    // ============================================================================

    bool ARMInstructionScheduling::shouldScheduleBlock(ARMBasicBlock *bb) const
    {
        if (!bb)
        {
            return false;
        }

        // 跳过太小的基本块
        if (bb->getInstructions().size() < 3)
        {
            return false;
        }

        
        // 对于超大基本块，跳过指令调度避免性能问题
        if (bb->getInstructions().size() > 1000)
        {
            Utils::Debug::debug("ARMInstructionScheduling: 指令数量过多(" +
                              std::to_string(bb->getInstructions().size()) +
                              ")，跳过指令调度避免性能问题");
            return false;
        }

        // 跳过只有分支指令的基本块
        bool hasNonBranch = false;
        for (const auto &inst : bb->getInstructions())
        {
            if (!::ARM::InstructionSet::isControlFlow(static_cast<::ARM::Opcode>(inst->getType())))
            {
                hasNonBranch = true;
                break;
            }
        }

        return hasNonBranch;
    }

    std::vector<ScheduleNode *> ARMInstructionScheduling::initializeReadyList(const DependencyGraph &graph)
    {
        std::vector<ScheduleNode *> readyList;

        // 找到所有没有前驱的节点（根节点）
        for (const auto &node : graph.getNodes())
        {
            if (node->predecessors.empty())
            {
                readyList.push_back(node.get());
            }
        }

        return readyList;
    }

    ScheduleNode *ARMInstructionScheduling::selectNextNode(std::vector<ScheduleNode *> &readyList)
    {
        if (readyList.empty())
        {
            return nullptr;
        }

        // 计算所有候选节点的优先级
        ScheduleNode *bestNode = nullptr;
        int           bestPriority = -1;
        size_t        bestIndex = 0;

        for (size_t i = 0; i < readyList.size(); ++i)
        {
            ScheduleNode *node = readyList[i];
            int           priority = calculateARMSchedulingPriority(node->instruction);
            node->priority = priority;

            if (priority > bestPriority)
            {
                bestPriority = priority;
                bestNode = node;
                bestIndex = i;
            }
        }

        if (bestNode)
        {
            // 从Ready List中移除选中的节点
            readyList.erase(readyList.begin() + bestIndex);
            Utils::Debug::debug("ARMInstructionScheduling: 选择节点 - 指令类型: " + std::to_string(static_cast<int>(bestNode->instruction->getType()))
                + ", 最高优先级: " + std::to_string(bestPriority));
        }

        return bestNode;
    }

    void ARMInstructionScheduling::scheduleNode(ScheduleNode *node, int scheduleTime)
    {
        if (!node)
        {
            return;
        }

        // 设置调度信息
        node->scheduled = true;
        node->scheduleTime = scheduleTime;

        // 更新资源使用
        updateResourceUsage(node, scheduleTime);
    }

    void ARMInstructionScheduling::updateReadyList(std::vector<ScheduleNode *> &readyList, ScheduleNode *scheduledNode)
    {
        if (!scheduledNode)
        {
            return;
        }

        // 检查所有后继节点
        for (ScheduleNode *successor : scheduledNode->successors)
        {
            if (successor->scheduled)
            {
                continue; // 已经调度的节点跳过
            }

            // 检查是否所有前驱都已调度
            bool allPredecessorsScheduled = true;
            for (ScheduleNode *predecessor : successor->predecessors)
            {
                if (!predecessor->scheduled)
                {
                    allPredecessorsScheduled = false;
                    break;
                }
            }

            if (allPredecessorsScheduled)
            {
                // 检查是否已经在Ready List中
                bool alreadyInList = false;
                for (ScheduleNode *readyNode : readyList)
                {
                    if (readyNode == successor)
                    {
                        alreadyInList = true;
                        break;
                    }
                }

                if (!alreadyInList)
                {
                    readyList.push_back(successor);
                }
            }
        }
    }

    int ARMInstructionScheduling::calculateEarliestTime(ScheduleNode *node) const
    {
        if (!node)
        {
            return 0;
        }

        int earliestTime = 0;

        // 基于所有前驱节点的完成时间计算最早时间
        for (ScheduleNode *predecessor : node->predecessors)
        {
            if (predecessor->scheduled)
            {
                int predecessorFinishTime = predecessor->scheduleTime + predecessor->latency;
                earliestTime = std::max(earliestTime, predecessorFinishTime);
            }
        }

        return earliestTime;
    }

    bool ARMInstructionScheduling::isResourceAvailable(ScheduleNode *node, int time) const
    {
        if (!node || time >= maxScheduleTime)
        {
            return false;
        }

        ARMResourceType resourceType = node->instruction ? getProps(node->instruction->getType()).resourceType : ARMResourceType::INTEGER_ALU0;
        int             resourceIndex = static_cast<int>(resourceType);

        // 检查资源在指定时间是否可用
        bool available = !resourceUsage[time][resourceIndex];

        return available;
    }

    void ARMInstructionScheduling::updateResourceUsage(ScheduleNode *node, int time)
    {
        if (!node || time >= maxScheduleTime)
        {
            return;
        }

        ARMResourceType resourceType = node->instruction ? getProps(node->instruction->getType()).resourceType : ARMResourceType::INTEGER_ALU0;
        int             resourceIndex = static_cast<int>(resourceType);

        // 标记资源在指定时间被使用
        resourceUsage[time][resourceIndex] = true;
    }

    std::vector<ScheduleNode *> ARMInstructionScheduling::getSortedScheduledNodes(const DependencyGraph &graph)
    {
        std::vector<ScheduleNode *> scheduledNodes;

        // 收集所有已调度的节点
        for (const auto &node : graph.getNodes())
        {
            if (node->scheduled)
            {
                scheduledNodes.push_back(node.get());
            }
        }

        // 按调度时间排序
        std::sort(scheduledNodes.begin(), scheduledNodes.end(),
            [](const ScheduleNode *a, const ScheduleNode *b) { return a->scheduleTime < b->scheduleTime; });

        return scheduledNodes;
    }

    // ============================================================================
    // MemoryAccessInfo 方法实现
    // ============================================================================

    bool MemoryAccessInfo::mayAlias(const MemoryAccessInfo& other) const
    {
        // 1. 不同alloca变量绝对不别名
        if (isAllocaAccess && other.isAllocaAccess) {
            return allocaVReg == other.allocaVReg;
        }

        // 2. alloca和全局变量绝对不别名
        if ((isAllocaAccess && other.isGlobalAccess) ||
            (isGlobalAccess && other.isAllocaAccess)) {
            return false;
        }

        // 3. 不同全局变量绝对不别名
        if (isGlobalAccess && other.isGlobalAccess) {
            return globalVar == other.globalVar;
        }

        // 4. 基于不同虚拟寄存器的访问分析 - 需要特殊处理数组访问
        if (baseVReg != other.baseVReg &&
            baseVReg >= 0 && other.baseVReg >= 0 &&
            RegisterManager::isAllocatedRegister(baseVReg) &&
            RegisterManager::isAllocatedRegister(other.baseVReg)) {

            // 检查是否为疑似数组访问：两个访问都不是alloca/全局变量，且虚拟寄存器ID相近
            bool suspectedArrayAccess = (!isAllocaAccess && !other.isAllocaAccess &&
                                       !isGlobalAccess && !other.isGlobalAccess &&
                                       abs(baseVReg - other.baseVReg) <= 20); // 相近的虚拟寄存器ID

            if (suspectedArrayAccess) {
                return true; // 对数组访问保守处理，假设可能别名
            } else {
                return false; // 不同虚拟寄存器的非数组访问，确定不别名
            }
        }

        // 5. 相同虚拟寄存器但不同偏移的精确分析
        if (baseVReg == other.baseVReg && baseVReg >= 0) {
            return offsetOverlaps(other);
        }

        return true; // 其他情况保守假设别名
    }

    bool MemoryAccessInfo::offsetOverlaps(const MemoryAccessInfo& other) const
    {
        if (!offsetKnown || !other.offsetKnown) {
            return true; // 偏移未知，保守假设重叠
        }

        int start1 = offset;
        int end1 = offset + accessSize;
        int start2 = other.offset;
        int end2 = other.offset + other.accessSize;

        // 检查内存区域是否重叠
        return !(end1 <= start2 || end2 <= start1);
    }

    // ============================================================================
    // 内存访问信息提取
    // ============================================================================

    MemoryAccessInfo ARMInstructionScheduling::extractMemoryInfo(ARMInstruction *inst, ARMFunction *func) const
    {
        MemoryAccessInfo info;

        if (!inst) return info;

        // 确定访问大小
        info.accessSize = getInstructionAccessSize(inst);

        // 遍历操作数寻找内存操作数
        for (size_t i = 0; i < inst->getNumOperands(); ++i) {
            const ARMOperand& op = inst->getOperand(i);

            if (op.isMemory()) {
                int baseReg = op.getValue();

                // 检查是否是alloca虚拟寄存器
                if (func && func->isAllocaVReg(baseReg)) {
                    info.isAllocaAccess = true;
                    info.allocaVReg = baseReg;
                    info.baseVReg = baseReg;
                    info.offset = op.getOffset();
                    info.offsetKnown = true;
                    break;
                }

                // 检查是否是全局变量访问（通过标签识别）
                if (op.isLabel() && op.isGlobalSymbol()) {
                    info.isGlobalAccess = true;
                    info.globalVar = op.getLabel();
                    info.offset = op.getOffset();
                    info.offsetKnown = true;
                    break;
                }

                // 检查是否是物理寄存器
                if (RegisterManager::isPhysicalRegister(baseReg)) {
                    info.isPhysicalRegAccess = true;
                    info.physicalReg = baseReg;
                    info.offset = op.getOffset();
                    info.offsetKnown = true;

                    // 检查是否是栈访问(SP/FP)
                    if (baseReg == RegisterManager::getPhysicalRegister(31) || // SP
                        baseReg == RegisterManager::getPhysicalRegister(29)) {  // FP
                        info.isStackAccess = true;
                    }
                    break;
                }

                // 其他虚拟寄存器
                if (RegisterManager::isAllocatedRegister(baseReg)) {
                    info.baseVReg = baseReg;
                    info.offset = op.getOffset();
                    info.offsetKnown = true; // 在这个阶段偏移通常是已知的
                }
            }
        }

        return info;
    }

    bool ARMInstructionScheduling::analyzeMemoryAlias(const MemoryAccessInfo &info1, const MemoryAccessInfo &info2) const
    {
        // 直接使用MemoryAccessInfo的mayAlias方法
        return info1.mayAlias(info2);
    }

    int ARMInstructionScheduling::getInstructionAccessSize(ARMInstruction *inst) const
    {
        if (!inst) return 4;

        switch (inst->getType()) {
            case ARMInstrType::LDR:
            case ARMInstrType::STR:
                // 需要根据操作数类型判断大小
                for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                    const ARMOperand& op = inst->getOperand(i);
                    if (op.isRegister()) {
                        switch (op.getRegType()) {
                            case ARMRegType::INTEGER: return 4;
                            case ARMRegType::FLOAT: return 4;
                            case ARMRegType::POINTER: return 8;
                            default: return 4;
                        }
                    }
                }
                return 4;
            case ARMInstrType::LDP:
            case ARMInstrType::STP:
                return 8; // 双字访问
            default:
                return 4;
        }
    }

} // namespace ARM
} // namespace Target