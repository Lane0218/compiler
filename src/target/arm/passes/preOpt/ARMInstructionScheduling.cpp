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
#include <unordered_set>
#include <unordered_map>
#include <exception>

namespace Target {
namespace ARM {

// ============================================================================
// ScheduleNode 实现
// ============================================================================

bool ScheduleNode::canDualIssueWith(const ScheduleNode* other) const {
    if (!other || !canDualIssue || !other->canDualIssue) {
        return false;
    }

    // 基于Cortex-A53的双发射规则
    // 1. 不能有资源冲突
    if (resourceType == other->resourceType) {
        // 除非都是简单ALU指令且可以分别在ALU0和ALU1执行
        if (resourceType == ARMResourceType::INTEGER_ALU0) {
            return true; // 一个用ALU0，另一个可以用ALU1
        }
        return false;
    }

    // 2. 不能有数据依赖
    for (const ScheduleNode* pred : predecessors) {
        if (pred == other) return false;
    }
    for (const ScheduleNode* succ : successors) {
        if (succ == other) return false;
    }

    // 3. 特殊限制：分支指令不能与其他指令双发射
    if (resourceType == ARMResourceType::BRANCH ||
        other->resourceType == ARMResourceType::BRANCH) {
        return false;
    }

    // 4. Load/Store指令有特殊限制
    if (resourceType == ARMResourceType::LOAD_STORE ||
        other->resourceType == ARMResourceType::LOAD_STORE) {
        // Load/Store可以与简单ALU指令双发射
        return (resourceType == ARMResourceType::INTEGER_ALU0 ||
                other->resourceType == ARMResourceType::INTEGER_ALU0);
    }

    return true;
}

int ScheduleNode::calculatePathToEnd() const {
    if (successors.empty()) {
        return latency;
    }

    int maxPath = 0;
    for (const ScheduleNode* succ : successors) {
        maxPath = std::max(maxPath, succ->calculatePathToEnd());
    }

    return latency + maxPath;
}

// ============================================================================
// DependencyGraph 实现
// ============================================================================

DependencyGraph::~DependencyGraph() {
    clear();
}

ScheduleNode* DependencyGraph::addNode(ARMInstruction* inst) {
    if (!inst) {
        return nullptr;
    }

    // 检查是否已存在
    auto it = instToNode.find(inst);
    if (it != instToNode.end()) {
        return it->second;
    }

    // 创建新节点
    auto node = std::make_unique<ScheduleNode>(inst);
    ScheduleNode* nodePtr = node.get();

    nodes.push_back(std::move(node));
    instToNode[inst] = nodePtr;

    return nodePtr;
}

void DependencyGraph::addDependency(ScheduleNode* producer, ScheduleNode* consumer,
                                   DependencyType type, int latency) {
    if (!producer || !consumer) {
        return;
    }

    // 检查是否已存在相同的依赖关系
    for (const auto& dep : dependencies) {
        if (dep.producer == producer && dep.consumer == consumer && dep.type == type) {
            return; // 避免重复依赖
        }
    }

    // 添加依赖关系
    dependencies.emplace_back(producer, consumer, type, latency);

    // 更新节点的前驱后继关系
    producer->successors.push_back(consumer);
    consumer->predecessors.push_back(producer);

    // 更新依赖统计
    switch (type) {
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
    invalidateCache();
}

ScheduleNode* DependencyGraph::getNode(ARMInstruction* inst) const {
    auto it = instToNode.find(inst);
    return (it != instToNode.end()) ? it->second : nullptr;
}

void DependencyGraph::clear() {
    nodes.clear();
    dependencies.clear();
    instToNode.clear();
    invalidateCache();
}

void DependencyGraph::resetScheduleState() {
    for (auto& node : nodes) {
        node->reset();
    }
    invalidateCache();
}

std::vector<ScheduleNode*> DependencyGraph::getRootNodes() const {
    std::vector<ScheduleNode*> roots;
    for (const auto& node : nodes) {
        if (node->predecessors.empty()) {
            roots.push_back(node.get());
        }
    }
    return roots;
}

std::vector<ScheduleNode*> DependencyGraph::getLeafNodes() const {
    std::vector<ScheduleNode*> leaves;
    for (const auto& node : nodes) {
        if (node->successors.empty()) {
            leaves.push_back(node.get());
        }
    }
    return leaves;
}

int DependencyGraph::calculateTotalCriticalPath() const {
    if (criticalPathValid) {
        return cachedCriticalPath;
    }

    int maxPath = 0;
    auto roots = getRootNodes();

    for (ScheduleNode* root : roots) {
        maxPath = std::max(maxPath, calculateCriticalPathLength(root));
    }

    cachedCriticalPath = maxPath;
    criticalPathValid = true;
    return maxPath;
}

bool DependencyGraph::validateGraph() const {
    // 检查节点一致性
    for (const auto& node : nodes) {
        // 检查前驱后继关系的一致性
        for (ScheduleNode* pred : node->predecessors) {
            bool found = false;
            for (ScheduleNode* succ : pred->successors) {
                if (succ == node.get()) {
                    found = true;
                    break;
                }
            }
            if (!found) {
                return false; // 前驱关系不一致
            }
        }
    }

    // 检查是否有环
    std::unordered_set<ScheduleNode*> visited;
    std::unordered_set<ScheduleNode*> recursionStack;

    for (const auto& node : nodes) {
        if (visited.find(node.get()) == visited.end()) {
            if (hasCycleDFS(node.get(), visited, recursionStack)) {
                return false; // 发现环
            }
        }
    }

    return true;
}

void DependencyGraph::invalidateCache() {
    criticalPathValid = false;
    cachedCriticalPath = -1;
}

int DependencyGraph::calculateCriticalPathLength(ScheduleNode* node) const {
    if (!node) {
        return 0;
    }

    // 使用动态规划计算关键路径
    static std::unordered_map<ScheduleNode*, int> memo;

    auto it = memo.find(node);
    if (it != memo.end()) {
        return it->second;
    }

    int maxPath = node->latency;
    for (ScheduleNode* successor : node->successors) {
        maxPath = std::max(maxPath, node->latency + calculateCriticalPathLength(successor));
    }

    memo[node] = maxPath;
    return maxPath;
}

bool DependencyGraph::hasCycleDFS(ScheduleNode* node, std::unordered_set<ScheduleNode*>& visited,
                                 std::unordered_set<ScheduleNode*>& recursionStack) const {
    visited.insert(node);
    recursionStack.insert(node);

    for (ScheduleNode* successor : node->successors) {
        if (recursionStack.find(successor) != recursionStack.end()) {
            return true; // 发现环
        }

        if (visited.find(successor) == visited.end()) {
            if (hasCycleDFS(successor, visited, recursionStack)) {
                return true;
            }
        }
    }

    recursionStack.erase(node);
    return false;
}

std::vector<std::pair<ScheduleNode*, ScheduleNode*>> DependencyGraph::getDualIssueablePairs() const {
    std::vector<std::pair<ScheduleNode*, ScheduleNode*>> pairs;

    for (size_t i = 0; i < nodes.size(); ++i) {
        for (size_t j = i + 1; j < nodes.size(); ++j) {
            if (nodes[i]->canDualIssueWith(nodes[j].get())) {
                pairs.emplace_back(nodes[i].get(), nodes[j].get());
            }
        }
    }

    return pairs;
}

int DependencyGraph::calculateRegisterPressure() const {
    // 简化的寄存器压力计算
    // 实际实现需要更复杂的活跃变量分析
    int maxPressure = 0;

    for (const auto& node : nodes) {
        // 估算每个节点的寄存器压力贡献
        int pressure = 0;
        pressure += node->predecessors.size(); // 输入寄存器
        pressure += (node->successors.size() > 0) ? 1 : 0; // 输出寄存器

        node->registerPressure = pressure;
        maxPressure = std::max(maxPressure, pressure);
    }

    return maxPressure;
}



// ============================================================================
// ARMSchedulingModel 实现
// ============================================================================

int ARMSchedulingModel::getLatency(ARMInstruction* inst) {
    if (!inst) {
        return 1;
    }

    // 基于ARM Cortex-A53的实际延迟
    switch (inst->getType()) {
        // 简单整数算术 - 1周期
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
        case ARMInstrType::ADRP:
            return 1;

        // 整数乘法 - 2周期 (Cortex-A53优化)
        case ARMInstrType::MUL:
            return 2;

        // 整数除法 - 3-35周期 (取平均值)
        case ARMInstrType::SDIV:
            return 19;

        // 内存访问延迟
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
        case ARMInstrType::LD1:
            return 2; // L1缓存命中，Cortex-A53较短流水线
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::ST1:
            return 1; // Store可以流水线化

        // 浮点指令 - 2-4周期
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FCMP:
        case ARMInstrType::FMOV:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
            return 2;
        case ARMInstrType::FMUL:
            return 3;
        case ARMInstrType::FDIV:
            return 8; // 浮点除法较慢
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            return 3;

        // NEON向量指令 - 2-4周期
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
            return 2;
        case ARMInstrType::VFMUL:
            return 3;
        case ARMInstrType::VFDIV:
            return 8;

        // 分支指令 - 1周期 (预测正确时)
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            return 1;

        default:
            Utils::Debug::error("ARMSchedulingModel: 未识别的指令类型在getLatency: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return 1;
    }
}

ARMResourceType ARMSchedulingModel::getResourceType(ARMInstruction* inst) {
    if (!inst) {
        return ARMResourceType::INTEGER_ALU0;
    }

    switch (inst->getType()) {
        // 整数乘法器 (使用专用乘法单元)
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
            return ARMResourceType::INTEGER_MUL;

        // 内存访问单元
        case ARMInstrType::LDR:
        case ARMInstrType::STR:
        case ARMInstrType::LDP:
        case ARMInstrType::STP:
        case ARMInstrType::ADRP:
            return ARMResourceType::LOAD_STORE;

        // NEON向量单元
        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            return ARMResourceType::NEON_SIMD;

        // 分支单元
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            return ARMResourceType::BRANCH;

        // 简单算术指令 - 可以在ALU0或ALU1执行
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
            return ARMResourceType::INTEGER_ALU0; // 优先使用ALU0

        // 浮点指令 - 使用浮点单元（映射到ALU1）
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCMP:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            return ARMResourceType::INTEGER_ALU1; // 浮点单元

        default:
            Utils::Debug::error("ARMSchedulingModel: 未识别的指令类型在getResourceType: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return ARMResourceType::INTEGER_ALU0;
    }
}

int ARMSchedulingModel::getThroughput(ARMInstruction* inst) {
    if (!inst) {
        return 1;
    }

    // 大多数指令每周期可发射1条
    switch (inst->getType()) {
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
            return 2; // 可能有多个执行单元
        default:
            return 1;
    }
}

bool ARMSchedulingModel::hasResourceConflict(ARMInstruction* inst1, ARMInstruction* inst2) {
    if (!inst1 || !inst2) {
        return false;
    }

    ARMResourceType res1 = getResourceType(inst1);
    ARMResourceType res2 = getResourceType(inst2);

    // 同一类型资源冲突
    if (res1 == res2) {
        return getThroughput(inst1) + getThroughput(inst2) > getResourceCapacity(res1);
    }

    return false;
}

int ARMSchedulingModel::getResourceCapacity(ARMResourceType resType) {
    // 基于ARM Cortex-A53的实际配置
    switch (resType) {
        case ARMResourceType::INTEGER_ALU0:
            return 1; // 1个ALU0
        case ARMResourceType::INTEGER_ALU1:
            return 1; // 1个ALU1
        case ARMResourceType::INTEGER_MUL:
            return 1; // 1个乘法器 (共享ALU1)
        case ARMResourceType::LOAD_STORE:
            return 1; // 1个Load/Store单元
        case ARMResourceType::BRANCH:
            return 1; // 1个分支单元
        case ARMResourceType::NEON_SIMD:
            return 1; // 1个NEON SIMD单元
        case ARMResourceType::UNKNOWN:
        default:
            return 1;
    }
}

bool ARMSchedulingModel::canDualIssue(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    // 基于Cortex-A53的双发射规则
    switch (inst->getType()) {
        // 这些指令不能双发射
        case ARMInstrType::SDIV:  // 除法指令
        case ARMInstrType::MUL:   // 乘法指令 (占用专用单元)
        case ARMInstrType::FDIV:  // 浮点除法
        case ARMInstrType::VFDIV: // 向量浮点除法
            return false;

        // 分支指令通常不与其他指令双发射
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            return false;

        // 简单ALU指令可以双发射
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
        case ARMInstrType::ADRP:
            return true;

        // Load/Store指令可以与简单ALU指令双发射
        case ARMInstrType::LDR:
        case ARMInstrType::STR:
        case ARMInstrType::LDP:
        case ARMInstrType::STP:
            return true;

        // 浮点指令可以双发射（除了除法）
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCMP:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            return true;

        // NEON向量指令可以双发射（除了除法）
        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
            return true;

        default:
            Utils::Debug::error("ARMSchedulingModel: 未识别的指令类型在canDualIssue: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return false; // 对未知指令保守处理
    }
}

std::vector<ARMResourceType> ARMSchedulingModel::getPreferredPorts(ARMInstruction* inst) {
    if (!inst) {
        return {ARMResourceType::INTEGER_ALU0};
    }

    switch (inst->getType()) {
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
            return {ARMResourceType::INTEGER_MUL};

        case ARMInstrType::LDR:
        case ARMInstrType::STR:
        case ARMInstrType::LDP:
        case ARMInstrType::STP:
        case ARMInstrType::ADRP:
            return {ARMResourceType::LOAD_STORE};

        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            return {ARMResourceType::NEON_SIMD};

        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            return {ARMResourceType::BRANCH};

        // 浮点指令使用ALU1
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCMP:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
            return {ARMResourceType::INTEGER_ALU1};

        // 简单ALU指令可以在两个ALU上执行
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
            return {ARMResourceType::INTEGER_ALU0, ARMResourceType::INTEGER_ALU1};

        default:
            Utils::Debug::error("ARMSchedulingModel: 未识别的指令类型在getPreferredPorts: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return {ARMResourceType::INTEGER_ALU0};
    }
}

int ARMSchedulingModel::getMinimumInterval(ARMInstruction* inst1, ARMInstruction* inst2) {
    if (!inst1 || !inst2) {
        return 1;
    }

    // 特殊情况：高延迟指令后的间隔
    if (isHighLatencyInstruction(inst1)) {
        return getLatency(inst1);
    }

    // Load-Use延迟
    if (inst1->getType() == ARMInstrType::LDR) {
        return 2; // Cortex-A53的Load-Use延迟
    }

    // 分支指令后的间隔
    if (getResourceType(inst1) == ARMResourceType::BRANCH) {
        return 1;
    }

    return 1; // 默认最小间隔
}

bool ARMSchedulingModel::isHighLatencyInstruction(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    int latency = getLatency(inst);
    return latency > 2; // 延迟超过2周期的指令被认为是高延迟
}

int ARMSchedulingModel::getMicroOpCount(ARMInstruction* inst) {
    if (!inst) {
        return 1;
    }

    // Cortex-A53大多数指令都是单微操作
    switch (inst->getType()) {
        case ARMInstrType::SDIV:
            return 19; // 除法指令需要多个微操作

        case ARMInstrType::MUL:
            return 2; // 乘法指令

        case ARMInstrType::LDP:
        case ARMInstrType::STP:
            return 2; // 配对指令需要2个微操作

        case ARMInstrType::FDIV:
        case ARMInstrType::VFDIV:
            return 8; // 浮点除法需要多个微操作

        // 大多数指令都是单微操作
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CMP:
        case ARMInstrType::CSET:
        case ARMInstrType::LDR:
        case ARMInstrType::STR:
        case ARMInstrType::ADRP:
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCMP:
        case ARMInstrType::FCVT:
        case ARMInstrType::SCVTF:
        case ARMInstrType::FCVTZS:
        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
            return 1;

        default:
            Utils::Debug::error("ARMSchedulingModel: 未识别的指令类型在getMicroOps: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return 1;
    }
}



// ============================================================================
// ARMInstructionScheduling 实现
// ============================================================================

bool ARMInstructionScheduling::runOnFunction(ARMFunction* func) {
    Utils::Debug::debug("ARMInstructionScheduling: 开始处理函数 " +
                       (func ? func->getName() : "nullptr"));

    if (!func || func->getExternal()) {
        Utils::Debug::debug("ARMInstructionScheduling: 跳过外部函数或空函数");
        return false;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 函数 " + func->getName() +
                       " 包含 " + std::to_string(func->getBasicBlocks().size()) + " 个基本块");

    // 执行控制流分析
    Utils::Debug::debug("ARMInstructionScheduling: 执行控制流分析");
    controlFlowInfo = controlFlowAnalyzer.analyze(func);
    if (!controlFlowInfo) {
        Utils::Debug::debug("ARMInstructionScheduling: 控制流分析失败，继续执行但控制依赖分析将受限");
    } else {
        Utils::Debug::debug("ARMInstructionScheduling: 控制流分析成功完成");
    }

    bool changed = false;

    // 对每个基本块进行调度
    for (auto& bb : func->getBasicBlocks()) {
        if (shouldScheduleBlock(bb.get())) {
            if (performARMListScheduling(bb.get())) {
                changed = true;
            }
        }
    }

    if (changed) {
        Utils::Debug::debug("ARMInstructionScheduling: 成功调度函数 " + func->getName());
    }

    return changed;
}



bool ARMInstructionScheduling::performARMListScheduling(ARMBasicBlock* block) {
    if (!block) {
        Utils::Debug::debug("ARMInstructionScheduling: performListScheduling - 基本块为空");
        return false;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 开始List Scheduling - 基本块: " + block->getName());

    // 创建依赖图
    DependencyGraph graph;

    // 执行完整的依赖分析
    Utils::Debug::debug("ARMInstructionScheduling: 开始完整依赖分析");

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
    bool success = performListScheduling(graph);

    if (success) {
        Utils::Debug::debug("ARMInstructionScheduling: List Scheduling成功完成 - 基本块: " + block->getName());

        // 应用调度结果到基本块
        Utils::Debug::debug("ARMInstructionScheduling: 开始应用调度结果到基本块");
        bool applySuccess = applySchedulingResults(block, graph);

        if (applySuccess) {
            Utils::Debug::debug("ARMInstructionScheduling: 调度结果应用成功 - 基本块: " + block->getName());
        } else {
            Utils::Debug::debug("ARMInstructionScheduling: 调度结果应用失败 - 基本块: " + block->getName());
            success = false;
        }

    } else {
        Utils::Debug::debug("ARMInstructionScheduling: List Scheduling失败 - 基本块: " + block->getName());
    }

    return success;
}

int ARMInstructionScheduling::calculateARMSchedulingPriority(const ARMInstruction* inst) const {
    if (!inst) {
        Utils::Debug::debug("ARMInstructionScheduling: calculatePriority - 指令为空，返回优先级0");
        return 0;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 开始计算指令优先级 - 指令类型: " +
                       std::to_string(static_cast<int>(inst->getType())));

    int priority = 0;

    // 1. 基础优先级：基于指令类型
    int baseTypePriority = calculateInstructionTypePriority(inst);
    priority += baseTypePriority;
    Utils::Debug::debug("ARMInstructionScheduling: 指令类型基础优先级: " + std::to_string(baseTypePriority));

    // 2. 延迟优先级：高延迟指令优先调度
    int latencyPriority = calculateLatencyPriority(inst);
    priority += latencyPriority;
    Utils::Debug::debug("ARMInstructionScheduling: 延迟优先级: " + std::to_string(latencyPriority));

    // 3. 资源平衡优先级：平衡不同执行单元的使用
    int resourcePriority = calculateResourceBalancePriority(inst);
    priority += resourcePriority;
    Utils::Debug::debug("ARMInstructionScheduling: 资源平衡优先级: " + std::to_string(resourcePriority));

    // 4. 双发射优先级：优先调度可以双发射的指令
    int dualIssuePriority = calculateDualIssuePriority(inst);
    priority += dualIssuePriority;
    Utils::Debug::debug("ARMInstructionScheduling: 双发射优先级: " + std::to_string(dualIssuePriority));

    Utils::Debug::debug("ARMInstructionScheduling: 指令最终优先级: " + std::to_string(priority));
    return priority;
}

bool ARMInstructionScheduling::hasARMResourceConflict(const ARMInstruction* inst1,
                                                     const ARMInstruction* inst2) const {
    if (!inst1 || !inst2) {
        return false;
    }

    // 简化实现：假设没有资源冲突，由资源可用性检查处理
    return false;
}

int ARMInstructionScheduling::getARMInstructionLatency(const ARMInstruction* inst) const {
    return ARMSchedulingModel::getLatency(const_cast<ARMInstruction*>(inst));
}

// ============================================================================
// 内部辅助方法实现
// ============================================================================

bool ARMInstructionScheduling::isBranchInstruction(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            return true;
        default:
            return false;
    }
}

bool ARMInstructionScheduling::shouldScheduleBlock(ARMBasicBlock* bb) const {
    if (!bb) {
        return false;
    }

    // 跳过太小的基本块
    if (bb->getInstructions().size() < 3) {
        return false;
    }

    // 跳过只有分支指令的基本块
    bool hasNonBranch = false;
    for (const auto& inst : bb->getInstructions()) {
        if (!isBranchInstruction(inst.get())) {
            hasNonBranch = true;
            break;
        }
    }

    return hasNonBranch;
}

// ============================================================================
// 依赖分析实现
// ============================================================================

std::unordered_set<int> ARMInstructionScheduling::getDefinedRegisters(ARMInstruction* inst) const {
    std::unordered_set<int> definedRegs;

    if (!inst) {
        Utils::Debug::debug("ARMInstructionScheduling: getDefinedRegisters - 指令为空");
        return definedRegs;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 分析指令定义的寄存器 - 指令类型: " +
                       std::to_string(static_cast<int>(inst->getType())));

    // 根据ARM指令的特点，通常第一个操作数是目标寄存器（定义）
    const auto& operands = inst->getOperands();

    switch (inst->getType()) {
        // 1. 核心整数指令 - 第一个操作数是目标寄存器
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
        case ARMInstrType::NEG:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 整数算术指令定义寄存器: " + std::to_string(regNum));
            }
            break;

        // 数据移动指令 - 第一个操作数是目标寄存器
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 数据移动指令定义寄存器: " + std::to_string(regNum));
            }
            break;

        // Load指令 - 第一个操作数是目标寄存器
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: Load指令定义寄存器: " + std::to_string(regNum));

                // LDP指令定义两个寄存器
                if (inst->getType() == ARMInstrType::LDP && operands.size() > 1 && operands[1].isRegister()) {
                    int regNum2 = static_cast<int>(operands[1].getValue());
                    definedRegs.insert(regNum2);
                    Utils::Debug::debug("ARMInstructionScheduling: LDP指令定义第二个寄存器: " + std::to_string(regNum2));
                }
            }
            break;

        // 条件设置指令 - 第一个操作数是目标寄存器
        case ARMInstrType::CSET:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: CSET指令定义寄存器: " + std::to_string(regNum));
            }
            break;

        // 地址计算指令 - 第一个操作数是目标寄存器
        case ARMInstrType::ADRP:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: ADRP指令定义寄存器: " + std::to_string(regNum));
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
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 浮点指令定义寄存器: " + std::to_string(regNum));
            }
            break;

        // NEON向量指令 - 第一个操作数是目标寄存器
        case ARMInstrType::LD1:
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                definedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: NEON指令定义寄存器: " + std::to_string(regNum));
            }
            break;

        // Store指令 - 不定义寄存器
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::ST1:
            Utils::Debug::debug("ARMInstructionScheduling: Store指令不定义寄存器");
            break;

        // 比较指令 - 定义标志位（这里简化处理）
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            Utils::Debug::debug("ARMInstructionScheduling: 比较指令定义标志位");
            // 标志位用特殊编号表示，这里暂时不处理
            break;

        // 分支指令 - 通常不定义寄存器
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::RET:
            Utils::Debug::debug("ARMInstructionScheduling: 分支指令不定义寄存器");
            break;

        // 函数调用指令 - 定义返回值寄存器和链接寄存器
        case ARMInstrType::BL:
            Utils::Debug::debug("ARMInstructionScheduling: BL指令定义链接寄存器和返回值寄存器");
            // 这里可以添加链接寄存器(X30)和返回值寄存器(X0)的处理
            // 为了简化，暂时不处理
            break;

        default:
            Utils::Debug::error("ARMInstructionScheduling: 未识别的指令类型在getDefinedRegisters: " +
                               std::to_string(static_cast<int>(inst->getType())));
            break;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 指令定义了 " + std::to_string(definedRegs.size()) + " 个寄存器");
    return definedRegs;
}

std::unordered_set<int> ARMInstructionScheduling::getUsedRegisters(ARMInstruction* inst) const {
    std::unordered_set<int> usedRegs;

    if (!inst) {
        Utils::Debug::debug("ARMInstructionScheduling: getUsedRegisters - 指令为空");
        return usedRegs;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 分析指令使用的寄存器 - 指令类型: " +
                       std::to_string(static_cast<int>(inst->getType())));

    const auto& operands = inst->getOperands();

    switch (inst->getType()) {
        // 1. 核心整数指令 - 除第一个操作数外，其他寄存器操作数都是使用
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
            for (size_t i = 1; i < operands.size(); ++i) {
                if (operands[i].isRegister()) {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: 整数算术指令使用寄存器: " + std::to_string(regNum));
                }
            }
            break;

        // NEG指令 - 使用第二个操作数
        case ARMInstrType::NEG:
            if (operands.size() > 1 && operands[1].isRegister()) {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: NEG指令使用寄存器: " + std::to_string(regNum));
            }
            break;

        // 数据移动指令 - 第二个操作数是源
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
            if (operands.size() > 1 && operands[1].isRegister()) {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 数据移动指令使用寄存器: " + std::to_string(regNum));
            }
            break;

        // Load指令 - 地址寄存器是使用
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
            Utils::Debug::debug("ARMInstructionScheduling: 分析Load指令操作数 - 总数: " + std::to_string(operands.size()));
            for (size_t i = 1; i < operands.size(); ++i) {
                Utils::Debug::debug("ARMInstructionScheduling: 操作数 " + std::to_string(i) +
                                   " - 是否为寄存器: " + (operands[i].isRegister() ? "是" : "否") +
                                   ", 是否为内存: " + (operands[i].isMemory() ? "是" : "否") +
                                   ", 值: " + std::to_string(operands[i].getValue()));

                if (operands[i].isRegister()) {
                    // 直接的寄存器操作数
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: Load指令使用寄存器: " + std::to_string(regNum));
                } else if (operands[i].isMemory()) {
                    // 内存操作数，提取基址寄存器
                    int baseReg = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(baseReg);
                    Utils::Debug::debug("ARMInstructionScheduling: Load指令使用内存基址寄存器: " + std::to_string(baseReg));
                }
            }
            break;

        // Store指令 - 所有寄存器操作数都是使用
        case ARMInstrType::STR:
        case ARMInstrType::STP:
            for (const auto& operand : operands) {
                if (operand.isRegister()) {
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: Store指令使用寄存器: " + std::to_string(regNum));
                }
            }
            break;

        // 条件设置指令 - 不使用寄存器（基于标志位）
        case ARMInstrType::CSET:
            Utils::Debug::debug("ARMInstructionScheduling: CSET指令基于标志位，不使用寄存器");
            break;

        // 地址计算指令 - 不使用寄存器（基于PC）
        case ARMInstrType::ADRP:
            Utils::Debug::debug("ARMInstructionScheduling: ADRP指令基于PC，不使用寄存器");
            break;

        // 浮点算术指令 - 除第一个操作数外，其他寄存器操作数都是使用
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
            for (size_t i = 1; i < operands.size(); ++i) {
                if (operands[i].isRegister()) {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: 浮点算术指令使用寄存器: " + std::to_string(regNum));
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
            if (operands.size() > 1 && operands[1].isRegister()) {
                int regNum = static_cast<int>(operands[1].getValue());
                usedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 浮点单操作数指令使用寄存器: " + std::to_string(regNum));
            }
            break;

        // NEON向量指令
        case ARMInstrType::LD1:
            // LD1使用地址寄存器
            for (size_t i = 1; i < operands.size(); ++i) {
                if (operands[i].isRegister()) {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: LD1指令使用地址寄存器: " + std::to_string(regNum));
                }
            }
            break;

        case ARMInstrType::ST1:
            // ST1使用所有寄存器操作数
            for (const auto& operand : operands) {
                if (operand.isRegister()) {
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: ST1指令使用寄存器: " + std::to_string(regNum));
                }
            }
            break;

        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            // 向量算术指令使用除第一个操作数外的所有寄存器
            for (size_t i = 1; i < operands.size(); ++i) {
                if (operands[i].isRegister()) {
                    int regNum = static_cast<int>(operands[i].getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: NEON算术指令使用寄存器: " + std::to_string(regNum));
                }
            }
            break;

        // 比较指令 - 所有寄存器操作数都是使用
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            for (const auto& operand : operands) {
                if (operand.isRegister()) {
                    int regNum = static_cast<int>(operand.getValue());
                    usedRegs.insert(regNum);
                    Utils::Debug::debug("ARMInstructionScheduling: 比较指令使用寄存器: " + std::to_string(regNum));
                }
            }
            break;

        // 无条件分支指令 - 通常不使用寄存器
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
            Utils::Debug::debug("ARMInstructionScheduling: 无条件分支指令不使用寄存器");
            break;

        // 条件分支指令 - 使用第一个操作数作为条件寄存器
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
            if (!operands.empty() && operands[0].isRegister()) {
                int regNum = static_cast<int>(operands[0].getValue());
                usedRegs.insert(regNum);
                Utils::Debug::debug("ARMInstructionScheduling: 条件分支使用寄存器: " + std::to_string(regNum));
            }
            break;

        default:
            Utils::Debug::error("ARMInstructionScheduling: 未识别的指令类型在getUsedRegisters: " +
                               std::to_string(static_cast<int>(inst->getType())));
            break;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 指令使用了 " + std::to_string(usedRegs.size()) + " 个寄存器");
    return usedRegs;
}

DependencyType ARMInstructionScheduling::checkDataDependency(ARMInstruction* inst1, ARMInstruction* inst2) const {
    if (!inst1 || !inst2) {
        return DependencyType::RESOURCE; // 返回一个默认值表示无依赖
    }

    auto def1 = getDefinedRegisters(inst1);
    auto use1 = getUsedRegisters(inst1);
    auto def2 = getDefinedRegisters(inst2);
    auto use2 = getUsedRegisters(inst2);

    Utils::Debug::debug("ARMInstructionScheduling: 检查数据依赖 - inst1定义:" + std::to_string(def1.size()) +
                       " 使用:" + std::to_string(use1.size()) +
                       ", inst2定义:" + std::to_string(def2.size()) +
                       " 使用:" + std::to_string(use2.size()));

    // 检查RAW依赖 (Read After Write) - 真依赖
    for (int reg : def1) {
        if (use2.find(reg) != use2.end()) {
            Utils::Debug::debug("ARMInstructionScheduling: 发现RAW依赖 - 寄存器:" + std::to_string(reg));
            return DependencyType::DATA_RAW;
        }
    }

    // 检查WAR依赖 (Write After Read) - 反依赖
    for (int reg : use1) {
        if (def2.find(reg) != def2.end()) {
            Utils::Debug::debug("ARMInstructionScheduling: 发现WAR依赖 - 寄存器:" + std::to_string(reg));
            return DependencyType::DATA_WAR;
        }
    }

    // 检查WAW依赖 (Write After Write) - 输出依赖
    for (int reg : def1) {
        if (def2.find(reg) != def2.end()) {
            Utils::Debug::debug("ARMInstructionScheduling: 发现WAW依赖 - 寄存器:" + std::to_string(reg));
            return DependencyType::DATA_WAW;
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 未发现数据依赖");
    return DependencyType::RESOURCE; // 表示无数据依赖
}

void ARMInstructionScheduling::analyzeDataDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    if (!bb) {
        Utils::Debug::debug("ARMInstructionScheduling: analyzeDataDependencies - 基本块为空");
        return;
    }

    const auto& instructions = bb->getInstructions();
    Utils::Debug::debug("ARMInstructionScheduling: 开始分析数据依赖 - 基本块包含 " +
                       std::to_string(instructions.size()) + " 条指令");

    // 为每条指令创建节点
    std::vector<ScheduleNode*> nodes;
    for (const auto& inst : instructions) {
        ScheduleNode* node = graph.addNode(inst.get());
        if (node) {
            nodes.push_back(node);
            // 设置节点属性
            node->latency = ARMSchedulingModel::getLatency(inst.get());
            node->resourceType = ARMSchedulingModel::getResourceType(inst.get());
            node->canDualIssue = ARMSchedulingModel::canDualIssue(inst.get());
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 创建了 " + std::to_string(nodes.size()) + " 个调度节点");

    // 分析指令间的数据依赖
    int dependencyCount = 0;
    for (size_t i = 0; i < nodes.size(); ++i) {
        for (size_t j = i + 1; j < nodes.size(); ++j) {
            DependencyType depType = checkDataDependency(nodes[i]->instruction, nodes[j]->instruction);

            if (depType == DependencyType::DATA_RAW ||
                depType == DependencyType::DATA_WAR ||
                depType == DependencyType::DATA_WAW) {

                // 计算依赖延迟
                int depLatency = 0;
                if (depType == DependencyType::DATA_RAW) {
                    depLatency = nodes[i]->latency; // RAW依赖需要等待前一条指令完成
                }

                graph.addDependency(nodes[i], nodes[j], depType, depLatency);
                dependencyCount++;

                Utils::Debug::debug("ARMInstructionScheduling: 添加依赖关系 - 类型:" +
                                   std::to_string(static_cast<int>(depType)) +
                                   " 延迟:" + std::to_string(depLatency));
            }
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 数据依赖分析完成 - 发现 " +
                       std::to_string(dependencyCount) + " 个依赖关系");
}

bool ARMInstructionScheduling::isMemoryInstruction(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        case ARMInstrType::LDR:
        case ARMInstrType::STR:
        case ARMInstrType::LDP:
        case ARMInstrType::STP:
        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::ADRP:
            return true;
        default:
            return false;
    }
}

bool ARMInstructionScheduling::isCallInstruction(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    return inst->getType() == ARMInstrType::BL;
}

bool ARMInstructionScheduling::isConditionalInstruction(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        case ARMInstrType::BCOND:  // 条件分支
        case ARMInstrType::CBZ:    // 条件分支 (零)
        case ARMInstrType::CBNZ:   // 条件分支 (非零)
        case ARMInstrType::CSET:   // 条件设置
            return true;
        default:
            return false;
    }
}

bool ARMInstructionScheduling::affectsFlags(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        case ARMInstrType::CMP:    // 比较指令设置标志位
        case ARMInstrType::FCMP:   // 浮点比较指令设置标志位
            return true;
        default:
            return false;
    }
}

bool ARMInstructionScheduling::dependsOnFlags(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        case ARMInstrType::BCOND:  // 条件分支依赖标志位
        case ARMInstrType::CSET:   // 条件设置依赖标志位
            return true;
        case ARMInstrType::CBZ:    // CBZ/CBNZ依赖寄存器值，不是标志位
        case ARMInstrType::CBNZ:
            return false;
        default:
            return false;
    }
}

bool ARMInstructionScheduling::hasSideEffects(ARMInstruction* inst) {
    if (!inst) {
        return false;
    }

    switch (inst->getType()) {
        // 内存操作有副作用
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
        case ARMInstrType::LD1:
        case ARMInstrType::ST1:
        case ARMInstrType::ADRP:
            return true;

        // 函数调用有副作用
        case ARMInstrType::BL:
            return true;

        // 分支指令影响控制流
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::RET:
            return true;

        // 影响标志位的指令
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            return true;

        // 纯计算指令通常没有副作用
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
        case ARMInstrType::NEG:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::CSET:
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
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            return false;

        default:
            Utils::Debug::error("ARMInstructionScheduling: 未识别的指令类型在hasSideEffects: " +
                               std::to_string(static_cast<int>(inst->getType())));
            // 对未知指令保守处理，认为有副作用
            return true;
    }
}

// ============================================================================
// 控制依赖分析实现
// ============================================================================

void ARMInstructionScheduling::analyzeControlDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    if (!bb) {
        Utils::Debug::debug("ARMInstructionScheduling: analyzeControlDependencies - 基本块为空");
        return;
    }

    const auto& instructions = bb->getInstructions();
    Utils::Debug::debug("ARMInstructionScheduling: 开始分析控制依赖 - 基本块包含 " +
                       std::to_string(instructions.size()) + " 条指令");

    int controlDependencyCount = 0;

    // 1. 分析标志位依赖（CMP -> 条件指令）
    controlDependencyCount += analyzeConditionCodeDependencies(bb, graph);

    // 2. 分析分支指令的控制依赖
    controlDependencyCount += analyzeBranchControlDependencies(bb, graph);

    // 3. 利用控制流分析的结果进行更精确的控制依赖分析
    if (controlFlowInfo) {
        controlDependencyCount += analyzeControlFlowDependencies(bb, graph);
    }

    Utils::Debug::debug("ARMInstructionScheduling: 控制依赖分析完成 - 发现 " +
                       std::to_string(controlDependencyCount) + " 个控制依赖关系");
}

// ============================================================================
// 内存依赖分析实现
// ============================================================================

void ARMInstructionScheduling::analyzeMemoryDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    if (!bb) {
        Utils::Debug::debug("ARMInstructionScheduling: analyzeMemoryDependencies - 基本块为空");
        return;
    }

    const auto& instructions = bb->getInstructions();
    Utils::Debug::debug("ARMInstructionScheduling: 开始分析内存依赖 - 基本块包含 " +
                       std::to_string(instructions.size()) + " 条指令");

    // 收集所有内存指令
    std::vector<std::pair<size_t, ScheduleNode*>> memoryInstructions;

    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* inst = instructions[i].get();
        if (isMemoryInstruction(inst)) {
            ScheduleNode* node = graph.getNode(inst);
            if (node) {
                memoryInstructions.emplace_back(i, node);
                Utils::Debug::debug("ARMInstructionScheduling: 发现内存指令 " + std::to_string(i) +
                                   " - 类型: " + std::to_string(static_cast<int>(inst->getType())));
            }
        }
    }

    int memoryDependencyCount = 0;

    // 分析内存指令间的依赖关系
    for (size_t i = 0; i < memoryInstructions.size(); ++i) {
        for (size_t j = i + 1; j < memoryInstructions.size(); ++j) {
            size_t idx1 = memoryInstructions[i].first;
            size_t idx2 = memoryInstructions[j].first;
            ScheduleNode* node1 = memoryInstructions[i].second;
            ScheduleNode* node2 = memoryInstructions[j].second;

            ARMInstruction* inst1 = instructions[idx1].get();
            ARMInstruction* inst2 = instructions[idx2].get();

            bool isStore1 = (inst1->getType() == ARMInstrType::STR || inst1->getType() == ARMInstrType::STP);
            bool isStore2 = (inst2->getType() == ARMInstrType::STR || inst2->getType() == ARMInstrType::STP);
            bool isLoad1 = (inst1->getType() == ARMInstrType::LDR || inst1->getType() == ARMInstrType::LDP);
            bool isLoad2 = (inst2->getType() == ARMInstrType::LDR || inst2->getType() == ARMInstrType::LDP);

            // 保守的内存依赖分析：假设所有内存访问可能有别名
            bool needsDependency = false;
            DependencyType depType = DependencyType::MEMORY;

            if (isStore1 && isLoad2) {
                // Store -> Load: 可能的RAW依赖
                needsDependency = true;
                Utils::Debug::debug("ARMInstructionScheduling: Store->Load内存依赖");
            } else if (isLoad1 && isStore2) {
                // Load -> Store: 可能的WAR依赖
                needsDependency = true;
                Utils::Debug::debug("ARMInstructionScheduling: Load->Store内存依赖");
            } else if (isStore1 && isStore2) {
                // Store -> Store: 可能的WAW依赖
                needsDependency = true;
                Utils::Debug::debug("ARMInstructionScheduling: Store->Store内存依赖");
            }
            // Load -> Load: 通常不需要依赖，除非有副作用

            if (needsDependency) {
                graph.addDependency(node1, node2, depType, 0);
                memoryDependencyCount++;

                Utils::Debug::debug("ARMInstructionScheduling: 添加内存依赖 - 指令" + std::to_string(idx1) +
                                   "(" + std::to_string(static_cast<int>(inst1->getType())) + ") -> 指令" +
                                   std::to_string(idx2) + "(" + std::to_string(static_cast<int>(inst2->getType())) + ")");
            }
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 内存依赖分析完成 - 发现 " +
                       std::to_string(memoryDependencyCount) + " 个内存依赖关系");
}

// ============================================================================
// 函数调用依赖分析实现
// ============================================================================

void ARMInstructionScheduling::analyzeFunctionCallDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    if (!bb) {
        Utils::Debug::debug("ARMInstructionScheduling: analyzeFunctionCallDependencies - 基本块为空");
        return;
    }

    const auto& instructions = bb->getInstructions();
    Utils::Debug::debug("ARMInstructionScheduling: 开始分析函数调用依赖 - 基本块包含 " +
                       std::to_string(instructions.size()) + " 条指令");

    int callDependencyCount = 0;

    // 查找函数调用指令
    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* inst = instructions[i].get();
        if (!isCallInstruction(inst)) {
            continue;
        }

        ScheduleNode* callNode = graph.getNode(inst);
        if (!callNode) {
            continue;
        }

        Utils::Debug::debug("ARMInstructionScheduling: 发现函数调用指令 " + std::to_string(i) +
                           " - 类型: " + std::to_string(static_cast<int>(inst->getType())));

        // 函数调用的依赖规则：
        // 1. 函数调用前的所有内存操作必须完成
        // 2. 函数调用后的所有操作必须等待调用完成

        // 规则1：调用前的内存操作
        for (size_t j = 0; j < i; ++j) {
            ARMInstruction* prevInst = instructions[j].get();
            if (isMemoryInstruction(prevInst)) {
                ScheduleNode* prevNode = graph.getNode(prevInst);
                if (prevNode) {
                    graph.addDependency(prevNode, callNode, DependencyType::CONTROL, 0);
                    callDependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加调用前内存依赖 - 内存指令" +
                                       std::to_string(j) + " -> 调用指令" + std::to_string(i));
                }
            }
        }

        // 规则2：调用后的操作
        for (size_t j = i + 1; j < instructions.size(); ++j) {
            ARMInstruction* nextInst = instructions[j].get();
            ScheduleNode* nextNode = graph.getNode(nextInst);

            if (nextNode) {
                // 所有后续指令都依赖函数调用的完成
                graph.addDependency(callNode, nextNode, DependencyType::CONTROL, 0);
                callDependencyCount++;

                Utils::Debug::debug("ARMInstructionScheduling: 添加调用后依赖 - 调用指令" +
                                   std::to_string(i) + " -> 后续指令" + std::to_string(j) +
                                   "(" + std::to_string(static_cast<int>(nextInst->getType())) + ")");
            }
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 函数调用依赖分析完成 - 发现 " +
                       std::to_string(callDependencyCount) + " 个函数调用依赖关系");
}

// ============================================================================
// 控制依赖分析辅助方法实现
// ============================================================================

int ARMInstructionScheduling::analyzeConditionCodeDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    const auto& instructions = bb->getInstructions();
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 开始分析条件码依赖");

    // 查找影响标志位的指令和依赖标志位的指令
    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* inst1 = instructions[i].get();
        if (!affectsFlags(inst1)) {
            continue;
        }

        ScheduleNode* producer = graph.getNode(inst1);
        if (!producer) {
            continue;
        }

        Utils::Debug::debug("ARMInstructionScheduling: 发现标志位生产者 - 指令类型: " +
                           std::to_string(static_cast<int>(inst1->getType())));

        // 查找后续依赖标志位的指令
        for (size_t j = i + 1; j < instructions.size(); ++j) {
            ARMInstruction* inst2 = instructions[j].get();
            if (!dependsOnFlags(inst2)) {
                continue;
            }

            ScheduleNode* consumer = graph.getNode(inst2);
            if (!consumer) {
                continue;
            }

            // 添加控制依赖
            graph.addDependency(producer, consumer, DependencyType::CONTROL, 1);
            dependencyCount++;

            Utils::Debug::debug("ARMInstructionScheduling: 添加条件码依赖 - 生产者类型: " +
                               std::to_string(static_cast<int>(inst1->getType())) +
                               ", 消费者类型: " + std::to_string(static_cast<int>(inst2->getType())));

            // 标志位依赖通常只影响下一个条件指令
            break;
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 条件码依赖分析完成 - 发现 " +
                       std::to_string(dependencyCount) + " 个依赖");
    return dependencyCount;
}

int ARMInstructionScheduling::analyzeBranchControlDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    const auto& instructions = bb->getInstructions();
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 开始分析分支控制依赖");

    // 分析分支指令的控制依赖
    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* inst = instructions[i].get();
        if (!isBranchInstruction(inst)) {
            continue;
        }

        ScheduleNode* branchNode = graph.getNode(inst);
        if (!branchNode) {
            continue;
        }

        Utils::Debug::debug("ARMInstructionScheduling: 发现分支指令 - 类型: " +
                           std::to_string(static_cast<int>(inst->getType())));

        // 简单而优雅的规则：分支指令必须按照其在基本块中的原始顺序执行
        // 这是因为分支指令的重排可能改变程序的控制流语义
        for (size_t j = i + 1; j < instructions.size(); ++j) {
            ARMInstruction* laterInst = instructions[j].get();
            ScheduleNode* laterNode = graph.getNode(laterInst);

            if (laterNode) {
                graph.addDependency(branchNode, laterNode, DependencyType::CONTROL, 0);
                dependencyCount++;

                Utils::Debug::debug("ARMInstructionScheduling: 添加分支控制依赖 - " +
                                   std::to_string(static_cast<int>(inst->getType())) + " → " +
                                   std::to_string(static_cast<int>(laterInst->getType())));
            }
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 分支控制依赖分析完成 - 发现 " +
                       std::to_string(dependencyCount) + " 个依赖");
    return dependencyCount;
}

int ARMInstructionScheduling::analyzeControlFlowDependencies(ARMBasicBlock* bb, DependencyGraph& graph) {
    if (!controlFlowInfo) {
        Utils::Debug::debug("ARMInstructionScheduling: 控制流信息不可用，跳过控制流依赖分析");
        return 0;
    }

    int dependencyCount = 0;
    const auto& instructions = bb->getInstructions();

    Utils::Debug::debug("ARMInstructionScheduling: 开始基于控制流分析的依赖分析");

    // 利用控制流分析的结果
    const auto& blockInfo = controlFlowInfo->getBlockInfo(bb);

    // 1. 基于执行频率的调度约束
    if (blockInfo.executionFrequency > 1.0) {
        Utils::Debug::debug("ARMInstructionScheduling: 高频基本块 (频率: " +
                           std::to_string(blockInfo.executionFrequency) + ") - 应用保守调度");

        // 高频基本块中，减少投机性重排，优先保证正确性
        dependencyCount += addConservativeSchedulingConstraints(bb, graph);
    }

    // 2. 循环相关的调度约束
    if (blockInfo.loopNestingLevel > 0) {
        Utils::Debug::debug("ARMInstructionScheduling: 基本块在循环中 (嵌套层级: " +
                           std::to_string(blockInfo.loopNestingLevel) + ")");

        dependencyCount += addLoopSchedulingConstraints(bb, graph, blockInfo);
    }

    // 3. 循环头的特殊约束
    if (blockInfo.isLoopHeader) {
        Utils::Debug::debug("ARMInstructionScheduling: 循环头基本块 - 应用循环头约束");
        dependencyCount += addLoopHeaderConstraints(bb, graph);
    }

    // 4. 基于前驱后继关系的约束
    dependencyCount += addSuccessorBasedConstraints(bb, graph, blockInfo);

    Utils::Debug::debug("ARMInstructionScheduling: 控制流依赖分析完成 - 发现 " +
                       std::to_string(dependencyCount) + " 个依赖");
    return dependencyCount;
}

int ARMInstructionScheduling::addConservativeSchedulingConstraints(ARMBasicBlock* bb, DependencyGraph& graph) {
    const auto& instructions = bb->getInstructions();
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 添加保守调度约束");

    // 在高频基本块中，对所有可能有副作用的指令添加顺序依赖
    for (size_t i = 0; i < instructions.size(); ++i) {
        for (size_t j = i + 1; j < instructions.size(); ++j) {
            ARMInstruction* inst1 = instructions[i].get();
            ARMInstruction* inst2 = instructions[j].get();

            // 如果任一指令可能有副作用，添加依赖
            if (hasSideEffects(inst1) || hasSideEffects(inst2)) {
                ScheduleNode* node1 = graph.getNode(inst1);
                ScheduleNode* node2 = graph.getNode(inst2);

                if (node1 && node2) {
                    graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                    dependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加保守约束 - 指令" +
                                       std::to_string(i) + " -> 指令" + std::to_string(j));
                }
            }
        }
    }

    return dependencyCount;
}

int ARMInstructionScheduling::addLoopSchedulingConstraints(ARMBasicBlock* bb, DependencyGraph& graph,
                                                         const Analysis::BlockCFGInfo& blockInfo) {
    const auto& instructions = bb->getInstructions();
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 添加循环调度约束");

    // 在循环中，内存操作需要更保守的调度
    for (size_t i = 0; i < instructions.size(); ++i) {
        for (size_t j = i + 1; j < instructions.size(); ++j) {
            ARMInstruction* inst1 = instructions[i].get();
            ARMInstruction* inst2 = instructions[j].get();

            // 循环中的内存操作保持顺序
            if (isMemoryInstruction(inst1) && isMemoryInstruction(inst2)) {
                ScheduleNode* node1 = graph.getNode(inst1);
                ScheduleNode* node2 = graph.getNode(inst2);

                if (node1 && node2) {
                    graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                    dependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加循环内存依赖");
                }
            }

            // 深度嵌套循环中，所有指令都保持相对顺序
            if (blockInfo.loopNestingLevel >= 2) {
                ScheduleNode* node1 = graph.getNode(inst1);
                ScheduleNode* node2 = graph.getNode(inst2);

                if (node1 && node2) {
                    graph.addDependency(node1, node2, DependencyType::CONTROL, 0);
                    dependencyCount++;

                    Utils::Debug::debug("ARMInstructionScheduling: 添加深度嵌套循环约束");
                }
            }
        }
    }

    return dependencyCount;
}

int ARMInstructionScheduling::addLoopHeaderConstraints(ARMBasicBlock* bb, DependencyGraph& graph) {
    const auto& instructions = bb->getInstructions();
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 添加循环头约束");

    // 循环头中的分支指令必须最后执行
    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* inst = instructions[i].get();
        if (isBranchInstruction(inst)) {
            ScheduleNode* branchNode = graph.getNode(inst);
            if (!branchNode) continue;

            // 所有非分支指令必须在分支指令之前执行
            for (size_t j = 0; j < instructions.size(); ++j) {
                if (i == j) continue;

                ARMInstruction* otherInst = instructions[j].get();
                if (!isBranchInstruction(otherInst)) {
                    ScheduleNode* otherNode = graph.getNode(otherInst);
                    if (otherNode) {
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

int ARMInstructionScheduling::addSuccessorBasedConstraints(ARMBasicBlock* bb, DependencyGraph& graph,
                                                         const Analysis::BlockCFGInfo& blockInfo) {
    int dependencyCount = 0;

    Utils::Debug::debug("ARMInstructionScheduling: 添加基于后继关系的约束");

    // 如果基本块有多个后继，说明有分支，需要保守调度
    if (blockInfo.successors.size() > 1) {
        Utils::Debug::debug("ARMInstructionScheduling: 多后继基本块 - 应用分支约束");

        const auto& instructions = bb->getInstructions();

        // 在有分支的基本块中，确保条件设置指令在分支指令之前
        for (size_t i = 0; i < instructions.size(); ++i) {
            ARMInstruction* inst1 = instructions[i].get();
            if (affectsFlags(inst1)) {
                ScheduleNode* producer = graph.getNode(inst1);
                if (!producer) continue;

                // 查找后续的分支指令
                for (size_t j = i + 1; j < instructions.size(); ++j) {
                    ARMInstruction* inst2 = instructions[j].get();
                    if (isBranchInstruction(inst2)) {
                        ScheduleNode* consumer = graph.getNode(inst2);
                        if (consumer) {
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
// 优先级计算辅助方法实现
// ============================================================================

int ARMInstructionScheduling::calculateInstructionTypePriority(const ARMInstruction* inst) const {
    if (!inst) {
        return 0;
    }

    // 基于ARM Cortex-A53的指令类型优先级
    switch (inst->getType()) {
        // 高优先级：高延迟指令应该尽早调度
        case ARMInstrType::SDIV:
            Utils::Debug::debug("ARMInstructionScheduling: 除法指令 - 高优先级");
            return 100; // 除法指令延迟最高，优先级最高

        case ARMInstrType::MUL:
            Utils::Debug::debug("ARMInstructionScheduling: 乘法指令 - 中高优先级");
            return 50; // 乘法指令延迟较高

        // 中等优先级：Load指令
        case ARMInstrType::LDR:
        case ARMInstrType::LDP:
        case ARMInstrType::LD1:
            Utils::Debug::debug("ARMInstructionScheduling: Load指令 - 中等优先级");
            return 30; // Load指令有延迟，但可以流水线化

        // 中低优先级：浮点指令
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
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV:
            Utils::Debug::debug("ARMInstructionScheduling: 浮点/向量指令 - 中低优先级");
            return 20;

        // 低优先级：简单整数指令
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::NEG:
        case ARMInstrType::CSET:
        case ARMInstrType::ADRP:
            Utils::Debug::debug("ARMInstructionScheduling: 简单整数指令 - 低优先级");
            return 10;

        // 最低优先级：Store和分支指令
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::ST1:
            Utils::Debug::debug("ARMInstructionScheduling: Store指令 - 最低优先级");
            return 5; // Store指令可以延迟执行

        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
            Utils::Debug::debug("ARMInstructionScheduling: 比较指令 - 低优先级");
            return 8;

        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::BL:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::RET:
            Utils::Debug::debug("ARMInstructionScheduling: 分支指令 - 最低优先级");
            return 1; // 分支指令通常在最后执行

        default:
            Utils::Debug::error("ARMInstructionScheduling: 未识别的指令类型在calculateInstructionTypePriority: " +
                               std::to_string(static_cast<int>(inst->getType())));
            return 10;
    }
}

int ARMInstructionScheduling::calculateLatencyPriority(const ARMInstruction* inst) const {
    if (!inst) {
        return 0;
    }

    int latency = ARMSchedulingModel::getLatency(const_cast<ARMInstruction*>(inst));

    // 延迟越高，优先级越高（权重系数为5）
    int latencyPriority = latency * 5;

    Utils::Debug::debug("ARMInstructionScheduling: 指令延迟: " + std::to_string(latency) +
                       " 周期，延迟优先级: " + std::to_string(latencyPriority));

    return latencyPriority;
}

int ARMInstructionScheduling::calculateResourceBalancePriority(const ARMInstruction* inst) const {
    if (!inst) {
        return 0;
    }

    ARMResourceType resourceType = ARMSchedulingModel::getResourceType(const_cast<ARMInstruction*>(inst));

    // 基于Cortex-A53的资源平衡策略
    int resourcePriority = 0;

    switch (resourceType) {
        case ARMResourceType::INTEGER_MUL:
            // 乘法器资源稀缺，优先使用
            resourcePriority = 15;
            Utils::Debug::debug("ARMInstructionScheduling: 乘法器资源 - 高优先级");
            break;

        case ARMResourceType::LOAD_STORE:
            // Load/Store单元独立，中等优先级
            resourcePriority = 10;
            Utils::Debug::debug("ARMInstructionScheduling: Load/Store资源 - 中等优先级");
            break;

        case ARMResourceType::INTEGER_ALU0:
        case ARMResourceType::INTEGER_ALU1:
            // ALU资源相对充足，低优先级
            resourcePriority = 5;
            Utils::Debug::debug("ARMInstructionScheduling: ALU资源 - 低优先级");
            break;

        case ARMResourceType::BRANCH:
            // 分支单元独立，但通常在最后执行
            resourcePriority = 2;
            Utils::Debug::debug("ARMInstructionScheduling: 分支资源 - 最低优先级");
            break;

        case ARMResourceType::NEON_SIMD:
            // NEON单元独立，中等优先级
            resourcePriority = 8;
            Utils::Debug::debug("ARMInstructionScheduling: NEON资源 - 中等优先级");
            break;

        default:
            resourcePriority = 5;
            Utils::Debug::debug("ARMInstructionScheduling: 未知资源类型 - 默认优先级");
            break;
    }

    return resourcePriority;
}

int ARMInstructionScheduling::calculateDualIssuePriority(const ARMInstruction* inst) const {
    if (!inst) {
        return 0;
    }

    bool canDualIssue = ARMSchedulingModel::canDualIssue(const_cast<ARMInstruction*>(inst));

    int dualIssuePriority = 0;
    if (canDualIssue) {
        // 可以双发射的指令有额外优先级
        dualIssuePriority = 8;
        Utils::Debug::debug("ARMInstructionScheduling: 指令支持双发射 - 额外优先级: " +
                           std::to_string(dualIssuePriority));
    } else {
        Utils::Debug::debug("ARMInstructionScheduling: 指令不支持双发射 - 无额外优先级");
    }

    return dualIssuePriority;
}

// ============================================================================
// List Scheduling算法实现
// ============================================================================

bool ARMInstructionScheduling::performListScheduling(DependencyGraph& graph) {
    Utils::Debug::debug("ARMInstructionScheduling: 开始执行List Scheduling算法");

    // 初始化资源使用表
    resourceUsage.clear();
    resourceUsage.resize(maxScheduleTime, std::vector<bool>(static_cast<int>(ARMResourceType::UNKNOWN) + 1, false));
    currentScheduleTime = 0;

    // 重置所有节点的调度状态
    graph.resetScheduleState();

    // 初始化Ready List
    std::vector<ScheduleNode*> readyList = initializeReadyList(graph);
    Utils::Debug::debug("ARMInstructionScheduling: 初始Ready List包含 " + std::to_string(readyList.size()) + " 个节点");

    int scheduledCount = 0;
    int totalNodes = static_cast<int>(graph.getNodes().size());

    // 主调度循环
    while (!readyList.empty() && currentScheduleTime < maxScheduleTime) {
        Utils::Debug::debug("ARMInstructionScheduling: 调度周期 " + std::to_string(currentScheduleTime) +
                           ", Ready List大小: " + std::to_string(readyList.size()));

        // 选择下一个要调度的节点
        ScheduleNode* selectedNode = selectNextNode(readyList);
        if (!selectedNode) {
            Utils::Debug::debug("ARMInstructionScheduling: 无法选择节点，调度失败");
            return false;
        }

        // 计算最早可调度时间
        int earliestTime = calculateEarliestTime(selectedNode);
        int scheduleTime = std::max(currentScheduleTime, earliestTime);

        Utils::Debug::debug("ARMInstructionScheduling: 选择节点调度 - 指令类型: " +
                           std::to_string(static_cast<int>(selectedNode->instruction->getType())) +
                           ", 最早时间: " + std::to_string(earliestTime) +
                           ", 调度时间: " + std::to_string(scheduleTime));

        // 检查资源可用性
        if (!isResourceAvailable(selectedNode, scheduleTime)) {
            // 寻找下一个可用时间
            while (scheduleTime < maxScheduleTime && !isResourceAvailable(selectedNode, scheduleTime)) {
                scheduleTime++;
            }

            if (scheduleTime >= maxScheduleTime) {
                Utils::Debug::debug("ARMInstructionScheduling: 无法找到可用资源，调度失败");
                return false;
            }

            Utils::Debug::debug("ARMInstructionScheduling: 资源冲突，延迟到时间: " + std::to_string(scheduleTime));
        }

        // 调度节点
        scheduleNode(selectedNode, scheduleTime, graph);
        scheduledCount++;

        // 更新Ready List
        updateReadyList(readyList, selectedNode, graph);

        // 更新当前时间
        currentScheduleTime = scheduleTime + 1;

        Utils::Debug::debug("ARMInstructionScheduling: 已调度 " + std::to_string(scheduledCount) +
                           "/" + std::to_string(totalNodes) + " 个节点");
    }

    // 检查是否所有节点都被调度
    if (scheduledCount == totalNodes) {
        Utils::Debug::debug("ARMInstructionScheduling: List Scheduling成功完成，所有 " +
                           std::to_string(totalNodes) + " 个节点已调度");
        return true;
    } else {
        Utils::Debug::debug("ARMInstructionScheduling: List Scheduling失败，仅调度了 " +
                           std::to_string(scheduledCount) + "/" + std::to_string(totalNodes) + " 个节点");
        return false;
    }
}

std::vector<ScheduleNode*> ARMInstructionScheduling::initializeReadyList(const DependencyGraph& graph) {
    std::vector<ScheduleNode*> readyList;

    // 找到所有没有前驱的节点（根节点）
    for (const auto& node : graph.getNodes()) {
        if (node->predecessors.empty()) {
            readyList.push_back(node.get());
            Utils::Debug::debug("ARMInstructionScheduling: 添加根节点到Ready List - 指令类型: " +
                               std::to_string(static_cast<int>(node->instruction->getType())));
        }
    }

    return readyList;
}

ScheduleNode* ARMInstructionScheduling::selectNextNode(std::vector<ScheduleNode*>& readyList) {
    if (readyList.empty()) {
        return nullptr;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 开始选择下一个节点，候选数量: " + std::to_string(readyList.size()));

    // 计算所有候选节点的优先级
    ScheduleNode* bestNode = nullptr;
    int bestPriority = -1;
    size_t bestIndex = 0;

    for (size_t i = 0; i < readyList.size(); ++i) {
        ScheduleNode* node = readyList[i];
        int priority = calculateARMSchedulingPriority(node->instruction);
        node->priority = priority;

        Utils::Debug::debug("ARMInstructionScheduling: 候选节点 " + std::to_string(i) +
                           " - 指令类型: " + std::to_string(static_cast<int>(node->instruction->getType())) +
                           ", 优先级: " + std::to_string(priority));

        if (priority > bestPriority) {
            bestPriority = priority;
            bestNode = node;
            bestIndex = i;
        }
    }

    if (bestNode) {
        // 从Ready List中移除选中的节点
        readyList.erase(readyList.begin() + bestIndex);
        Utils::Debug::debug("ARMInstructionScheduling: 选择节点 - 指令类型: " +
                           std::to_string(static_cast<int>(bestNode->instruction->getType())) +
                           ", 最高优先级: " + std::to_string(bestPriority));
    }

    return bestNode;
}

void ARMInstructionScheduling::scheduleNode(ScheduleNode* node, int scheduleTime, DependencyGraph& graph) {
    if (!node) {
        return;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 调度节点 - 指令类型: " +
                       std::to_string(static_cast<int>(node->instruction->getType())) +
                       ", 时间: " + std::to_string(scheduleTime));

    // 设置调度信息
    node->scheduled = true;
    node->scheduleTime = scheduleTime;

    // 更新资源使用
    updateResourceUsage(node, scheduleTime);

    Utils::Debug::debug("ARMInstructionScheduling: 节点调度完成");
}

void ARMInstructionScheduling::updateReadyList(std::vector<ScheduleNode*>& readyList,
                                              ScheduleNode* scheduledNode,
                                              const DependencyGraph& graph) {
    if (!scheduledNode) {
        return;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 更新Ready List，检查 " +
                       std::to_string(scheduledNode->successors.size()) + " 个后继节点");

    // 检查所有后继节点
    for (ScheduleNode* successor : scheduledNode->successors) {
        if (successor->scheduled) {
            continue; // 已经调度的节点跳过
        }

        // 检查是否所有前驱都已调度
        bool allPredecessorsScheduled = true;
        for (ScheduleNode* predecessor : successor->predecessors) {
            if (!predecessor->scheduled) {
                allPredecessorsScheduled = false;
                break;
            }
        }

        if (allPredecessorsScheduled) {
            // 检查是否已经在Ready List中
            bool alreadyInList = false;
            for (ScheduleNode* readyNode : readyList) {
                if (readyNode == successor) {
                    alreadyInList = true;
                    break;
                }
            }

            if (!alreadyInList) {
                readyList.push_back(successor);
                Utils::Debug::debug("ARMInstructionScheduling: 添加新节点到Ready List - 指令类型: " +
                                   std::to_string(static_cast<int>(successor->instruction->getType())));
            }
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: Ready List更新完成，当前大小: " + std::to_string(readyList.size()));
}

int ARMInstructionScheduling::calculateEarliestTime(ScheduleNode* node) const {
    if (!node) {
        return 0;
    }

    int earliestTime = 0;

    // 基于所有前驱节点的完成时间计算最早时间
    for (ScheduleNode* predecessor : node->predecessors) {
        if (predecessor->scheduled) {
            int predecessorFinishTime = predecessor->scheduleTime + predecessor->latency;
            earliestTime = std::max(earliestTime, predecessorFinishTime);
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 计算最早时间 - 指令类型: " +
                       std::to_string(static_cast<int>(node->instruction->getType())) +
                       ", 最早时间: " + std::to_string(earliestTime));

    return earliestTime;
}

bool ARMInstructionScheduling::isResourceAvailable(ScheduleNode* node, int time) const {
    if (!node || time >= maxScheduleTime) {
        return false;
    }

    ARMResourceType resourceType = ARMSchedulingModel::getResourceType(node->instruction);
    int resourceIndex = static_cast<int>(resourceType);

    // 检查资源在指定时间是否可用
    bool available = !resourceUsage[time][resourceIndex];

    Utils::Debug::debug("ARMInstructionScheduling: 检查资源可用性 - 时间: " + std::to_string(time) +
                       ", 资源类型: " + std::to_string(resourceIndex) +
                       ", 可用: " + (available ? "是" : "否"));

    return available;
}

void ARMInstructionScheduling::updateResourceUsage(ScheduleNode* node, int time) {
    if (!node || time >= maxScheduleTime) {
        return;
    }

    ARMResourceType resourceType = ARMSchedulingModel::getResourceType(node->instruction);
    int resourceIndex = static_cast<int>(resourceType);

    // 标记资源在指定时间被使用
    resourceUsage[time][resourceIndex] = true;

    Utils::Debug::debug("ARMInstructionScheduling: 更新资源使用 - 时间: " + std::to_string(time) +
                       ", 资源类型: " + std::to_string(resourceIndex));
}

bool ARMInstructionScheduling::applySchedulingResults(ARMBasicBlock* block, DependencyGraph& graph) {
    if (!block) {
        Utils::Debug::debug("ARMInstructionScheduling: applySchedulingResults - 基本块为空");
        return false;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 开始应用调度结果 - 基本块: " + block->getName());

    // 1. 获取按调度时间排序的节点
    std::vector<ScheduleNode*> sortedNodes = getSortedScheduledNodes(graph);

    if (sortedNodes.empty()) {
        Utils::Debug::debug("ARMInstructionScheduling: 没有调度节点，跳过应用");
        return true;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 获得 " + std::to_string(sortedNodes.size()) + " 个已调度节点");

    // 调度结果验证已删除 - 简单验证无法发现真正的调度问题

    // 3. 重新排列基本块中的指令序列
    Utils::Debug::debug("ARMInstructionScheduling: 开始重新排列指令序列");

    // 获取基本块的指令向量引用
    auto& instructions = block->getInstructions();

    if (instructions.size() != sortedNodes.size()) {
        Utils::Debug::debug("ARMInstructionScheduling: 指令数量不匹配 - 基本块: " +
                           std::to_string(instructions.size()) + ", 调度节点: " +
                           std::to_string(sortedNodes.size()));
        return false;
    }

    // 创建新的指令序列，按调度顺序排列
    std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
    newInstructions.reserve(sortedNodes.size());

    // 创建指令指针到索引的映射
    std::unordered_map<ARMInstruction*, size_t> instrToIndex;
    for (size_t i = 0; i < instructions.size(); ++i) {
        instrToIndex[instructions[i].get()] = i;
    }

    // 按调度顺序重新排列指令
    int reorderedCount = 0;  // 统计真正重排的指令数量

    for (size_t i = 0; i < sortedNodes.size(); ++i) {
        ScheduleNode* node = sortedNodes[i];
        if (!node || !node->instruction) {
            Utils::Debug::debug("ARMInstructionScheduling: 发现空节点，跳过");
            continue;
        }

        // 找到对应的指令在原序列中的位置
        auto it = instrToIndex.find(node->instruction);
        if (it == instrToIndex.end()) {
            Utils::Debug::debug("ARMInstructionScheduling: 无法找到指令在原序列中的位置");
            return false;
        }

        size_t originalIndex = it->second;

        // 只有当新位置与原位置不同时才输出重排信息
        if (i != originalIndex) {
            // 获取指令类型的可读名称
            std::string instName = ::ARM::InstructionSet::getOpcodeName(node->instruction->getType());

            Utils::Debug::debug("ARMInstructionScheduling: 重排指令 " + std::to_string(i) +
                               " - " + instName +
                               " (类型:" + std::to_string(static_cast<int>(node->instruction->getType())) + ")" +
                               ", 调度时间: " + std::to_string(node->scheduleTime) +
                               ", 原位置: " + std::to_string(originalIndex));
            reorderedCount++;
        }

        // 移动指令到新序列
        newInstructions.push_back(std::move(instructions[originalIndex]));
    }

    // 输出总结性日志
    if (reorderedCount > 0) {
        Utils::Debug::debug("ARMInstructionScheduling: 指令重排完成，共重排了 " +
                           std::to_string(reorderedCount) + " 条指令");
    } else {
        Utils::Debug::debug("ARMInstructionScheduling: 指令顺序已是最优，无需重排");
    }

    Utils::Debug::debug("ARMInstructionScheduling: 新指令序列包含 " + std::to_string(newInstructions.size()) + " 条指令");

    // 4. 更新基本块的指令序列
    try {
        // 用新序列替换原序列
        instructions = std::move(newInstructions);

        Utils::Debug::debug("ARMInstructionScheduling: 基本块指令序列更新完成");

    } catch (const std::exception& e) {
        Utils::Debug::debug("ARMInstructionScheduling: 基本块更新失败: " + std::string(e.what()));
        return false;
    }

    Utils::Debug::debug("ARMInstructionScheduling: 调度结果应用成功");
    return true;
}

std::vector<ScheduleNode*> ARMInstructionScheduling::getSortedScheduledNodes(const DependencyGraph& graph) {
    std::vector<ScheduleNode*> scheduledNodes;

    // 收集所有已调度的节点
    for (const auto& node : graph.getNodes()) {
        if (node->scheduled) {
            scheduledNodes.push_back(node.get());
        }
    }

    Utils::Debug::debug("ARMInstructionScheduling: 收集到 " + std::to_string(scheduledNodes.size()) + " 个已调度节点");

    // 按调度时间排序
    std::sort(scheduledNodes.begin(), scheduledNodes.end(),
              [](const ScheduleNode* a, const ScheduleNode* b) {
                  return a->scheduleTime < b->scheduleTime;
              });

    // 打印排序结果
    for (size_t i = 0; i < scheduledNodes.size(); ++i) {
        Utils::Debug::debug("ARMInstructionScheduling: 排序后节点 " + std::to_string(i) +
                           " - 指令类型: " + std::to_string(static_cast<int>(scheduledNodes[i]->instruction->getType())) +
                           ", 调度时间: " + std::to_string(scheduledNodes[i]->scheduleTime));
    }

    return scheduledNodes;
}



} // namespace ARM
} // namespace Target