/**
 * @file ARMInstructionScheduling.h
 * @brief ARM指令调度Pass实现
 * 
 * 本文件定义了ARM指令调度Pass，在寄存器分配前对指令进行重排序优化，
 * 以提升指令级并行度和执行效率。
 */

#ifndef ARM_INSTRUCTION_SCHEDULING_H
#define ARM_INSTRUCTION_SCHEDULING_H

#include "passes/ARMPassNew.h"
#include "ARM.h"
#include "passes/analysis/ARMControlFlowAnalysis.h"
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <memory>

namespace Target {
namespace ARM {

// 前向声明
class ARMInstruction;
class ARMBasicBlock;
class ARMFunction;

/**
 * @brief 依赖类型枚举
 */
enum class DependencyType {
    DATA_RAW,    // Read After Write (真依赖)
    DATA_WAR,    // Write After Read (反依赖)
    DATA_WAW,    // Write After Write (输出依赖)
    CONTROL,     // 控制依赖
    MEMORY,      // 内存依赖
    RESOURCE     // 资源依赖
};

/**
 * @brief ARM Cortex-A53资源类型枚举
 *
 * 基于Cortex-A53的实际执行单元配置：
 * - 2个整数ALU (ALU0, ALU1)
 * - 1个整数乘法器 (共享ALU1)
 * - 1个Load/Store单元
 * - 1个分支单元
 * - 1个NEON SIMD单元
 */
enum class ARMResourceType {
    INTEGER_ALU0,    // 整数ALU0 (简单算术、逻辑、移位)
    INTEGER_ALU1,    // 整数ALU1 (简单算术、逻辑、乘法)
    INTEGER_MUL,     // 整数乘法器 (共享ALU1)
    LOAD_STORE,      // 内存访问单元
    BRANCH,          // 分支单元
    NEON_SIMD,       // NEON SIMD单元
    UNKNOWN          // 未知资源类型
};

/**
 * @brief 调度节点结构
 *
 * 表示依赖图中的一个节点，对应一条ARM指令
 * 针对ARM Cortex-A53进行优化
 */
struct ScheduleNode {
    ARMInstruction* instruction;           // 对应的ARM指令
    std::vector<ScheduleNode*> predecessors; // 数据依赖的前驱
    std::vector<ScheduleNode*> successors;   // 数据依赖的后继

    // 调度属性
    int latency;                          // 指令延迟 (基于Cortex-A53)
    int earliestTime;                     // 最早可调度时间
    int priority;                         // 调度优先级
    bool scheduled;                       // 是否已调度
    int scheduleTime;                     // 实际调度时间
    int issueSlot;                        // 发射槽位 (0或1，Cortex-A53双发射)

    // ARM Cortex-A53特定属性
    ARMResourceType resourceType;         // 使用的执行单元类型
    bool canDualIssue;                    // 是否可以双发射
    int registerPressure;                 // 寄存器压力贡献
    int criticalPathLength;               // 关键路径长度

    // 依赖统计
    int numDataDeps;                      // 数据依赖数量
    int numMemoryDeps;                    // 内存依赖数量
    int numControlDeps;                   // 控制依赖数量

    ScheduleNode(ARMInstruction* inst)
        : instruction(inst), latency(1), earliestTime(0), priority(0),
          scheduled(false), scheduleTime(-1), issueSlot(-1),
          resourceType(ARMResourceType::INTEGER_ALU0), canDualIssue(true),
          registerPressure(0), criticalPathLength(0),
          numDataDeps(0), numMemoryDeps(0), numControlDeps(0) {}

    /**
     * @brief 重置调度状态
     */
    void reset() {
        scheduled = false;
        scheduleTime = -1;
        issueSlot = -1;
        earliestTime = 0;
        priority = 0;
    }

    /**
     * @brief 检查是否可以与另一个节点双发射
     */
    bool canDualIssueWith(const ScheduleNode* other) const;

    /**
     * @brief 计算到图末尾的最长路径
     */
    int calculatePathToEnd() const;
};

/**
 * @brief 依赖关系结构
 */
struct Dependency {
    ScheduleNode* producer;
    ScheduleNode* consumer;
    DependencyType type;
    int latency;                         // 依赖延迟
    
    Dependency(ScheduleNode* prod, ScheduleNode* cons, DependencyType t, int lat = 0)
        : producer(prod), consumer(cons), type(t), latency(lat) {}
};

/**
 * @brief ARM Cortex-A53调度模型类
 *
 * 提供Cortex-A53特定的指令延迟信息和资源模型
 */
class ARMSchedulingModel {
public:
    /**
     * @brief 获取指令延迟 (基于Cortex-A53)
     */
    static int getLatency(ARMInstruction* inst);

    /**
     * @brief 获取指令使用的资源类型
     */
    static ARMResourceType getResourceType(ARMInstruction* inst);

    /**
     * @brief 获取指令吞吐量 (每周期发射数)
     */
    static int getThroughput(ARMInstruction* inst);

    /**
     * @brief 检查两个指令是否有资源冲突
     */
    static bool hasResourceConflict(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 获取资源容量
     */
    static int getResourceCapacity(ARMResourceType resType);

    /**
     * @brief 检查指令是否可以双发射
     */
    static bool canDualIssue(ARMInstruction* inst);

    /**
     * @brief 获取指令的发射端口偏好
     */
    static std::vector<ARMResourceType> getPreferredPorts(ARMInstruction* inst);

    /**
     * @brief 计算两个指令间的最小间隔
     */
    static int getMinimumInterval(ARMInstruction* inst1, ARMInstruction* inst2);

    /**
     * @brief 检查指令是否为高延迟指令
     */
    static bool isHighLatencyInstruction(ARMInstruction* inst);

    /**
     * @brief 获取指令的微操作数量
     */
    static int getMicroOpCount(ARMInstruction* inst);

    /**
     * @brief 获取Cortex-A53的流水线深度
     */
    static constexpr int getPipelineDepth() { return 8; }

    /**
     * @brief 获取最大发射宽度
     */
    static constexpr int getMaxIssueWidth() { return 2; }

    /**
     * @brief 获取分支预测错误惩罚
     */
    static constexpr int getBranchMispredictPenalty() { return 8; }
};

/**
 * @brief 依赖图类
 *
 * 管理调度节点和依赖关系，针对ARM Cortex-A53优化
 */
class DependencyGraph {
public:
    DependencyGraph() = default;
    ~DependencyGraph();

    /**
     * @brief 添加调度节点
     */
    ScheduleNode* addNode(ARMInstruction* inst);

    /**
     * @brief 添加依赖关系
     */
    void addDependency(ScheduleNode* producer, ScheduleNode* consumer,
                      DependencyType type, int latency = 0);

    /**
     * @brief 获取所有节点
     */
    const std::vector<std::unique_ptr<ScheduleNode>>& getNodes() const { return nodes; }

    /**
     * @brief 获取所有依赖关系
     */
    const std::vector<Dependency>& getDependencies() const { return dependencies; }

    /**
     * @brief 获取指定指令的节点
     */
    ScheduleNode* getNode(ARMInstruction* inst) const;

    /**
     * @brief 清空图
     */
    void clear();

    /**
     * @brief 重置所有节点的调度状态
     */
    void resetScheduleState();

    /**
     * @brief 计算关键路径长度
     */
    int calculateCriticalPathLength(ScheduleNode* node) const;

    /**
     * @brief 获取没有前驱的节点（根节点）
     */
    std::vector<ScheduleNode*> getRootNodes() const;

    /**
     * @brief 获取没有后继的节点（叶节点）
     */
    std::vector<ScheduleNode*> getLeafNodes() const;

    /**
     * @brief 计算图的总关键路径长度
     */
    int calculateTotalCriticalPath() const;

    /**
     * @brief 验证图的一致性
     */
    bool validateGraph() const;

    /**
     * @brief 获取可以双发射的节点对
     */
    std::vector<std::pair<ScheduleNode*, ScheduleNode*>> getDualIssueablePairs() const;

    /**
     * @brief 计算寄存器压力
     */
    int calculateRegisterPressure() const;

    /**
     * @brief 打印图的调试信息
     */
    void printDebugInfo() const;

private:
    std::vector<std::unique_ptr<ScheduleNode>> nodes;
    std::vector<Dependency> dependencies;
    std::unordered_map<ARMInstruction*, ScheduleNode*> instToNode;

    // 缓存的计算结果
    mutable int cachedCriticalPath = -1;
    mutable bool criticalPathValid = false;

    /**
     * @brief 使缓存失效
     */
    void invalidateCache();

    /**
     * @brief DFS检测环
     */
    bool hasCycleDFS(ScheduleNode* node, std::unordered_set<ScheduleNode*>& visited,
                     std::unordered_set<ScheduleNode*>& recursionStack) const;
};

/**
 * @brief ARM指令调度Pass
 *
 * 针对ARM64流水线特性进行指令调度优化。
 * 在寄存器分配前执行，利用虚拟寄存器的灵活性进行优化。
 */
class ARMInstructionScheduling : public PreRegAllocPass {
public:
    ARMInstructionScheduling() = default;
    ~ARMInstructionScheduling() = default;

    /**
     * @brief 在函数上运行调度Pass
     */
    bool runOnFunction(ARMFunction* func) override;
    
    /**
     * @brief 获取Pass名称
     */
    std::string getName() const override {
        return "ARMInstructionScheduling";
    }
    
    /**
     * @brief 获取最小优化级别
     */
    int getMinOptLevel() const override { return 1; }
    
    /**
     * @brief 获取Pass优先级
     */
    int getPriority() const override { return 50; }
    
    /**
     * @brief 获取依赖的Pass
     */
    std::vector<std::string> getRequiredPasses() const override {
        return {}; // 暂时不依赖其他Pass
    }
    
    /**
     * @brief 获取会被无效化的Pass
     */
    std::vector<std::string> getInvalidatedPasses() const override {
        return {}; // 调度不会使其他分析无效
    }

private:


    /**
     * @brief 执行ARM64优化的列表调度
     */
    bool performARMListScheduling(ARMBasicBlock* block);

    /**
     * @brief 计算ARM64指令的调度优先级
     */
    int calculateARMSchedulingPriority(const ARMInstruction* inst) const;

    /**
     * @brief 检查ARM64特定的资源冲突
     */
    bool hasARMResourceConflict(const ARMInstruction* inst1,
                               const ARMInstruction* inst2) const;

    /**
     * @brief 获取ARM64指令延迟
     */
    int getARMInstructionLatency(const ARMInstruction* inst) const;

    // ============================================================================
    // 内部辅助方法
    // ============================================================================

    /**
     * @brief 判断基本块是否应该进行调度
     */
    bool shouldScheduleBlock(ARMBasicBlock* bb) const;

    /**
     * @brief 判断指令是否为分支指令
     */
    static bool isBranchInstruction(ARMInstruction* inst);

    // ============================================================================
    // 依赖分析辅助方法
    // ============================================================================

    /**
     * @brief 获取指令定义的寄存器集合
     */
    std::unordered_set<int> getDefinedRegisters(ARMInstruction* inst) const;

    /**
     * @brief 获取指令使用的寄存器集合
     */
    std::unordered_set<int> getUsedRegisters(ARMInstruction* inst) const;

    /**
     * @brief 检查两个指令是否有数据依赖
     */
    DependencyType checkDataDependency(ARMInstruction* inst1, ARMInstruction* inst2) const;

    /**
     * @brief 分析基本块内的数据依赖
     */
    void analyzeDataDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 分析基本块内的控制依赖
     */
    void analyzeControlDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 分析基本块内的内存依赖
     */
    void analyzeMemoryDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 分析基本块内的函数调用依赖
     */
    void analyzeFunctionCallDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 判断指令是否为内存指令
     */
    static bool isMemoryInstruction(ARMInstruction* inst);

    /**
     * @brief 判断指令是否为函数调用指令
     */
    static bool isCallInstruction(ARMInstruction* inst);

    /**
     * @brief 判断指令是否为条件指令
     */
    static bool isConditionalInstruction(ARMInstruction* inst);

    /**
     * @brief 判断指令是否影响标志位
     */
    static bool affectsFlags(ARMInstruction* inst);

    /**
     * @brief 判断指令是否依赖标志位
     */
    static bool dependsOnFlags(ARMInstruction* inst);

    /**
     * @brief 判断指令是否有副作用
     */
    static bool hasSideEffects(ARMInstruction* inst);

    /**
     * @brief 分析条件码依赖（CMP -> 条件指令）
     */
    int analyzeConditionCodeDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 分析分支指令的控制依赖
     */
    int analyzeBranchControlDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 利用控制流分析结果进行控制依赖分析
     */
    int analyzeControlFlowDependencies(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 为高频基本块添加保守调度约束
     */
    int addConservativeSchedulingConstraints(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 为循环中的基本块添加调度约束
     */
    int addLoopSchedulingConstraints(ARMBasicBlock* bb, DependencyGraph& graph,
                                   const Analysis::BlockCFGInfo& blockInfo);

    /**
     * @brief 为循环头基本块添加特殊约束
     */
    int addLoopHeaderConstraints(ARMBasicBlock* bb, DependencyGraph& graph);

    /**
     * @brief 基于前驱后继关系添加约束
     */
    int addSuccessorBasedConstraints(ARMBasicBlock* bb, DependencyGraph& graph,
                                   const Analysis::BlockCFGInfo& blockInfo);

    // ============================================================================
    // 优先级计算辅助方法
    // ============================================================================

    /**
     * @brief 计算指令类型基础优先级
     */
    int calculateInstructionTypePriority(const ARMInstruction* inst) const;

    /**
     * @brief 计算延迟优先级
     */
    int calculateLatencyPriority(const ARMInstruction* inst) const;

    /**
     * @brief 计算资源平衡优先级
     */
    int calculateResourceBalancePriority(const ARMInstruction* inst) const;

    /**
     * @brief 计算双发射优先级
     */
    int calculateDualIssuePriority(const ARMInstruction* inst) const;

    // ============================================================================
    // List Scheduling算法实现
    // ============================================================================

    /**
     * @brief 执行List Scheduling算法
     */
    bool performListScheduling(DependencyGraph& graph);

    /**
     * @brief 初始化Ready List
     */
    std::vector<ScheduleNode*> initializeReadyList(const DependencyGraph& graph);

    /**
     * @brief 从Ready List中选择下一个要调度的节点
     */
    ScheduleNode* selectNextNode(std::vector<ScheduleNode*>& readyList);

    /**
     * @brief 调度一个节点到指定时间
     */
    void scheduleNode(ScheduleNode* node, int scheduleTime, DependencyGraph& graph);

    /**
     * @brief 更新Ready List，添加新的可调度节点
     */
    void updateReadyList(std::vector<ScheduleNode*>& readyList,
                        ScheduleNode* scheduledNode,
                        const DependencyGraph& graph);

    /**
     * @brief 计算节点的最早可调度时间
     */
    int calculateEarliestTime(ScheduleNode* node) const;

    /**
     * @brief 检查资源可用性
     */
    bool isResourceAvailable(ScheduleNode* node, int time) const;

    /**
     * @brief 更新资源使用表
     */
    void updateResourceUsage(ScheduleNode* node, int time);

    /**
     * @brief 应用调度结果到基本块
     */
    bool applySchedulingResults(ARMBasicBlock* block, DependencyGraph& graph);

    /**
     * @brief 根据调度时间对节点排序
     */
    std::vector<ScheduleNode*> getSortedScheduledNodes(const DependencyGraph& graph);

    /**
     * @brief 验证调度结果的正确性
     */
    bool validateSchedulingResults(const std::vector<ScheduleNode*>& sortedNodes);

private:
    // List Scheduling状态
    std::vector<std::vector<bool>> resourceUsage; // [time][resource] 资源使用表
    int currentScheduleTime = 0;                  // 当前调度时间
    int maxScheduleTime = 1000;                   // 最大调度时间（防止无限循环）

    // 控制流分析器
    Analysis::ARMControlFlowAnalysis controlFlowAnalyzer;
    std::unique_ptr<Analysis::ARMControlFlowInfo> controlFlowInfo;
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTRUCTION_SCHEDULING_H
