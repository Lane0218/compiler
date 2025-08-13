/**
 * @file ARMInstructionScheduling.h
 * @brief ARM指令调度Pass实现
 *
 * 本文件定义了ARM指令调度Pass，在寄存器分配前对指令进行重排序优化，
 * 以提升指令级并行度和执行效率。
 */

#ifndef ARM_INSTRUCTION_SCHEDULING_H
#define ARM_INSTRUCTION_SCHEDULING_H

#include "ARM.h"
#include "passes/ARMPassNew.h"
#include "passes/analysis/ARMControlFlowAnalysis.h"
#include <memory>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace Target
{
namespace ARM
{

    // 前向声明
    class ARMInstruction;
    class ARMBasicBlock;
    class ARMFunction;

    /**
     * @brief 依赖类型枚举
     */
    enum class DependencyType
    {
        DATA_RAW, // Read After Write (真依赖)
        DATA_WAR, // Write After Read (反依赖)
        DATA_WAW, // Write After Write (输出依赖)
        CONTROL, // 控制依赖
        MEMORY, // 内存依赖
        RESOURCE // 资源依赖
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
    enum class ARMResourceType
    {
        INTEGER_ALU0, // 整数ALU0 (简单算术、逻辑、移位)
        INTEGER_ALU1, // 整数ALU1 (简单算术、逻辑、乘法)
        INTEGER_MUL, // 整数乘法器 (共享ALU1)
        LOAD_STORE, // 内存访问单元
        BRANCH, // 分支单元
        NEON_SIMD, // NEON SIMD单元
        UNKNOWN // 未知资源类型
    };

    /**
     * @brief 调度节点结构
     *
     * 表示依赖图中的一个节点，对应一条ARM指令
     * 针对ARM Cortex-A53进行优化
     */
    struct ScheduleNode
    {
        ARMInstruction             *instruction; // 对应的ARM指令
        std::vector<ScheduleNode *> predecessors; // 数据依赖的前驱
        std::vector<ScheduleNode *> successors; // 数据依赖的后继

        // 调度属性
        int  latency; // 指令延迟 (基于Cortex-A53)
        int  earliestTime; // 最早可调度时间
        int  priority; // 调度优先级
        bool scheduled; // 是否已调度
        int  scheduleTime; // 实际调度时间
        int  issueSlot; // 发射槽位 (0或1，Cortex-A53双发射)

        // ARM Cortex-A53特定属性
        ARMResourceType resourceType; // 使用的执行单元类型
        bool            canDualIssue; // 是否可以双发射
        int             registerPressure; // 寄存器压力贡献
        int             criticalPathLength; // 关键路径长度

        // 依赖统计
        int numDataDeps; // 数据依赖数量
        int numMemoryDeps; // 内存依赖数量
        int numControlDeps; // 控制依赖数量

        ScheduleNode(ARMInstruction *inst)
            : instruction(inst)
            , latency(1)
            , earliestTime(0)
            , priority(0)
            , scheduled(false)
            , scheduleTime(-1)
            , issueSlot(-1)
            , resourceType(ARMResourceType::INTEGER_ALU0)
            , canDualIssue(true)
            , registerPressure(0)
            , criticalPathLength(0)
            , numDataDeps(0)
            , numMemoryDeps(0)
            , numControlDeps(0)
        {
        }

        /**
         * @brief 重置调度状态
         */
        void reset()
        {
            scheduled = false;
            scheduleTime = -1;
            issueSlot = -1;
            earliestTime = 0;
            priority = 0;
        }

        /**
         * @brief 计算到图末尾的最长路径
         */
        int calculatePathToEnd() const;
    };

    /**
     * @brief 内存访问信息结构
     *
     * 用于精确的内存别名分析，利用虚拟寄存器的唯一性特点
     */
    struct MemoryAccessInfo
    {
        bool isAllocaAccess = false;        // 是否为alloca变量访问
        bool isGlobalAccess = false;        // 是否为全局变量访问
        bool isPhysicalRegAccess = false;   // 是否基于物理寄存器访问
        bool isStackAccess = false;         // 是否为栈访问(基于SP/FP)

        int baseVReg = -1;                  // 基址虚拟寄存器ID
        int allocaVReg = -1;                // alloca对应的虚拟寄存器ID
        int physicalReg = -1;               // 物理寄存器ID

        std::string globalVar;              // 全局变量名

        int offset = 0;                     // 偏移量
        bool offsetKnown = false;           // 偏移量是否已知
        int accessSize = 4;                 // 访问大小(字节)

        MemoryAccessInfo() = default;

        /**
         * @brief 检查两个内存访问是否可能别名
         */
        bool mayAlias(const MemoryAccessInfo& other) const;

        /**
         * @brief 检查偏移是否重叠
         */
        bool offsetOverlaps(const MemoryAccessInfo& other) const;
    };

    /**
     * @brief 依赖关系结构
     */
    struct Dependency
    {
        ScheduleNode  *producer;
        ScheduleNode  *consumer;
        DependencyType type;
        int            latency; // 依赖延迟

        Dependency(ScheduleNode *prod, ScheduleNode *cons, DependencyType t, int lat = 0)
            : producer(prod)
            , consumer(cons)
            , type(t)
            , latency(lat)
        {
        }
    };

    /**
     * @brief 依赖图类
     *
     * 管理调度节点和依赖关系，针对ARM Cortex-A53优化
     */
    class DependencyGraph
    {
    public:
        DependencyGraph() = default;
        ~DependencyGraph();

        /**
         * @brief 添加调度节点
         */
        ScheduleNode *addNode(ARMInstruction *inst);

        /**
         * @brief 添加依赖关系
         */
        void addDependency(ScheduleNode *producer, ScheduleNode *consumer, DependencyType type, int latency = 0);

        /**
         * @brief 获取所有节点
         */
        const std::vector<std::unique_ptr<ScheduleNode>> &getNodes() const
        {
            return nodes;
        }

        /**
         * @brief 获取指定指令的节点
         */
        ScheduleNode *getNode(ARMInstruction *inst) const;

        /**
         * @brief 清空图
         */
        void clear();

        /**
         * @brief 计算关键路径长度
         */
        int calculateCriticalPathLength(ScheduleNode *node) const;

    private:
        std::vector<std::unique_ptr<ScheduleNode>>           nodes;
        std::vector<Dependency>                              dependencies;
        std::unordered_map<ARMInstruction *, ScheduleNode *> instToNode;

        // 缓存的计算结果
        mutable int  cachedCriticalPath = -1;
        mutable bool criticalPathValid = false;

        /**
         * @brief DFS检测环
         */
        bool hasCycleDFS(ScheduleNode *node, std::unordered_set<ScheduleNode *> &visited, std::unordered_set<ScheduleNode *> &recursionStack) const;
    };

    /**
     * @brief ARM指令调度Pass
     *
     * 针对ARM64流水线特性进行指令调度优化。
     * 在寄存器分配前执行，利用虚拟寄存器的灵活性进行优化。
     */
    class ARMInstructionScheduling : public PreRegAllocPass
    {
    public:
        ARMInstructionScheduling() = default;
        ~ARMInstructionScheduling() = default;

        /**
         * @brief 在函数上运行调度Pass
         */
        bool runOnFunction(ARMFunction *func) override;

        /**
         * @brief 获取Pass名称
         */
        std::string getName() const override
        {
            return "ARMInstructionScheduling";
        }

        /**
         * @brief 获取最小优化级别
         */
        int getMinOptLevel() const override
        {
            return 1;
        }

        /**
         * @brief 获取Pass优先级
         */
        int getPriority() const override
        {
            return 50;
        }

        /**
         * @brief 获取依赖的Pass
         */
        std::vector<std::string> getRequiredPasses() const override
        {
            return {}; // 暂时不依赖其他Pass
        }

        /**
         * @brief 获取会被无效化的Pass
         */
        std::vector<std::string> getInvalidatedPasses() const override
        {
            return {}; // 调度不会使其他分析无效
        }

    private:
        /**
         * @brief 执行ARM64优化的列表调度
         */
        bool processBasicBlock(ARMBasicBlock *block);

        /**
         * @brief 计算ARM64指令的调度优先级
         */
        int calculateARMSchedulingPriority(const ARMInstruction *inst) const;

        // ============================================================================
        // 内部辅助方法
        // ============================================================================

        /**
         * @brief 判断基本块是否应该进行调度
         */
        bool shouldScheduleBlock(ARMBasicBlock *bb) const;

        // ============================================================================
        // 依赖分析辅助方法
        // ============================================================================

        /**
         * @brief 获取指令定义的寄存器集合
         */
        std::unordered_set<int> getDefinedRegisters(ARMInstruction *inst) const;

        /**
         * @brief 获取指令使用的寄存器集合
         */
        std::unordered_set<int> getUsedRegisters(ARMInstruction *inst) const;

        /**
         * @brief 检查两个指令是否有数据依赖
         */
        DependencyType checkDataDependency(ARMInstruction *inst1, ARMInstruction *inst2) const;

        /**
         * @brief 分析基本块内的数据依赖
         */
        void analyzeDataDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 分析基本块内的控制依赖
         */
        void analyzeControlDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 分析基本块内的内存依赖
         */
        void analyzeMemoryDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 从ARM指令中提取内存访问信息
         */
        MemoryAccessInfo extractMemoryInfo(ARMInstruction *inst, ARMFunction *func) const;

        /**
         * @brief 分析两个内存访问是否可能别名
         */
        bool analyzeMemoryAlias(const MemoryAccessInfo &info1, const MemoryAccessInfo &info2) const;

        /**
         * @brief 获取指令的内存访问大小
         */
        int getInstructionAccessSize(ARMInstruction *inst) const;

        /**
         * @brief 分析基本块内的函数调用依赖
         */
        void analyzeFunctionCallDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 分析条件码依赖（CMP -> 条件指令）
         */
        int analyzeConditionCodeDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 分析分支指令的控制依赖
         */
        int analyzeBranchControlDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 利用控制流分析结果进行控制依赖分析
         */
        int analyzeControlFlowDependencies(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 为高频基本块添加保守调度约束
         */
        int addConservativeSchedulingConstraints(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 为循环中的基本块添加调度约束
         */
        int addLoopSchedulingConstraints(ARMBasicBlock *bb, DependencyGraph &graph, const Analysis::BlockCFGInfo &blockInfo);

        /**
         * @brief 为循环头基本块添加特殊约束
         */
        int addLoopHeaderConstraints(ARMBasicBlock *bb, DependencyGraph &graph);

        /**
         * @brief 基于前驱后继关系添加约束
         */
        int addSuccessorBasedConstraints(ARMBasicBlock *bb, DependencyGraph &graph, const Analysis::BlockCFGInfo &blockInfo);

        // ============================================================================
        // 优先级计算辅助方法
        // ============================================================================

        /**
         * @brief 计算资源平衡优先级
         */
        int calculateResourceBalancePriority(const ARMInstruction *inst) const;

        /**
         * @brief 计算双发射优先级
         */
        int calculateDualIssuePriority(const ARMInstruction *inst) const;

        // ============================================================================
        // List Scheduling算法实现
        // ============================================================================

        /**
         * @brief 执行List Scheduling算法
         */
        bool runSchedulingAlgorithm(DependencyGraph &graph);

        /**
         * @brief 初始化Ready List
         */
        std::vector<ScheduleNode *> initializeReadyList(const DependencyGraph &graph);

        /**
         * @brief 从Ready List中选择下一个要调度的节点
         */
        ScheduleNode *selectNextNode(std::vector<ScheduleNode *> &readyList);

        /**
         * @brief 调度一个节点到指定时间
         */
        void scheduleNode(ScheduleNode *node, int scheduleTime);

        /**
         * @brief 更新Ready List，添加新的可调度节点
         */
        void updateReadyList(std::vector<ScheduleNode *> &readyList, ScheduleNode *scheduledNode);

        /**
         * @brief 计算节点的最早可调度时间
         */
        int calculateEarliestTime(ScheduleNode *node) const;

        /**
         * @brief 检查资源可用性
         */
        bool isResourceAvailable(ScheduleNode *node, int time) const;

        /**
         * @brief 更新资源使用表
         */
        void updateResourceUsage(ScheduleNode *node, int time);

        /**
         * @brief 应用调度结果到基本块
         */
        bool applySchedulingResults(ARMBasicBlock *block, DependencyGraph &graph);

        /**
         * @brief 根据调度时间对节点排序
         */
        std::vector<ScheduleNode *> getSortedScheduledNodes(const DependencyGraph &graph);

    private:
        // List Scheduling状态
        std::vector<std::vector<bool>> resourceUsage; // [time][resource] 资源使用表
        int                            currentScheduleTime = 0; // 当前调度时间
        int                            maxScheduleTime = 1000; // 最大调度时间（防止无限循环）

        // 控制流分析器
        Analysis::ARMControlFlowAnalysis              controlFlowAnalyzer;
        std::unique_ptr<Analysis::ARMControlFlowInfo> controlFlowInfo;
    };

} // namespace ARM
} // namespace Target

#endif // ARM_INSTRUCTION_SCHEDULING_H
