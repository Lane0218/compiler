/**
 * @file ARMLivenessAnalysis.h
 * @brief ARM活跃性分析
 * 
 * 基于控制流分析结果，进行标准的基本块级活跃性分析
 */

#ifndef ARM_LIVENESS_ANALYSIS_H
#define ARM_LIVENESS_ANALYSIS_H

#include "passes/analysis/ARMAnalysisInfo.h"
#include "ARM.h"
#include <memory>
#include <set>
#include <map>
#include <queue>

namespace Target {
namespace ARM {

class ARMFunction;
class ARMBasicBlock;
class ARMInstruction;

namespace Analysis {

/**
 * @brief ARM活跃性分析器
 * 
 * 基于控制流分析结果，进行标准的基本块级活跃性分析，
 * 支持循环感知的活跃性增强
 */
class ARMLivenessAnalysis {
public:
    ARMLivenessAnalysis() = default;
    ~ARMLivenessAnalysis() = default;
    
    /**
     * @brief 对ARM函数进行活跃性分析
     * 
     * @param func ARM函数
     * @param cfInfo 控制流分析结果
     * @return 活跃性分析结果
     */
    std::unique_ptr<ARMLivenessInfo> analyze(ARMFunction* func,
                                           const ARMControlFlowInfo& cfInfo);

    /**
     * @brief 计算指令的定义和使用的寄存器（公有接口供寄存器分配器使用）
     *
     * @param inst ARM指令
     * @param defs 定义的寄存器集合(输出)
     * @param uses 使用的寄存器集合(输出)
     */
    void computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses);

    /**
     * @brief 计算基本块内指令级的活跃性信息
     *
     * 基于基本块的活跃性信息，计算每条指令执行前后的活跃变量集合。
     * 这是寄存器分配中构建干涉图所需的核心信息。
     *
     * @param block 目标基本块
     * @param blockInfo 基本块的活跃性信息
     * @param instructionLiveIn 每条指令执行前的活跃变量集合(输出)
     * @param instructionLiveOut 每条指令执行后的活跃变量集合(输出)
     */
    void computeInstructionLevelLiveness(ARMBasicBlock* block,
                                       const Analysis::BlockLivenessInfo& blockInfo,
                                       std::vector<std::set<int>>& instructionLiveIn,
                                       std::vector<std::set<int>>& instructionLiveOut);

private:
    // ===== 主要分析步骤 =====

    /**
     * @brief 收集每个基本块的def/use集合
     *
     * @param func ARM函数
     * @param info 活跃性信息(输出)
     */
    void collectDefUse(ARMFunction* func, ARMLivenessInfo& info);

    /**
     * @brief 计算所有基本块的指令级活跃性
     *
     * @param func ARM函数
     * @param info 活跃性信息(输入输出)
     */
    void computeAllInstructionLevelLiveness(ARMFunction* func, ARMLivenessInfo& info);

    /**
     * @brief 分析跨函数调用的活跃变量
     *
     * @param block 基本块
     * @param blockInfo 基本块活跃性信息(输入输出)
     */
    void analyzeCallLiveness(ARMBasicBlock* block, BlockLivenessInfo& blockInfo);
    
    /**
     * @brief 使用工作列表算法的基本块级活跃性分析
     *
     * 使用工作列表算法计算每个基本块的liveIn和liveOut，自动处理循环
     *
     * @param func ARM函数
     * @param cfInfo 控制流分析结果
     * @param info 活跃性信息(输入输出)
     */
    void computeBlockLivenessWithWorklist(ARMFunction* func,
                                        const ARMControlFlowInfo& cfInfo,
                                        ARMLivenessInfo& info);
    

    
    // ===== 工作列表算法辅助方法 =====

    /**
     * @brief 初始化工作列表
     *
     * @param func ARM函数
     * @param worklist 工作列表(输出)
     * @param inWorklist 工作列表成员集合(输出)
     */
    void initializeWorklist(ARMFunction* func,
                          std::queue<ARMBasicBlock*>& worklist,
                          std::set<ARMBasicBlock*>& inWorklist);

    /**
     * @brief 更新单个基本块的活跃性
     *
     * @param block 基本块
     * @param cfInfo 控制流信息
     * @param info 活跃性信息
     * @return true 如果活跃性发生变化
     */
    bool updateBlockLiveness(ARMBasicBlock* block,
                           const ARMControlFlowInfo& cfInfo,
                           ARMLivenessInfo& info);

    /**
     * @brief 将前驱基本块加入工作列表
     *
     * @param block 当前基本块
     * @param cfInfo 控制流信息
     * @param worklist 工作列表
     * @param inWorklist 工作列表成员集合
     */
    void addPredecessorsToWorklist(ARMBasicBlock* block,
                                 const ARMControlFlowInfo& cfInfo,
                                 std::queue<ARMBasicBlock*>& worklist,
                                 std::set<ARMBasicBlock*>& inWorklist);

    // ===== 辅助方法 =====

    /**
     * @brief 检查两个集合是否相等
     *
     * @param set1 集合1
     * @param set2 集合2
     * @return true 如果集合相等
     */
    bool setsEqual(const std::set<int>& set1, const std::set<int>& set2);
    
    /**
     * @brief 计算集合的并集
     * 
     * @param result 结果集合(输入输出)
     * @param other 另一个集合
     * @return true 如果result发生了变化
     */
    bool unionSets(std::set<int>& result, const std::set<int>& other);
    
    /**
     * @brief 计算集合的差集 (result = result - other)
     * 
     * @param result 结果集合(输入输出)
     * @param other 要减去的集合
     * @return true 如果result发生了变化
     */
    bool subtractSets(std::set<int>& result, const std::set<int>& other);
    

};

} // namespace Analysis
} // namespace ARM
} // namespace Target

#endif // ARM_LIVENESS_ANALYSIS_H
