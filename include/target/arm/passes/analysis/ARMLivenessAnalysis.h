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
     * @brief 标准的基本块级活跃性分析
     * 
     * 使用标准的数据流分析算法计算每个基本块的liveIn和liveOut
     * 
     * @param func ARM函数
     * @param cfInfo 控制流分析结果
     * @param info 活跃性信息(输入输出)
     */
    void computeBlockLiveness(ARMFunction* func, 
                            const ARMControlFlowInfo& cfInfo,
                            ARMLivenessInfo& info);
    
    /**
     * @brief 循环感知的活跃性增强
     * 
     * 对循环中的变量进行特殊处理，确保循环变量的活跃性正确传播
     * 
     * @param cfInfo 控制流分析结果
     * @param info 活跃性信息(输入输出)
     */
    void enhanceLoopLiveness(const ARMControlFlowInfo& cfInfo, 
                           ARMLivenessInfo& info);
    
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
    
    // ===== 循环处理辅助方法 =====
    
    /**
     * @brief 处理循环头的活跃性
     * 
     * 循环头需要特殊处理，因为它的活跃变量可能来自循环体内部
     * 
     * @param loop 循环信息
     * @param info 活跃性信息(输入输出)
     */
    void processLoopHeader(const LoopInfo& loop, ARMLivenessInfo& info);
    
    /**
     * @brief 处理循环体的活跃性传播
     * 
     * 确保循环体内的活跃变量正确传播到循环头
     * 
     * @param loop 循环信息
     * @param info 活跃性信息(输入输出)
     */
    void propagateLoopLiveness(const LoopInfo& loop, ARMLivenessInfo& info);
    
    /**
     * @brief 检查变量是否为循环变量
     * 
     * 循环变量是在循环中定义并在循环中使用的变量
     * 
     * @param vreg 虚拟寄存器
     * @param loop 循环信息
     * @param info 活跃性信息
     * @return true 如果是循环变量
     */
    bool isLoopVariable(int vreg, const LoopInfo& loop, const ARMLivenessInfo& info);
    
    // ===== 调试和验证方法 =====
    
    /**
     * @brief 验证活跃性分析结果的正确性
     * 
     * @param func ARM函数
     * @param cfInfo 控制流分析结果
     * @param info 活跃性信息
     * @return true 如果结果正确
     */
    bool verifyLivenessResult(ARMFunction* func, 
                            const ARMControlFlowInfo& cfInfo,
                            const ARMLivenessInfo& info);
    
    /**
     * @brief 输出详细的分析过程信息
     * 
     * @param func ARM函数
     * @param info 活跃性信息
     */
    void dumpAnalysisProcess(ARMFunction* func, const ARMLivenessInfo& info);
};

} // namespace Analysis
} // namespace ARM
} // namespace Target

#endif // ARM_LIVENESS_ANALYSIS_H
