/**
 * @file ARMAnalysisInfo.h
 * @brief ARM分析结果数据结构定义
 * 
 * 包含控制流分析和活跃性分析的结果数据结构
 */

#ifndef ARM_ANALYSIS_INFO_H
#define ARM_ANALYSIS_INFO_H

#include "ARM.h"
#include <vector>
#include <set>
#include <map>
#include <memory>

namespace Target {
namespace ARM {

class ARMBasicBlock;
class ARMFunction;

namespace Analysis {

// ===== 控制流分析相关数据结构 =====

/**
 * @brief 基本块控制流信息
 */
struct BlockCFGInfo {
    std::vector<ARMBasicBlock*> predecessors;    // 前驱基本块
    std::vector<ARMBasicBlock*> successors;      // 后继基本块
    double executionFrequency = 1.0;             // 执行频率
    int loopNestingLevel = 0;                    // 循环嵌套层级
    bool isLoopHeader = false;                   // 是否为循环头
    ARMBasicBlock* belongsToLoop = nullptr;      // 所属循环的头基本块
    
    BlockCFGInfo() = default;
};

/**
 * @brief 循环信息
 */
struct LoopInfo {
    ARMBasicBlock* header;                       // 循环头
    std::set<ARMBasicBlock*> blocks;             // 循环体包含的所有基本块
    std::set<ARMBasicBlock*> exits;              // 循环出口基本块
    std::set<ARMBasicBlock*> latches;            // 循环回边的源基本块
    int nestingLevel;                            // 嵌套层级
    LoopInfo* parentLoop = nullptr;              // 父循环
    std::vector<std::unique_ptr<LoopInfo>> subLoops; // 子循环
    
    explicit LoopInfo(ARMBasicBlock* h) : header(h), nestingLevel(0) {}
};

/**
 * @brief 控制流分析结果
 */
class ARMControlFlowInfo {
public:
    ARMControlFlowInfo() = default;
    ~ARMControlFlowInfo() = default;
    
    // 查询接口
    const BlockCFGInfo& getBlockInfo(ARMBasicBlock* block) const;
    const std::vector<std::unique_ptr<LoopInfo>>& getLoops() const { return loops; }
    LoopInfo* getLoopForBlock(ARMBasicBlock* block) const;
    
    // 判断接口
    bool isLoopHeader(ARMBasicBlock* block) const;
    bool isInLoop(ARMBasicBlock* block) const;
    int getLoopNestingLevel(ARMBasicBlock* block) const;
    
    // 调试接口
    void dump() const;
    
private:
    std::map<ARMBasicBlock*, BlockCFGInfo> blockInfoMap;
    std::vector<std::unique_ptr<LoopInfo>> loops;
    std::map<ARMBasicBlock*, LoopInfo*> blockToLoop;
    
    friend class ARMControlFlowAnalysis;
    
    // 内部修改接口
    BlockCFGInfo& getBlockInfoMutable(ARMBasicBlock* block);
    void addLoop(std::unique_ptr<LoopInfo> loop);
    void setBlockLoop(ARMBasicBlock* block, LoopInfo* loop);
};

// ===== 活跃性分析相关数据结构 =====

/**
 * @brief 基本块活跃性信息
 */
struct BlockLivenessInfo {
    std::set<int> defs;      // 在此块中定义的虚拟寄存器
    std::set<int> uses;      // 在此块中使用的虚拟寄存器
    std::set<int> liveIn;    // 块入口处的活跃变量
    std::set<int> liveOut;   // 块出口处的活跃变量

    // 新增：指令级活跃性信息
    std::vector<std::set<int>> instructionLiveIn;   // 每条指令执行前的活跃变量
    std::vector<std::set<int>> instructionLiveOut;  // 每条指令执行后的活跃变量
    std::set<int> crossCallLiveVRegs;               // 跨函数调用存活的虚拟寄存器

    BlockLivenessInfo() = default;
};

/**
 * @brief 活跃性分析结果
 */
class ARMLivenessInfo {
public:
    ARMLivenessInfo() = default;
    ~ARMLivenessInfo() = default;
    
    // 查询接口
    const BlockLivenessInfo& getBlockInfo(ARMBasicBlock* block) const;
    const std::set<int>& getLiveIn(ARMBasicBlock* block) const;
    const std::set<int>& getLiveOut(ARMBasicBlock* block) const;
    const std::set<int>& getDefs(ARMBasicBlock* block) const;
    const std::set<int>& getUses(ARMBasicBlock* block) const;

    // 新增：指令级活跃性查询接口
    const std::vector<std::set<int>>& getInstructionLiveIn(ARMBasicBlock* block) const;
    const std::vector<std::set<int>>& getInstructionLiveOut(ARMBasicBlock* block) const;
    const std::set<int>& getCrossCallLiveVRegs(ARMBasicBlock* block) const;

    // 便利方法：获取特定指令的活跃性信息
    const std::set<int>& getInstructionLiveIn(ARMBasicBlock* block, size_t instrIndex) const;
    const std::set<int>& getInstructionLiveOut(ARMBasicBlock* block, size_t instrIndex) const;

    // 获取所有虚拟寄存器
    std::set<int> getAllVirtualRegisters() const;
    
    // 调试接口
    void dump() const;
    
private:
    std::map<ARMBasicBlock*, BlockLivenessInfo> blockInfoMap;
    
    friend class ARMLivenessAnalysis;
    
    // 内部修改接口
    BlockLivenessInfo& getBlockInfoMutable(ARMBasicBlock* block);
};

} // namespace Analysis
} // namespace ARM
} // namespace Target

#endif // ARM_ANALYSIS_INFO_H
