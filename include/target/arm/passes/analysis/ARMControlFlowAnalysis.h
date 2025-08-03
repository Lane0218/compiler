/**
 * @file ARMControlFlowAnalysis.h
 * @brief ARM控制流分析
 * 
 * 分析ARM函数的控制流结构，包括基本块前驱后继关系、循环识别、
 * 循环嵌套层级计算等
 */

#ifndef ARM_CONTROL_FLOW_ANALYSIS_H
#define ARM_CONTROL_FLOW_ANALYSIS_H

#include "passes/analysis/ARMAnalysisInfo.h"
#include "ARM.h"
#include <memory>
#include <set>
#include <map>
#include <vector>
#include <unordered_map>
#include <string>

namespace Target {
namespace ARM {

class ARMFunction;
class ARMBasicBlock;

namespace Analysis {

/**
 * @brief Lengauer-Tarjan算法的支配树节点
 */
struct LTDominatorNode {
    ARMBasicBlock* block;                           // 对应的基本块
    LTDominatorNode* parent;                        // 支配树中的父节点
    std::vector<LTDominatorNode*> children;         // 支配树中的子节点

    // Lengauer-Tarjan算法相关字段
    int dfsNum;                                     // DFS编号
    int semi;                                       // 半支配者的DFS编号
    LTDominatorNode* idom;                          // 直接支配者
    LTDominatorNode* ancestor;                      // 并查集中的祖先
    LTDominatorNode* best;                          // 路径压缩中的最优节点
    std::vector<LTDominatorNode*> bucket;           // 延迟处理的节点集合

    explicit LTDominatorNode(ARMBasicBlock* bb)
        : block(bb), parent(nullptr), dfsNum(-1), semi(-1),
          idom(nullptr), ancestor(nullptr), best(nullptr) {}
};

/**
 * @brief ARM控制流分析器
 * 
 * 负责分析ARM函数的控制流结构，识别循环、计算基本块执行频率等
 */
class ARMControlFlowAnalysis {
public:
    ARMControlFlowAnalysis() = default;
    ~ARMControlFlowAnalysis() = default;

    /**
     * @brief 对ARM函数进行控制流分析
     *
     * @param func ARM函数
     * @return 控制流分析结果
     */
    std::unique_ptr<ARMControlFlowInfo> analyze(ARMFunction* func);

private:
    // ===== 缓存相关成员 =====

    /**
     * @brief 标签到基本块的映射缓存
     */
    std::unordered_map<std::string, ARMBasicBlock*> labelToBlockMap_;

    /**
     * @brief 每个基本块的后继关系缓存
     */
    std::unordered_map<ARMBasicBlock*, std::vector<ARMBasicBlock*>> successorCache_;

    /**
     * @brief 缓存是否已构建
     */
    bool cacheBuilt_ = false;

    // ===== Lengauer-Tarjan算法相关数据成员 =====

    /**
     * @brief DFS顺序的节点数组
     */
    std::vector<LTDominatorNode*> ltVertex_;

    /**
     * @brief 基本块到节点的映射
     */
    std::unordered_map<ARMBasicBlock*, LTDominatorNode*> ltBlockToNode_;

    /**
     * @brief 支配树根节点
     */
    std::unique_ptr<LTDominatorNode> ltRoot_;

    /**
     * @brief DFS计数器
     */
    int ltDfsCounter_;
    // ===== 主要分析步骤 =====
    
    /**
     * @brief 构建基本块前驱后继关系
     * 
     * @param func ARM函数
     * @param info 控制流信息(输出)
     */
    void buildCFG(ARMFunction* func, ARMControlFlowInfo& info);
    
    /**
     * @brief 识别自然循环
     * 
     * @param func ARM函数
     * @param info 控制流信息(输入输出)
     */
    void identifyLoops(ARMFunction* func, ARMControlFlowInfo& info);
    
    /**
     * @brief 计算循环嵌套层级
     * 
     * @param info 控制流信息(输入输出)
     */
    void computeLoopNesting(ARMControlFlowInfo& info);
    
    /**
     * @brief 计算基本块执行频率
     * 
     * @param func ARM函数
     * @param info 控制流信息(输入输出)
     */
    void computeBlockFrequency(ARMFunction* func, ARMControlFlowInfo& info);
    
    // ===== 循环识别辅助方法 =====
    
    /**
     * @brief 判断是否为反向边(回边)
     * 
     * @param from 源基本块
     * @param to 目标基本块
     * @param dominators 支配关系
     * @return true 如果是反向边
     */
    bool isBackEdge(ARMBasicBlock* from, ARMBasicBlock* to, 
                    const std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>>& dominators);
    
    /**
     * @brief 收集循环体中的所有基本块
     * 
     * @param header 循环头
     * @param latch 循环回边源基本块
     * @param loop 循环信息(输出)
     * @param info 控制流信息
     */
    void collectLoopBlocks(ARMBasicBlock* header, ARMBasicBlock* latch, 
                          LoopInfo& loop, const ARMControlFlowInfo& info);
    
    /**
     * @brief 计算循环的出口基本块
     * 
     * @param loop 循环信息(输入输出)
     * @param info 控制流信息
     */
    void computeLoopExits(LoopInfo& loop, const ARMControlFlowInfo& info);
    
    // ===== 支配关系计算 =====
    
    /**
     * @brief 计算支配关系（使用Lengauer-Tarjan算法）
     *
     * @param func ARM函数
     * @return 支配关系映射 (基本块 -> 支配它的基本块集合)
     */
    std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>> computeDominators(ARMFunction* func);



    // ===== Lengauer-Tarjan算法相关方法 =====

    /**
     * @brief 执行DFS遍历并编号
     */
    void ltPerformDFS(ARMFunction* func);

    /**
     * @brief DFS递归遍历
     */
    void ltDfsVisit(ARMBasicBlock* block, LTDominatorNode* parent);

    /**
     * @brief 计算半支配者
     */
    void ltComputeSemidominators();

    /**
     * @brief 计算直接支配者
     */
    void ltComputeImmediateDominators();

    /**
     * @brief 构建支配树
     */
    void ltBuildTree();

    /**
     * @brief 路径压缩查找
     */
    LTDominatorNode* ltCompress(LTDominatorNode* node);

    /**
     * @brief 求值函数（用于路径压缩）
     */
    LTDominatorNode* ltEval(LTDominatorNode* node);

    /**
     * @brief 链接操作（并查集）
     */
    void ltLink(LTDominatorNode* parent, LTDominatorNode* child);

    /**
     * @brief 获取支配关系映射
     */
    std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>> ltGetDominatorSets() const;

    /**
     * @brief 清理Lengauer-Tarjan算法的数据
     */
    void ltCleanup();
    
    // ===== 辅助方法 =====

    /**
     * @brief 获取基本块的后继基本块
     *
     * @param block 基本块
     * @return 后继基本块列表
     */
    std::vector<ARMBasicBlock*> getSuccessors(ARMBasicBlock* block);

    // ===== 缓存管理辅助方法 =====

    /**
     * @brief 构建标签到基本块的映射
     *
     * @param func ARM函数
     */
    void buildLabelMap(ARMFunction* func);

    /**
     * @brief 清空所有缓存
     */
    void invalidateCache();

    /**
     * @brief 根据标签查找基本块
     *
     * @param label 标签名
     * @return 对应的基本块，如果未找到返回nullptr
     */
    ARMBasicBlock* findBlockByLabel(const std::string& label);

    /**
     * @brief 获取基本块的下一个基本块（用于fallthrough）
     *
     * @param block 当前基本块
     * @param func ARM函数
     * @return 下一个基本块，如果没有返回nullptr
     */
    ARMBasicBlock* getNextBlock(ARMBasicBlock* block, ARMFunction* func);
    
    /**
     * @brief 反向深度优先搜索
     *
     * @param start 起始基本块
     * @param end 结束基本块
     * @param visited 已访问基本块集合
     * @param result 搜索结果(输出)
     * @param info 控制流信息
     */
    void reverseDFS(ARMBasicBlock* start, ARMBasicBlock* end,
                   std::set<ARMBasicBlock*>& visited, std::set<ARMBasicBlock*>& result,
                   const ARMControlFlowInfo& info);

    /**
     * @brief 打印控制流分析结果
     *
     * @param func ARM函数
     * @param info 控制流信息
     */
    void printAnalysisResults(ARMFunction* func, const ARMControlFlowInfo& info);
};

} // namespace Analysis
} // namespace ARM
} // namespace Target

#endif // ARM_CONTROL_FLOW_ANALYSIS_H
