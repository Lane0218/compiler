#pragma once

#include "analysis/LivenessAnalysis.h"
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace MIR {

class InterferenceGraph {
public:
    InterferenceGraph(MachineFunction* function, LivenessAnalysis* liveness);
    
    // 构建干涉图
    void build();
    
    // 获取与虚拟寄存器vreg相邻的所有节点
    const std::unordered_set<int>& getAdjacentNodes(int vreg) const;
    
    // 获取节点的度数（相邻节点数量）
    int getDegree(int vreg) const;
    
    // 添加边
    void addEdge(int vreg1, int vreg2);
    
    // 移除边
    void removeEdge(int vreg1, int vreg2);
    
    // 移除节点
    void removeNode(int vreg);
    
    // 检查两个虚拟寄存器是否相邻
    bool areAdjacent(int vreg1, int vreg2) const;
    
    // 获取所有节点
    const std::unordered_set<int>& getNodes() const;
    
    // 获取预着色节点（物理寄存器）
    const std::unordered_set<int>& getPrecoloredNodes() const;

private:
    MachineFunction* function;
    LivenessAnalysis* liveness;
    
    // 图的邻接表表示
    std::unordered_map<int, std::unordered_set<int>> adjacencyList;
    
    // 所有节点集合
    std::unordered_set<int> nodes;
    
    // 预着色节点集合（物理寄存器）
    std::unordered_set<int> precoloredNodes;
    
    // 构建基本块内的干涉关系
    void buildBlockInterference(MachineBasicBlock* block);
    
    // 处理基本块之间的干涉关系
    void handleBlockInterference();
};

} // namespace sysy 