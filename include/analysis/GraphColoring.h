#pragma once

#include "analysis/InterferenceGraph.h"
#include "codegen/MIR.h"
#include <unordered_map>
#include <stack>
#include <vector>

namespace MIR {

class GraphColoring {
public:
    GraphColoring(MachineFunction* function, 
                 InterferenceGraph* graph,
                 const std::vector<int>& availableRegs);
    
    // 执行寄存器分配
    bool allocate();
    
    // 获取虚拟寄存器的分配结果
    int getAssignment(int vreg) const;
    
    // 获取溢出到栈的虚拟寄存器
    const std::vector<int>& getSpilledRegs() const;

private:
    MachineFunction* function;
    InterferenceGraph* graph;
    std::vector<int> availableRegs;
    
    // 寄存器分配结果
    std::unordered_map<int, int> assignments;
    
    // 溢出到栈的寄存器
    std::vector<int> spilledRegs;
    
    // 简化阶段使用的栈
    std::stack<int> simplifyStack;
    
    // 节点的度数
    std::unordered_map<int, int> degrees;
    
    // 标记节点是否已被处理
    std::unordered_set<int> processed;
    
    // 简化阶段
    void simplify();
    
    // 选择阶段
    bool select();
    
    // 溢出阶段
    void spill();
    
    // 更新度数
    void updateDegrees();
    
    // 检查是否可以给节点分配寄存器
    bool canAssign(int vreg, int reg) const;
    
    // 获取可用的寄存器
    int getAvailableReg(int vreg) const;
};

} // namespace sysy 