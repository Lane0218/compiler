#include "analysis/GraphColoring.h"
#include <algorithm>

namespace sysy {

GraphColoring::GraphColoring(MachineFunction* function,
                           InterferenceGraph* graph,
                           const std::vector<int>& availableRegs)
    : function(function), graph(graph), availableRegs(availableRegs) {}

bool GraphColoring::allocate() {
    // 1. 初始化
    assignments.clear();
    spilledRegs.clear();
    while (!simplifyStack.empty()) {
        simplifyStack.pop();
    }
    processed.clear();
    
    // 2. 更新度数
    updateDegrees();
    
    // 3. 简化阶段
    simplify();
    
    // 4. 选择阶段
    if (!select()) {
        // 5. 如果选择失败，进行溢出
        spill();
        return false;
    }
    
    return true;
}

void GraphColoring::simplify() {
    bool changed;
    do {
        changed = false;
        
        // 遍历所有未处理的节点
        for (int vreg : graph->getNodes()) {
            if (processed.count(vreg) > 0) {
                continue;
            }
            
            // 如果节点度数小于可用寄存器数量，可以简化
            if (degrees[vreg] < availableRegs.size()) {
                simplifyStack.push(vreg);
                processed.insert(vreg);
                changed = true;
                
                // 更新相邻节点的度数
                for (int adj : graph->getAdjacentNodes(vreg)) {
                    if (processed.count(adj) == 0) {
                        degrees[adj]--;
                    }
                }
            }
        }
    } while (changed);
}

bool GraphColoring::select() {
    // 从栈顶开始，为每个节点分配寄存器
    while (!simplifyStack.empty()) {
        int vreg = simplifyStack.top();
        simplifyStack.pop();
        
        // 尝试为节点分配寄存器
        int reg = getAvailableReg(vreg);
        if (reg == -1) {
            // 无法分配寄存器，选择失败
            return false;
        }
        
        assignments[vreg] = reg;
    }
    
    return true;
}

void GraphColoring::spill() {
    // 找到度数最大的未处理节点
    int maxDegree = -1;
    int spillNode = -1;
    
    for (int vreg : graph->getNodes()) {
        if (processed.count(vreg) == 0 && degrees[vreg] > maxDegree) {
            maxDegree = degrees[vreg];
            spillNode = vreg;
        }
    }
    
    if (spillNode != -1) {
        spilledRegs.push_back(spillNode);
        processed.insert(spillNode);
        
        // 更新相邻节点的度数
        for (int adj : graph->getAdjacentNodes(spillNode)) {
            if (processed.count(adj) == 0) {
                degrees[adj]--;
            }
        }
    }
}

void GraphColoring::updateDegrees() {
    degrees.clear();
    for (int vreg : graph->getNodes()) {
        degrees[vreg] = graph->getDegree(vreg);
    }
}

bool GraphColoring::canAssign(int vreg, int reg) const {
    // 检查与vreg相邻的所有节点
    for (int adj : graph->getAdjacentNodes(vreg)) {
        // 如果相邻节点已经分配了相同的寄存器，则不能分配
        auto it = assignments.find(adj);
        if (it != assignments.end() && it->second == reg) {
            return false;
        }
    }
    return true;
}

int GraphColoring::getAvailableReg(int vreg) const {
    // 尝试每个可用寄存器
    for (int reg : availableRegs) {
        if (canAssign(vreg, reg)) {
            return reg;
        }
    }
    return -1;
}

int GraphColoring::getAssignment(int vreg) const {
    auto it = assignments.find(vreg);
    return it != assignments.end() ? it->second : -1;
}

const std::vector<int>& GraphColoring::getSpilledRegs() const {
    return spilledRegs;
}

} // namespace sysy 