#include "analysis/InterferenceGraph.h"

namespace MIR {

InterferenceGraph::InterferenceGraph(MachineFunction* function, LivenessAnalysis* liveness)
    : function(function), liveness(liveness) {}

void InterferenceGraph::build() {
    // 1. 初始化节点集合
    nodes.clear();
    adjacencyList.clear();
    precoloredNodes.clear();
    
    // 2. 收集所有虚拟寄存器
    for (auto& block : function->getBasicBlocks()) {
        for (auto& inst : block->getInstructions()) {
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                auto& op = inst->getOperand(i);
                if (op.isVirtualRegister()) {
                    nodes.insert(op.getVirtualReg());
                } else if (op.isPhysicalRegister()) {
                    precoloredNodes.insert(op.getPhysicalReg());
                }
            }
        }
    }
    
    // 3. 构建基本块内的干涉关系
    for (auto& block : function->getBasicBlocks()) {
        buildBlockInterference(block.get());
    }
    
    // 4. 处理基本块之间的干涉关系
    handleBlockInterference();
}

void InterferenceGraph::buildBlockInterference(MachineBasicBlock* block) {
    // 对每个指令进行处理
    for (auto& inst : block->getInstructions()) {
        // 获取指令的live-out集合
        auto liveOut = liveness->getLiveOut(inst.get());
        
        // 获取指令的定义操作数
        auto defs = liveness->getDefs(inst.get());
        
        // 对每个定义操作数，与live-out中的所有变量建立干涉关系
        for (int def : defs) {
            for (int live : liveOut) {
                if (def != live) {
                    addEdge(def, live);
                }
            }
        }
    }
}

void InterferenceGraph::handleBlockInterference() {
    // 处理基本块之间的干涉关系
    for (auto& block : function->getBasicBlocks()) {
        auto liveOut = liveness->getBlockLiveOut(block.get());
        
        // 对live-out中的每对变量建立干涉关系
        std::vector<int> liveOutVec(liveOut.begin(), liveOut.end());
        for (size_t i = 0; i < liveOutVec.size(); ++i) {
            for (size_t j = i + 1; j < liveOutVec.size(); ++j) {
                addEdge(liveOutVec[i], liveOutVec[j]);
            }
        }
    }
}

void InterferenceGraph::addEdge(int vreg1, int vreg2) {
    // 确保两个节点都在图中
    nodes.insert(vreg1);
    nodes.insert(vreg2);
    
    // 添加双向边
    adjacencyList[vreg1].insert(vreg2);
    adjacencyList[vreg2].insert(vreg1);
}

void InterferenceGraph::removeEdge(int vreg1, int vreg2) {
    // 移除双向边
    adjacencyList[vreg1].erase(vreg2);
    adjacencyList[vreg2].erase(vreg1);
}

void InterferenceGraph::removeNode(int vreg) {
    // 移除所有与该节点相关的边
    auto& adjacent = adjacencyList[vreg];
    for (int adj : adjacent) {
        adjacencyList[adj].erase(vreg);
    }
    
    // 移除节点
    adjacencyList.erase(vreg);
    nodes.erase(vreg);
}

const std::unordered_set<int>& InterferenceGraph::getAdjacentNodes(int vreg) const {
    static const std::unordered_set<int> empty;
    auto it = adjacencyList.find(vreg);
    return it != adjacencyList.end() ? it->second : empty;
}

int InterferenceGraph::getDegree(int vreg) const {
    auto it = adjacencyList.find(vreg);
    return it != adjacencyList.end() ? it->second.size() : 0;
}

bool InterferenceGraph::areAdjacent(int vreg1, int vreg2) const {
    auto it = adjacencyList.find(vreg1);
    return it != adjacencyList.end() && it->second.count(vreg2) > 0;
}

const std::unordered_set<int>& InterferenceGraph::getNodes() const {
    return nodes;
}

const std::unordered_set<int>& InterferenceGraph::getPrecoloredNodes() const {
    return precoloredNodes;
}

} // namespace sysy
