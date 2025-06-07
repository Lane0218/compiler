// #include "mir/passes/RegisterAllocation.h"
// #include "analysis/LivenessAnalysis.h"
// #include "analysis/InterferenceGraph.h"
// #include "analysis/GraphColoring.h"
// #include <vector>

// namespace MIR {

// bool RegisterAllocation::runOnMachineFunction(MachineFunction* function) {
//     // 1. 执行活跃性分析
//     LivenessAnalysis liveness(function);
//     liveness.analyze();
    
//     // 2. 构建干涉图
//     InterferenceGraph graph(function, &liveness);
//     graph.build();
    
//     // 3. 获取可用寄存器列表
//     std::vector<int> availableRegs;
//     // TODO: 从目标机器描述中获取可用寄存器列表
    
//     // 4. 执行图着色寄存器分配
//     GraphColoring coloring(function, &graph, availableRegs);
//     if (!coloring.allocate()) {
//         // 处理溢出
//         handleSpills(function, coloring.getSpilledRegs());
//         return false;
//     }
    
//     // 5. 应用寄存器分配结果
//     applyAssignments(function, coloring);
    
//     return true;
// }

// void RegisterAllocation::handleSpills(MachineFunction* function,
//                                     const std::vector<int>& spilledRegs) {
//     // TODO: 实现溢出处理
//     // 1. 为每个溢出的虚拟寄存器分配栈空间
//     // 2. 在定义点插入存储指令
//     // 3. 在使用点插入加载指令
// }

// void RegisterAllocation::applyAssignments(MachineFunction* function,
//                                         const GraphColoring& coloring) {
//     // 遍历所有指令，替换虚拟寄存器为物理寄存器
//     for (auto& block : function->getBasicBlocks()) {
//         for (auto& inst : block->getInstructions()) {
//             for (size_t i = 0; i < inst->getNumOperands(); ++i) {
//                 auto& op = inst->getOperand(i);
//                 if (op.isVirtualRegister()) {
//                     int vreg = op.getVirtualReg();
//                     int preg = coloring.getAssignment(vreg);
//                     if (preg != -1) {
//                         // op.setPhysicalReg(preg);
//                     }
//                 }
//             }
//         }
//     }
// }

// } // namespace sysy 