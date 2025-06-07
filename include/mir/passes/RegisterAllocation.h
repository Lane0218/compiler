// #pragma once

// #include "mir/MIR.h"
// #include "analysis/GraphColoring.h"
// #include <vector>

// namespace MIR {

// class RegisterAllocation {
// public:
//     RegisterAllocation() = default;
//     ~RegisterAllocation() = default;

//     // 在机器函数上运行寄存器分配
//     bool runOnMachineFunction(MachineFunction* function);

// private:
//     // 处理溢出的寄存器
//     void handleSpills(MachineFunction* function, 
//                      const std::vector<int>& spilledRegs);
    
//     // 应用寄存器分配结果
//     void applyAssignments(MachineFunction* function,
//                          const GraphColoring& coloring);

//     // 禁用拷贝构造和赋值
//     RegisterAllocation(const RegisterAllocation&) = delete;
//     RegisterAllocation& operator=(const RegisterAllocation&) = delete;
// };

// } // namespace MIR