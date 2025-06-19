/**
 * @file ARMRegisterAllocator.cpp
 * @brief ARM寄存器分配器实现
 * 
 * 本文件实现了ARMRegisterAllocator.h中定义的ARM架构寄存器分配器。
 * 该模块负责将MIR中的虚拟寄存器分配到ARM物理寄存器，处理寄存器溢出，
 * 并确保遵循ARM调用约定。
 * 
 * 主要功能包括：
 * - 构建寄存器分配图
 * - 通过图着色算法分配寄存器
 * - 管理寄存器溢出到栈内存
 * - 保存和恢复被调用者保存的寄存器
 * - 遵循ARM ABI的调用约定
 * 
 * 注意：该文件尚未完全实现功能，为开发中的状态。
 */

// #include "target/arm/ARMRegisterAllocator.h"
// #include "target/arm/ARMRegisterInfo.h"
// #include "analysis/LivenessAnalysis.h"
// #include "analysis/InterferenceGraph.h"
// #include "analysis/GraphColoring.h"
// #include "utils/Debug.h"

// namespace Target {
// namespace ARM {

// ARMRegisterAllocator::ARMRegisterAllocator() {
//     initAvailableRegisters();
// }

// void ARMRegisterAllocator::initAvailableRegisters() {
//     // 初始化可用的通用寄存器列表
//     // 这里我们使用ARMv8-a的寄存器，不包括SP(x31)和XZR(x31)
    
//     // 参数寄存器 (x0-x7)
//     for (int i = 0; i < 8; ++i) {
//         availableRegisters.push_back(i);
//     }
    
//     // 临时寄存器 (x9-x15)
//     for (int i = 9; i <= 15; ++i) {
//         availableRegisters.push_back(i);
//     }
    
//     // 被调用者保存寄存器 (x19-x28)
//     for (int i = 19; i <= 28; ++i) {
//         availableRegisters.push_back(i);
//     }
    
//     // 注意：x8(间接结果)、x16-x17(IP0/IP1)、x18(平台寄存器)、x29(FP)、x30(LR)有特殊用途
//     // 暂时不加入可用寄存器列表
// }

// bool ARMRegisterAllocator::allocateRegisters(MIR::MachineFunction* function) {
//     Utils::Debug::info("开始对函数 " + function->getName() + " 进行ARM寄存器分配");
    
//     // 清除之前的分配结果
//     vregToPhysical.clear();
//     usedCalleeSavedRegs.clear();
    
//     // 1. 执行活跃性分析
//     LivenessAnalysis liveness(function);
//     liveness.analyze();
    
//     // 2. 构建干涉图
//     InterferenceGraph interferenceGraph(function, &liveness);
//     interferenceGraph.build();
    
//     // 3. 执行图着色寄存器分配
//     GraphColoring coloring(function, &interferenceGraph, availableRegisters);
//     if (!coloring.allocate()) {
//         // 处理寄存器溢出
//         Utils::Debug::warning("寄存器分配失败，需要处理溢出");
//         handleSpilledRegisters(function, coloring.getSpilledRegs());
//         return false; // 需要重新运行寄存器分配
//     }
    
//     // 4. 获取分配结果
//     for (const auto& pair : coloring.getAssignments()) {
//         int vreg = pair.first;
//         int preg = pair.second;
//         vregToPhysical[vreg] = preg;
        
//         // 记录使用的被调用者保存寄存器
//         if (preg >= 19 && preg <= 28) {
//             usedCalleeSavedRegs.push_back(preg);
//         }
//     }
    
//     // 5. 应用寄存器分配结果
//     applyRegisterAssignment(function);
    
//     // 6. 处理调用约定
//     saveCallerSavedRegisters(function);
//     restoreCalleeSavedRegisters(function);
    
//     Utils::Debug::info("ARM寄存器分配完成，分配了 " + std::to_string(vregToPhysical.size()) + " 个虚拟寄存器");
//     return true;
// }

// void ARMRegisterAllocator::handleSpilledRegisters(MIR::MachineFunction* function, 
//                                                 const std::vector<int>& spilledRegs) {
//     // TODO: 实现寄存器溢出处理
//     // 1. 为每个溢出的寄存器在栈上分配空间
//     // 2. 在定义点之后插入存储指令
//     // 3. 在使用点之前插入加载指令
    
//     Utils::Debug::warning("寄存器溢出处理尚未实现");
// }

// void ARMRegisterAllocator::applyRegisterAssignment(MIR::MachineFunction* function) {
//     // 遍历所有指令，将虚拟寄存器替换为物理寄存器
//     for (auto& block : function->getBasicBlocks()) {
//         for (auto& inst : block->getInstructions()) {
//             for (size_t i = 0; i < inst->getNumOperands(); ++i) {
//                 auto& op = inst->getOperand(i);
//                 if (op.isVirtualRegister()) {
//                     int vreg = op.getVirtualReg();
//                     auto it = vregToPhysical.find(vreg);
//                     if (it != vregToPhysical.end()) {
//                         int preg = it->second;
//                         op.setPhysicalReg(preg);
//                     } else {
//                         Utils::Debug::error("虚拟寄存器 v" + std::to_string(vreg) + " 没有分配物理寄存器");
//                     }
//                 }
//             }
//         }
//     }
// }

// void ARMRegisterAllocator::saveCallerSavedRegisters(MIR::MachineFunction* function) {
//     // TODO: 在函数调用前保存调用者保存寄存器
//     // 这需要分析函数调用指令，并在调用前后插入保存/恢复指令
    
//     // 此功能将在后续实现
// }

// void ARMRegisterAllocator::restoreCalleeSavedRegisters(MIR::MachineFunction* function) {
//     // TODO: 在函数入口保存被调用者保存寄存器，在返回前恢复
//     // 需要在函数序言和尾声中添加相应指令
    
//     // 此功能将在后续实现
// }

// } // namespace ARM
// } // namespace Target 