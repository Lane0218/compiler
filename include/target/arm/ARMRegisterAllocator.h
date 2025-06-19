/**
 * @file ARMRegisterAllocator.h
 * @brief ARM寄存器分配器
 * 
 * 本文件定义了ARM架构的寄存器分配器，负责将MIR中的虚拟寄存器分配到ARM物理寄存器。
 * 该模块处理寄存器溢出，保存和恢复调用约定所需的寄存器，并优化寄存器使用。
 * 
 * 主要功能包括：
 * - 虚拟寄存器到物理寄存器的映射
 * - 处理寄存器溢出到栈空间
 * - 保存和恢复被调用者保存的寄存器
 * - 遵循ARM调用约定
 * 
 * 注意：该文件目前处于注释状态，表示功能尚未完全实现。
 */

// #ifndef ARM_REGISTER_ALLOCATOR_H
// #define ARM_REGISTER_ALLOCATOR_H

// #include "mir/MIR.h"
// #include "target/arm/ARMRegisterInfo.h"
// #include "analysis/LivenessAnalysis.h"
// #include "analysis/InterferenceGraph.h"
// #include <unordered_map>
// #include <vector>

// namespace Target {
// namespace ARM {

// /**
//  * @brief ARM架构的寄存器分配器
//  * 
//  * 负责将MIR中的虚拟寄存器分配到ARM物理寄存器，
//  * 处理寄存器溢出，并遵循ARM调用约定。
//  */
// class ARMRegisterAllocator {
// public:
//     ARMRegisterAllocator();
//     ~ARMRegisterAllocator() = default;

//     /**
//      * @brief 在MIR函数上执行寄存器分配
//      * 
//      * @param function 要分配寄存器的MIR函数
//      * @return true 如果分配成功
//      * @return false 如果需要重新分配（例如因为溢出）
//      */
//     bool allocateRegisters(MIR::MachineFunction* function);

//     /**
//      * @brief 获取虚拟寄存器到物理寄存器的映射
//      * 
//      * @return 寄存器映射表
//      */
//     const std::unordered_map<int, int>& getRegisterMapping() const { return vregToPhysical; }

// private:
//     /**
//      * @brief 初始化可用的物理寄存器列表
//      */
//     void initAvailableRegisters();

//     /**
//      * @brief 处理寄存器溢出
//      * 
//      * @param function MIR函数
//      * @param spilledRegs 溢出的虚拟寄存器列表
//      */
//     void handleSpilledRegisters(MIR::MachineFunction* function, 
//                                const std::vector<int>& spilledRegs);
    
//     /**
//      * @brief 应用寄存器分配结果
//      * 
//      * @param function MIR函数
//      */
//     void applyRegisterAssignment(MIR::MachineFunction* function);

//     /**
//      * @brief 保存调用者保存的寄存器
//      * 
//      * @param function MIR函数
//      */
//     void saveCallerSavedRegisters(MIR::MachineFunction* function);

//     /**
//      * @brief 恢复被调用者保存的寄存器
//      * 
//      * @param function MIR函数
//      */
//     void restoreCalleeSavedRegisters(MIR::MachineFunction* function);

//     // 可用的物理寄存器列表
//     std::vector<int> availableRegisters;
    
//     // 虚拟寄存器到物理寄存器的映射
//     std::unordered_map<int, int> vregToPhysical;
    
//     // 被使用的被调用者保存寄存器
//     std::vector<int> usedCalleeSavedRegs;
// };

// } // namespace ARM
// } // namespace Target

// #endif // ARM_REGISTER_ALLOCATOR_H 