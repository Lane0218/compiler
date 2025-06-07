// #ifndef ARM_INSTR_SELECT_H
// #define ARM_INSTR_SELECT_H

// #include "mir/MIR.h"
// #include "target/arm/ARMInstructionSet.h"
// #include <unordered_map>
// #include <vector>

// namespace Target {
// namespace ARM {

// /**
//  * @brief ARM指令选择器
//  * 
//  * 负责将MIR指令转换为ARM指令序列。
//  * 这是后端代码生成的核心部分，将平台无关的MIR转换为
//  * ARM特定的指令序列。
//  */
// class ARMInstrSelect {
// public:
//     ARMInstrSelect();
//     ~ARMInstrSelect() = default;

//     /**
//      * @brief 对MIR模块执行指令选择
//      * 
//      * @param module MIR模块
//      * @return 是否成功完成指令选择
//      */
//     bool runOnModule(MIR::MachineModule* module);

//     /**
//      * @brief 对MIR函数执行指令选择
//      * 
//      * @param function MIR函数
//      * @return 是否成功完成指令选择
//      */
//     bool runOnFunction(MIR::MachineFunction* function);

//     /**
//      * @brief 对MIR基本块执行指令选择
//      * 
//      * @param block MIR基本块
//      * @return 是否成功完成指令选择
//      */
//     bool runOnBasicBlock(MIR::MachineBasicBlock* block);

// private:
//     /**
//      * @brief 选择加载指令
//      * 
//      * @param inst MIR加载指令
//      * @return 是否成功选择指令
//      */
//     bool selectLoad(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择存储指令
//      * 
//      * @param inst MIR存储指令
//      * @return 是否成功选择指令
//      */
//     bool selectStore(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择二元运算指令
//      * 
//      * @param inst MIR二元运算指令
//      * @return 是否成功选择指令
//      */
//     bool selectBinaryOp(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择比较指令
//      * 
//      * @param inst MIR比较指令
//      * @return 是否成功选择指令
//      */
//     bool selectCmp(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择跳转指令
//      * 
//      * @param inst MIR跳转指令
//      * @return 是否成功选择指令
//      */
//     bool selectBranch(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择函数调用指令
//      * 
//      * @param inst MIR调用指令
//      * @return 是否成功选择指令
//      */
//     bool selectCall(MIR::MachineInstruction* inst);

//     /**
//      * @brief 选择返回指令
//      * 
//      * @param inst MIR返回指令
//      * @return 是否成功选择指令
//      */
//     bool selectReturn(MIR::MachineInstruction* inst);

//     /**
//      * @brief 替换MIR指令为ARM指令
//      * 
//      * @param block 基本块
//      * @param iter 指令迭代器
//      * @param armInsts ARM指令序列
//      * @return 新的指令迭代器
//      */
//     MIR::MachineBasicBlock::iterator replaceInstruction(
//         MIR::MachineBasicBlock* block,
//         MIR::MachineBasicBlock::iterator iter,
//         const std::vector<MIR::MachineInstruction*>& armInsts);

//     /**
//      * @brief 检查立即数是否可以作为ARM指令的操作数
//      * 
//      * @param imm 立即数值
//      * @param type 指令类型
//      * @return 是否可用
//      */
//     bool isLegalImmediate(int64_t imm, ARMInstrType type) const;

//     /**
//      * @brief 为不合法的立即数创建加载序列
//      * 
//      * @param block 基本块
//      * @param iter 指令迭代器
//      * @param imm 立即数值
//      * @param destReg 目标寄存器
//      * @return 新的指令迭代器
//      */
//     MIR::MachineBasicBlock::iterator loadImmediate(
//         MIR::MachineBasicBlock* block,
//         MIR::MachineBasicBlock::iterator iter,
//         int64_t imm,
//         int destReg);
// };

// } // namespace ARM
// } // namespace Target

// #endif // ARM_INSTR_SELECT_H
