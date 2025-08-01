/**
 * @file ARMInstrSelect.h
 * @brief ARM指令选择模块
 * 
 * 本文件定义了ARM指令选择器ARMInstrSelect，负责将MIR指令转换为ARM指令序列。
 * 这是后端代码生成的核心部分，实现了平台无关的MIR到ARM特定指令的映射。
 * 
 * 指令选择过程包括：
 * 1. 从MIR模块构建ARM模块
 * 2. 从MIR函数构建ARM函数
 * 3. 将MIR基本块映射到ARM基本块
 * 4. 将MIR指令转换为适当的ARM指令序列
 * 
 * 对于不同类型的指令（算术、内存、控制流、浮点），采用特定的转换策略。
 */

#ifndef ARM_INSTR_SELECT_H
#define ARM_INSTR_SELECT_H

#include "MIR.h"
#include "ARMInstructionSet.h"
#include "ARMInstruction.h"
#include "ARM.h"
#include <unordered_map>
#include <vector>
#include <memory>

namespace Target {
namespace ARM {

/**
 * @brief ARM指令选择器
 * 
 * 负责将MIR指令转换为ARM指令序列。
 * 这是后端代码生成的核心部分，将平台无关的MIR转换为
 * ARM特定的指令序列。
 */
class ARMInstrSelect {
public:
    ARMInstrSelect();
    ~ARMInstrSelect() = default;
    ARMBasicBlock* curBasicBlock;
    /**
     * @brief 对MIR模块执行指令选择，生成ARM模块
     * 
     * @param module MIR模块
     * @return 生成的ARM模块
     */
    std::unique_ptr<ARMModule> select(const MIR::MachineModule* module);


private:
    /// 指令类别枚举
    enum class InstructionCategory {
        Arithmetic,
        Memory,
        ControlFlow,
        Float,
        Other
    };

    /**
     * @brief 从MIR函数构建ARM函数
     * 
     * @param mirFunc MIR函数
     * @param module 所属的ARM模块
     * @return 构建的ARM函数
     */
    std::unique_ptr<ARMFunction> selectFunction(const MIR::MachineFunction* mirFunc, ARMModule* module);
    
    /**
     * @brief 从MIR基本块构建ARM基本块
     * 
     * @param mirBB MIR基本块
     * @param function 所属的ARM函数
     * @return 构建的ARM基本块
     */
    std::unique_ptr<ARMBasicBlock> selectBasicBlock(const MIR::MachineBasicBlock* mirBB, ARMFunction* function);
    
    /**
     * @brief 将MIR操作数转换为ARM操作数
     * 
     * @param mirOp MIR操作数
     * @return ARM操作数
     */
    ARMOperand convertOperand(const MIR::MachineOperand& mirOp,ARMFunction* func=0,bool alloca=0);
    
    /**
     * @brief 获取指令类别
     * 
     * @param opcode MIR操作码
     * @return 指令类别
     */
    InstructionCategory getInstructionCategory(MIR::MachineOpcode opcode);
    
    /**
     * @brief 从MIR指令生成ARM指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectInstruction(const MIR::MachineInstruction* mirInst,ARMFunction* func=0);
    
    /**
     * @brief 选择算术指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectArithmeticInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);
    
    /**
     * @brief 选择内存指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectMemoryInst(const MIR::MachineInstruction* mirInst,ARMFunction* func=0);
    
    /**
     * @brief 选择控制流指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectControlFlowInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);
    
    /**
     * @brief 选择浮点指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectFloatInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

    /**
     * @brief 检查立即数是否合法
     * 
     * @param imm 立即数值
     * @param type 使用类型（0为整数，1为浮点）
     * @return 是否合法
     */
    bool isLegalImmediate(int64_t imm, int type) const;

    /**
     * @brief 加载立即数到寄存器
     *
     * @param imm 立即数值
     * @param destReg 目标寄存器
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> loadImmediate(int64_t imm, int destReg, ARMRegType regType=ARMRegType::INT);

    /**
     * @brief 加载浮点数位模式到寄存器
     *
     * 专门用于加载IEEE 754浮点数的位模式，将32位位模式当作无符号整数处理，
     * 避免loadImmediate函数中对负数的特殊处理逻辑。
     *
     * @param bitPattern IEEE 754位模式（32位无符号整数）
     * @param destReg 目标寄存器
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> loadFloatBitPattern(uint32_t bitPattern, int destReg);

    /**
     * @brief 转换浮点操作数，正确处理浮点立即数
     *
     * @param mirOp MIR操作数
     * @param func ARM函数
     * @param armInsts 指令序列（用于插入临时指令）
     * @return ARM操作数
     */
    ARMOperand convertFloatOperand(const MIR::MachineOperand& mirOp, ARMFunction* func, std::vector<std::unique_ptr<ARMInstruction>>& armInsts);

    // 映射表，用于跟踪MIR与ARM之间的对应关系
    std::unordered_map<const MIR::MachineFunction*, ARMFunction*> functionMap;
    std::unordered_map<const MIR::MachineBasicBlock*, ARMBasicBlock*> basicBlockMap;
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTR_SELECT_H
