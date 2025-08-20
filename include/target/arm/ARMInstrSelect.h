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
    ARMInstrSelect() = default;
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
    /// 当前处理的ARM模块
    ARMModule* currentModule;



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
     * @brief 选择位移指令
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectShiftInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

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
     * @brief 选择浮点算术指令
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectFloatArithmeticInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

    /**
     * @brief 选择比较指令（整数和浮点）
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectCompareInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

    /**
     * @brief 选择条件传输指令
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectConditionalInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

    /**
     * @brief 选择数据移动指令
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectMoveInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);

    /**
     * @brief 选择类型转换指令
     *
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectConversionInst(const MIR::MachineInstruction* mirInst,ARMFunction* func);







    /**
     * @brief 从MIR比较操作码获取ARM条件码
     *
     * @param opcode MIR比较操作码
     * @return ARM条件码
     */
    ARMCondition getConditionFromOpcode(MIR::MachineOpcode opcode);

    // 映射表，用于跟踪MIR与ARM之间的对应关系
    std::unordered_map<const MIR::MachineFunction*, ARMFunction*> functionMap;
    std::unordered_map<const MIR::MachineBasicBlock*, ARMBasicBlock*> basicBlockMap;
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTR_SELECT_H
