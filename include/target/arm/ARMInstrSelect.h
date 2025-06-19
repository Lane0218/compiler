#ifndef ARM_INSTR_SELECT_H
#define ARM_INSTR_SELECT_H

#include "mir/MIR.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMInstruction.h"
#include "target/arm/ARM.h"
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

    /**
     * @brief 对MIR模块执行指令选择
     * 
     * @param module MIR模块
     * @return 是否成功完成指令选择
     */
    bool runOnModule(MIR::MachineModule* module);

    /**
     * @brief 对MIR函数执行指令选择
     * 
     * @param function MIR函数
     * @return 是否成功完成指令选择
     */
    bool runOnFunction(MIR::MachineFunction* function);

    /**
     * @brief 对MIR基本块执行指令选择
     * 
     * @param block MIR基本块
     * @return 是否成功完成指令选择
     */
    bool runOnBasicBlock(MIR::MachineBasicBlock* block);

    /**
     * @brief 从MIR模块构建ARM模块
     * 
     * @param mirModule MIR模块
     * @return 构建的ARM模块
     */
    std::unique_ptr<ARMModule> buildModule(const MIR::MachineModule* mirModule);
    
    /**
     * @brief 从MIR函数构建ARM函数
     * 
     * @param mirFunc MIR函数
     * @return 构建的ARM函数
     */
    std::unique_ptr<ARMFunction> buildFunction(const MIR::MachineFunction* mirFunc);
    
    /**
     * @brief 从MIR基本块构建ARM基本块
     * 
     * @param mirBB MIR基本块
     * @return 构建的ARM基本块
     */
    std::unique_ptr<ARMBasicBlock> buildBasicBlock(const MIR::MachineBasicBlock* mirBB);
    
    /**
     * @brief 将MIR操作数转换为ARM操作数
     * 
     * @param mirOp MIR操作数
     * @return ARM操作数
     */
    ARMOperand convertOperand(const MIR::MachineOperand& mirOp);

private:
    /// 指令类别枚举
    enum class InstructionCategory {
        Arithmetic,
        Memory,
        ControlFlow,
        Float,
        Other
    };

    /// @brief Selects and replaces a single generic instruction with a sequence of
    /// target instructions.
    /// @param block The basic block containing the instruction.
    /// @param iter An iterator pointing to the instruction to be replaced.
    /// @return An iterator pointing to the instruction following the original one.
    std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator
    selectInstruction(MIR::MachineBasicBlock* block,
                     std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator iter);

    /**
     * @brief 选择加载指令
     * 
     * @param inst MIR加载指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectLoad(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择存储指令
     * 
     * @param inst MIR存储指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectStore(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择二元运算指令
     * 
     * @param inst MIR二元运算指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectBinaryOp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);
    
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
    std::vector<std::unique_ptr<ARMInstruction>> selectArmInstruction(const MIR::MachineInstruction* mirInst);
    
    /**
     * @brief 选择算术指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectArithmeticInst(const MIR::MachineInstruction* mirInst);
    
    /**
     * @brief 选择内存指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectMemoryInst(const MIR::MachineInstruction* mirInst);
    
    /**
     * @brief 选择控制流指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectControlFlowInst(const MIR::MachineInstruction* mirInst);
    
    /**
     * @brief 选择浮点指令
     * 
     * @param mirInst MIR指令
     * @return ARM指令序列
     */
    std::vector<std::unique_ptr<ARMInstruction>> selectFloatInst(const MIR::MachineInstruction* mirInst);

    /**
     * @brief 选择比较指令
     * 
     * @param inst MIR比较指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectCmp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择跳转指令
     * 
     * @param inst MIR跳转指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectBranch(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择函数调用指令
     * 
     * @param inst MIR调用指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectCall(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择返回指令
     * 
     * @param inst MIR返回指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectReturn(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择移动指令
     * 
     * @param inst MIR移动指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectMove(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择浮点二元运算指令
     * 
     * @param inst MIR浮点二元运算指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectFloatBinaryOp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择浮点比较指令
     * 
     * @param inst MIR浮点比较指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectFloatCmp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择浮点移动指令
     * 
     * @param inst MIR浮点移动指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectFloatMove(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择整数转浮点指令
     * 
     * @param inst MIR整数转浮点指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectIntToFloat(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 选择浮点转整数指令
     * 
     * @param inst MIR浮点转整数指令
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功选择指令
     */
    bool selectFloatToInt(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 替换MIR指令为ARM指令
     * 
     * @param block 基本块
     * @param iter 指令迭代器
     * @param armInsts ARM指令序列
     * @return 新的指令迭代器
     */
    std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator replaceInstruction(
        MIR::MachineBasicBlock* block,
        std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator iter,
        const std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 将ARM指令序列转换为MIR指令序列
     * 
     * @param armInsts ARM指令序列
     * @return MIR指令序列
     */
    std::vector<MIR::MachineInstruction*> convertARMToMIR(const std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 检查立即数是否可以作为ARM指令的操作数
     * 
     * @param imm 立即数值
     * @param type 指令类型
     * @return 是否可用
     */
    bool isLegalImmediate(int64_t imm, int type) const;

    /**
     * @brief 为不合法的立即数创建加载序列
     * 
     * @param imm 立即数值
     * @param destReg 目标寄存器
     * @param armInsts 输出参数，用于存储生成的ARM指令序列
     * @return 是否成功生成指令序列
     */
    bool loadImmediate(int64_t imm, int destReg, std::vector<ARMInstruction*>& armInsts);

    /**
     * @brief 为虚拟寄存器分配物理寄存器
     * 
     * @param virtReg 虚拟寄存器号
     * @param isFloat 是否为浮点寄存器
     * @return 分配的物理寄存器号
     */
    int allocateRegister(int virtReg, bool isFloat = false);
    
    /**
     * @brief 获取为虚拟寄存器分配的物理寄存器
     * 
     * @param virtReg 虚拟寄存器号
     * @return 物理寄存器号，如果未分配则返回-1
     */
    int getPhysicalRegister(int virtReg) const;

    MIR::MachineFunction* m_func; ///< The current function being processed.

    // ARM指令到MIR指令的映射关系
    std::unordered_map<ARMInstruction*, MIR::MachineInstruction*> m_armToMIRMap;
    
    // 从MIR基本块到ARM基本块的映射
    std::unordered_map<MIR::MachineBasicBlock*, ARMBasicBlock*> blockMap;
    
    // 虚拟寄存器到物理寄存器的映射
    std::unordered_map<int, int> regMapping;
    
    // 下一个可用的临时寄存器号
    int nextTempReg;
    
    // 当前处理的ARM函数
    ARMFunction* currentFunction;
};

} // namespace ARM
} // namespace Target

#endif // ARM_INSTR_SELECT_H
