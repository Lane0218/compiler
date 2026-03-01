#ifndef MIR_EXPRESSION_DECOMPOSITION_H
#define MIR_EXPRESSION_DECOMPOSITION_H

#include "MIR.h"
#include "MIROptimizer.h"
#include <vector>
#include <unordered_set>
#include <unordered_map>
#include <memory>

namespace MIR {

/**
 * @brief 表达式分解优化Pass
 *
 * 该Pass用于解决复杂表达式导致的寄存器溢出问题。
 * 通过将大型表达式分解为多个小的临时变量，减少寄存器压力。
 *
 * 主要功能：
 * - 检测包含大量项的加法/减法表达式
 * - 将复杂表达式分解为多个简单的子表达式
 * - 引入临时虚拟寄存器存储中间结果
 * - 保持表达式语义不变
 */
class ExpressionDecompositionPass : public MachineFunctionPass {
private:
    int tempVarCounter = 0;
    static const int MAX_TERMS_PER_EXPR = 6; // 每个表达式最多6项，避免寄存器压力
    
    // 统计信息
    int expressionsDecomposed = 0;
    int tempVariablesCreated = 0;
    
public:
    ExpressionDecompositionPass() : MachineFunctionPass("ExpressionDecomposition") {}
    ~ExpressionDecompositionPass() = default;

    /**
     * @brief 对MIR函数执行表达式分解优化
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool runOnFunction(MachineFunction* func) override;
    
    /**
     * @brief 获取统计信息
     */
    int getExpressionsDecomposed() const { return expressionsDecomposed; }
    int getTempVariablesCreated() const { return tempVariablesCreated; }
    
    /**
     * @brief 重置统计信息
     */
    void resetStatistics() override;

    /**
     * @brief 打印统计信息
     */
    void printStatistics() const override;

private:
    /**
     * @brief 检查指令是否为需要分解的大表达式
     * @param inst 指令
     * @return 是否需要分解
     */
    bool isLargeExpression(const MachineInstruction* inst);
    
    /**
     * @brief 计算表达式中的项数
     * @param inst 指令
     * @param visited 已访问的指令集合，避免循环
     * @return 项数
     */
    int countTerms(const MachineInstruction* inst, std::unordered_set<const MachineInstruction*>& visited);
    
    /**
     * @brief 分解表达式为多个小表达式
     * @param inst 原始指令
     * @param block 所在基本块
     * @return 分解后的指令序列
     */
    std::vector<std::unique_ptr<MachineInstruction>> decomposeExpression(
        const MachineInstruction* inst, 
        MachineBasicBlock* block
    );
    
    /**
     * @brief 收集表达式中的所有项
     * @param inst 指令
     * @param terms 收集到的项
     * @param visited 已访问的指令集合
     */
    void collectTerms(
        const MachineInstruction* inst, 
        std::vector<MachineOperand>& terms,
        std::unordered_set<const MachineInstruction*>& visited
    );
    
    /**
     * @brief 创建临时虚拟寄存器
     * @param regType 寄存器类型
     * @return 新的虚拟寄存器ID
     */
    int createTempVirtualRegister(VRegType regType);
    
    /**
     * @brief 创建加法指令
     * @param result 结果操作数
     * @param operands 操作数列表
     * @param isFloat 是否为浮点运算
     * @return 新的指令
     */
    std::unique_ptr<MachineInstruction> createAddInstruction(
        const MachineOperand& result,
        const std::vector<MachineOperand>& operands,
        bool isFloat = false
    );
    
    /**
     * @brief 创建移动指令
     * @param dest 目标操作数
     * @param src 源操作数
     * @param isFloat 是否为浮点类型
     * @return 新的指令
     */
    std::unique_ptr<MachineInstruction> createMoveInstruction(
        const MachineOperand& dest,
        const MachineOperand& src,
        bool isFloat = false
    );
    
    /**
     * @brief 检查操作数是否为加法指令的结果
     * @param operand 操作数
     * @return 对应的指令指针，如果不是则返回nullptr
     */
    const MachineInstruction* getDefiningInstruction(const MachineOperand& operand, MachineBasicBlock* block);
    
    /**
     * @brief 判断指令是否为加法或减法
     * @param opcode 操作码
     * @return 是否为加减法
     */
    bool isAddOrSub(MachineOpcode opcode) const;
    
    /**
     * @brief 判断指令是否为浮点运算
     * @param opcode 操作码
     * @return 是否为浮点运算
     */
    bool isFloatOperation(MachineOpcode opcode) const;
};

} // namespace MIR

#endif // MIR_EXPRESSION_DECOMPOSITION_H
