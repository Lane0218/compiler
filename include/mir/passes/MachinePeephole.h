#pragma once

#include "MIROptimizer.h"
#include "MIR.h"

#include <memory>
#include <vector>

namespace MIR {

/**
 * @brief MachinePeephole 窥孔优化pass
 * 
 * 在MachineIR级别进行局部优化，包括：
 * - 平凡算术优化 (如 x + 0 = x)
 * - 强度削减 (如 x * 4 = x << 2)  
 * - 算术链合并
 * - 冗余移动消除
 * - Load/Store模式优化
 * - 比较指令优化
 * - 位运算优化
 * - 地址计算优化
 * - 常量折叠
 */
class MachinePeephole : public MachineBlockPass {
public:
    MachinePeephole() : MachineBlockPass("MachinePeephole"),
                       trivialArithmeticOptimized(0),
                       redundantAddressCalcOptimized(0),
                       strengthReductionOptimized(0),
                       redundantMoveOptimized(0),
                       arithmeticChainOptimized(0),
                       stackLoadOptimized(0),
                       indirectCopyOptimized(0) {}

    /**
     * @brief 在基本块上运行窥孔优化
     * @param block 要优化的基本块
     * @return 如果进行了优化则返回true
     */
    bool runOnBasicBlock(MachineBasicBlock* block);

    /**
     * @brief 打印优化统计信息
     */
    void printStatistics() const;

    /**
     * @brief 重置统计信息
     */
    void resetStatistics();

private:
    // 核心优化方法
    
    /**
     * @brief 优化平凡算术运算
     * 如：ADD Rx, Ry, #0 => MOVE Rx, Ry
     *     MUL Rx, Ry, #1 => MOVE Rx, Ry
     *     MUL Rx, Ry, #0 => MOVE Rx, #0
     */
    bool optimizeTrivialArithmetic(MachineBasicBlock* block);

    /**
     * @brief 强度削减优化
     * 如：MUL Rx, Ry, #4 => SHL Rx, Ry, #2
     *     DIV Rx, Ry, #8 => SAR Rx, Ry, #3
     */
    bool optimizeStrengthReduction(MachineBasicBlock* block);

    /**
     * @brief 算术运算链优化
     * 如：ADD Rx, Ry, #4; ADD Rx, Rx, #8 => ADD Rx, Ry, #12
     */
    bool optimizeArithmeticChains(MachineBasicBlock* block);

    /**
     * @brief 冗余移动指令消除
     * 如：MOVE Rx, Rx => 删除
     */
    bool optimizeRedundantMoves(MachineBasicBlock* block);

    /**
     * @brief Load/Store模式优化
     * 如：STORE [addr], Rx; LOAD Ry, [addr] => STORE [addr], Rx; MOVE Ry, Rx
     */
    bool optimizeLoadStorePatterns(MachineBasicBlock* block);

    /**
     * @brief 比较指令模式优化  
     * 如：CMP Rx, #0 => TEST Rx, Rx (在某些架构上更高效)
     */
    bool optimizeComparePatterns(MachineBasicBlock* block);

    /**
     * @brief 位运算模式优化
     * 如：AND Rx, Ry, #0 => MOVE Rx, #0
     *     OR Rx, Ry, #0 => MOVE Rx, Ry
     *     XOR Rx, Ry, Ry => MOVE Rx, #0
     */
    bool optimizeBitwisePatterns(MachineBasicBlock* block);

    /**
     * @brief 地址计算优化
     * 如：ADD Rx, Ry, #offset; LOAD Rz, [Rx] => LOAD Rz, [Ry + offset]
     */
    bool optimizeAddressCalculation(MachineBasicBlock* block);

    /**
     * @brief 常量折叠优化
     * 如：ADD Rx, #5, #3 => MOVE Rx, #8
     */
    bool optimizeConstantFolding(MachineBasicBlock* block);

    /**
     * @brief 栈加载消除优化
     * 如：STORE [addr], Rx; LOAD Ry, [addr] => STORE [addr], Rx; MOVE Ry, Rx
     */
    bool optimizeStackLoads(MachineBasicBlock* block);

    /**
     * @brief 间接复制消除优化
     * 如：MOVE A, B; MOVE C, A => MOVE A, B; MOVE C, B
     */
    bool optimizeIndirectCopy(MachineBasicBlock* block);

    /**
     * @brief 浮点除法转乘法倒数优化
     * 如：FDIV Rx, Ry, #2.0 => FMUL Rx, Ry, #0.5
     */
    bool optimizeFloatingPointDivision(MachineBasicBlock* block);

    /**
     * @brief 精度敏感性分析
     * 判断当前函数是否对浮点精度敏感，决定是否应用浮点优化
     */
    bool isPrecisionSensitive(MachineBasicBlock* block);


    // 辅助方法

    /**
     * @brief 检查一个数是否是2的幂
     */
    bool isPowerOfTwo(int64_t value) const;

    /**
     * @brief 计算一个2的幂的指数
     */
    int getLog2(int64_t value) const;

    /**
     * @brief 检查是否是冗余的移动指令
     */
    bool isRedundantMove(const MachineInstruction* instr) const;

    /**
     * @brief 检查是否是无效的算术操作
     * 如：ADD Rx, Ry, #0 或 MUL Rx, Ry, #1
     */
    bool isNopArithmetic(const MachineInstruction* instr) const;

    /**
     * @brief 检查两条指令是否可以合并
     */
    bool canCombineInstructions(const MachineInstruction* instr1, 
                               const MachineInstruction* instr2) const;

    /**
     * @brief 获取指令的估计执行代价
     */
    int getInstructionCost(MachineOpcode opcode) const;

    /**
     * @brief 检查两个地址操作数是否相同
     */
    bool isSameAddress(const MachineOperand& addr1, const MachineOperand& addr2) const;

    /**
     * @brief 检查指令是否可能修改指定地址
     */
    bool mayModifyAddress(const MachineInstruction* instr, const MachineOperand& addr) const;

    /**
     * @brief 检查寄存器在指定范围内是否被修改
     */
    bool isRegisterModified(int reg, MachineBasicBlock* block, size_t start, size_t end) const;

    // 统计信息
    mutable int trivialArithmeticOptimized;        ///< 平凡算术优化次数
    mutable int redundantAddressCalcOptimized;     ///< 冗余地址计算优化次数
    mutable int strengthReductionOptimized;        ///< 强度削减优化次数
    mutable int redundantMoveOptimized;           ///< 冗余移动优化次数
    mutable int arithmeticChainOptimized;         ///< 算术链优化次数
    mutable int stackLoadOptimized;               ///< 栈加载优化次数
    mutable int indirectCopyOptimized;            ///< 间接复制优化次数
};

} // namespace MIR