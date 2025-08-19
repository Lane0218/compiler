/**
 * @file MachinePeephole.h
 * @brief 该文件定义了机器级窥孔优化Pass，用于识别和优化特定的指令模式
 */

#ifndef MIR_MACHINEPEEPHOLE_H
#define MIR_MACHINEPEEPHOLE_H

#include "MIROptimizer.h"

namespace MIR {

/**
 * @class MachinePeephole
 * @brief 窥孔优化Pass，用于识别和优化特定的指令模式
 *
 * 这个Pass实现了多种窥孔优化，包括：
 * 1. 移除无效指令（如ADD Rx, Ry, 0 -> MOV Rx, Ry, MUL Rx, Ry, 1 -> MOV Rx, Ry）
 * 2. 优化冗余的地址计算（ADRP + ADD -> 合并）
 * 3. 优化重复的内存访问模式
 * 4. 强度削减（乘法转移位等）
 * 5. 移除冗余的移动指令
 * 6. 优化连续的算术运算
 */
class MachinePeephole : public MachineBlockPass {
private:
    // 优化统计信息
    int trivialArithmeticOptimized;
    int redundantAddressCalcOptimized;
    int strengthReductionOptimized;
    int redundantMoveOptimized;
    int arithmeticChainOptimized;

    // 优化方法
    bool optimizeTrivialArithmetic(MachineBasicBlock* block);
    bool optimizeRedundantAddressCalculation(MachineBasicBlock* block);
    bool optimizeStrengthReduction(MachineBasicBlock* block);
    bool optimizeRedundantMoves(MachineBasicBlock* block);
    bool optimizeArithmeticChains(MachineBasicBlock* block);

    // 辅助方法
    bool isPowerOfTwo(int64_t value) const;
    int getLog2(int64_t value) const;
    bool isRedundantMove(const MachineInstruction* instr) const;

public:
    MachinePeephole() : MachineBlockPass("MachinePeephole"),
                        trivialArithmeticOptimized(0),
                        redundantAddressCalcOptimized(0),
                        strengthReductionOptimized(0),
                        redundantMoveOptimized(0),
                        arithmeticChainOptimized(0) {}

    // 实现基本块级优化方法
    bool runOnBasicBlock(MachineBasicBlock* block) override;

    // 统计信息
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace MIR

#endif // MIR_MACHINEPEEPHOLE_H
