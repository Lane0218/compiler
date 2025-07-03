/**
 * @file MachinePeephole.h
 * @brief 该文件定义了机器级窥孔优化Pass，用于识别和优化特定的指令模式
 */

#ifndef MIR_MACHINEPEEPHOLE_H
#define MIR_MACHINEPEEPHOLE_H

#include "mir/MIROptimizer.h"

namespace MIR {

/**
 * @class MachinePeephole
 * @brief 窥孔优化Pass，用于识别和优化特定的指令模式
 * 
 * 这个Pass实现了简单的窥孔优化，当前包括：
 * 1. 移除无效指令（如ADD Rx, Ry, 0 -> MOV Rx, Ry, MUL Rx, Ry, 1 -> MOV Rx, Ry）
 * 
 * 注意：由于MIR层次的限制，以下优化暂时无法实现：
 * 1. 移除冗余的移动指令（MOV Rx, Rx）
 * 2. 合并连续的移动指令（MOV Rx, Ry; MOV Ry, Rz -> MOV Rx, Rz）
 */
class MachinePeephole : public MachineBlockPass {
private:
    // 优化统计信息
    int trivialArithmeticOptimized;

    // 优化方法
    bool optimizeTrivialArithmetic(MachineBasicBlock* block);

public:
    MachinePeephole() : MachineBlockPass("MachinePeephole"), 
                        trivialArithmeticOptimized(0) {}
    
    // 实现基本块级优化方法
    bool runOnBasicBlock(MachineBasicBlock* block) override;
    
    // 统计信息
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace MIR

#endif // MIR_MACHINEPEEPHOLE_H
