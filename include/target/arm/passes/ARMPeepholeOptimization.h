#pragma once

#include "passes/ARMPass.h"
#include <vector>
#include <string>

namespace Target::ARM {

// 前向声明
class ARMFunction;
class ARMBasicBlock;
class ARMInstruction;

/**
 * ARM窥孔优化Pass
 * 主要针对82_long_func测试用例进行优化：
 * 1. 消除冗余的load/store对
 * 2. 优化除法和取模运算为位运算
 * 3. 消除重复的数组基地址计算
 * 4. 优化常见的算术运算模式
 */
class ARMPeepholeOptimization : public ARMPass {
public:
    ARMPeepholeOptimization() = default;
    ~ARMPeepholeOptimization() = default;

    bool runOnFunction(ARMFunction* function) override;
    std::string getName() const override;

private:
    bool runOnBasicBlock(ARMBasicBlock* bb);
    
    // 主要优化方法
    bool optimizeLoadStorePairs(ARMBasicBlock* bb);
    bool optimizeDivisionToShift(ARMBasicBlock* bb);
    bool optimizeModuloToAnd(ARMBasicBlock* bb);
    bool optimizeRedundantMoves(ARMBasicBlock* bb);
    bool optimizeArrayAccess(ARMBasicBlock* bb);
    
    // 模式匹配辅助方法
    bool isRedundantLoadStore(ARMInstruction* inst1, ARMInstruction* inst2);
    bool isDivisionByPowerOfTwo(ARMInstruction* inst, int& power);
    bool isModuloByPowerOfTwo(ARMInstruction* inst1, ARMInstruction* inst2, ARMInstruction* inst3, int& power);
    bool isRedundantMove(ARMInstruction* inst1, ARMInstruction* inst2);
    bool isArrayBaseAddressComputation(ARMInstruction* inst1, ARMInstruction* inst2);
    
    // 安全性检查
    bool isSafeToRemove(ARMBasicBlock* bb, size_t startIdx, size_t endIdx);
    bool hasMemoryDependency(ARMInstruction* inst1, ARMInstruction* inst2);
    bool hasRegisterDependency(ARMInstruction* inst1, ARMInstruction* inst2);
    
    // 工具方法
    bool isLoadInstruction(ARMInstruction* inst);
    bool isStoreInstruction(ARMInstruction* inst);
    bool isDivisionInstruction(ARMInstruction* inst);
    bool isModuloInstruction(ARMInstruction* inst);
    bool isMoveInstruction(ARMInstruction* inst);
    bool isAddressComputation(ARMInstruction* inst);
    
    std::string getMemoryOperand(ARMInstruction* inst);
    std::string getSourceRegister(ARMInstruction* inst);
    std::string getDestRegister(ARMInstruction* inst);
    
    // 统计信息
    int optimizedInstructions = 0;
    int removedLoadStores = 0;
    int optimizedDivisions = 0;
    int optimizedModulos = 0;
    int removedMoves = 0;
    int optimizedArrayAccesses = 0;
};

} // namespace Target::ARM
