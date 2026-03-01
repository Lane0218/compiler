/**
 * @file ARMPostRegAllocPasses.h
 * @brief ARM寄存器分配后优化Pass集合
 * 
 * 本文件定义了各种寄存器分配后优化Pass的具体实现。
 * 这些Pass在寄存器分配后、栈布局确定后、汇编生成前执行，操作物理寄存器。
 */

#ifndef ARM_POST_REG_ALLOC_PASSES_H
#define ARM_POST_REG_ALLOC_PASSES_H

#include "passes/ARMPassNew.h"
#include "passes/postOpt/ARMPostRegAllocInstructionCombining.h"
#include "passes/postOpt/ARMLoopPrefetchOptimization.h"
#include "ARM.h"
#include <unordered_map>
#include <unordered_set>

namespace Target {
namespace ARM {

/**
 * @brief ARM机器码窥孔优化Pass (寄存器分配后版本)
 *
 * 在物理寄存器阶段进行窥孔优化，包括：
 * - 消除冗余的寄存器移动
 * - 优化内存访问模式
 * - 利用ARM64特殊指令形式
 */
class ARMPostRegAllocMachineCodePeephole : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMPostRegAllocMachineCodePeephole";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 10; }

private:
    /**
     * @brief 消除冗余的寄存器移动
     */
    bool eliminateRedundantMoves(ARMBasicBlock* block);
    
    /**
     * @brief 优化内存访问模式
     */
    bool optimizeMemoryAccess(ARMBasicBlock* block);
    
    /**
     * @brief 利用ARM64的复合指令
     */
    bool useCompoundInstructions(ARMBasicBlock* block);
    
    /**
     * @brief 检查两个物理寄存器是否相同
     */
    bool isSamePhysicalRegister(const ARMOperand& op1, const ARMOperand& op2) const;
    
    /**
     * @brief 检查指令是否可以使用预/后索引模式
     */
    bool canUseIndexedAddressing(const ARMInstruction* inst) const;
};

/**
 * @brief ARM栈操作优化Pass
 * 
 * 优化栈相关操作，包括：
 * - 合并连续的栈操作
 * - 优化栈指针调整
 * - 减少不必要的栈访问
 */
class ARMStackOptimization : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMStackOptimization"; 
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 20; }

private:
    /**
     * @brief 合并连续的栈存储操作
     */
    bool mergeStackStores(ARMBasicBlock* block);
    
    /**
     * @brief 合并连续的栈加载操作
     */
    bool mergeStackLoads(ARMBasicBlock* block);
    
    /**
     * @brief 优化栈指针调整
     */
    bool optimizeStackPointerAdjustment(ARMFunction* func);
    
    /**
     * @brief 消除不必要的栈访问
     */
    bool eliminateUnnecessaryStackAccess(ARMBasicBlock* block);
    
    /**
     * @brief 检查指令是否为栈操作
     */
    bool isStackOperation(const ARMInstruction* inst) const;
    
    /**
     * @brief 获取栈操作的偏移量
     */
    int getStackOffset(const ARMInstruction* inst) const;
    
    /**
     * @brief 检查是否可以使用STP/LDP指令
     */
    bool canUsePairInstruction(const ARMInstruction* inst1, 
                              const ARMInstruction* inst2) const;
};

/**
 * @brief ARM分支优化Pass
 * 
 * 优化分支指令，包括：
 * - 消除不必要的跳转
 * - 优化条件分支
 * - 分支预测优化
 */
class ARMBranchOptimization : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMBranchOptimization"; 
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 30; }

private:
    /**
     * @brief 消除不必要的跳转
     */
    bool eliminateUnnecessaryJumps(ARMFunction* func);
    
    /**
     * @brief 优化条件分支
     */
    bool optimizeConditionalBranches(ARMBasicBlock* block);
    
    /**
     * @brief 合并基本块
     */
    bool mergeBasicBlocks(ARMFunction* func);
    
    /**
     * @brief 检查基本块是否可以合并
     */
    bool canMergeBlocks(const ARMBasicBlock* block1, 
                       const ARMBasicBlock* block2) const;
    
    /**
     * @brief 检查跳转是否为fallthrough
     */
    bool isFallthroughJump(const ARMInstruction* inst, 
                          const ARMBasicBlock* currentBlock) const;
};

/**
 * @brief ARM寄存器合并Pass (寄存器分配后版本)
 * 
 * 在物理寄存器分配后进行寄存器合并，消除不必要的移动指令。
 */
class ARMPostRegAllocRegisterCoalescing : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMPostRegAllocRegisterCoalescing"; 
    }
    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 40; }

private:
    /**
     * @brief 收集可以合并的移动指令
     */
    void collectCoalescableMoves(ARMFunction* func);
    
    /**
     * @brief 检查移动指令是否可以消除
     */
    bool canEliminateMove(const ARMInstruction* moveInst) const;
    
    /**
     * @brief 执行寄存器合并
     */
    bool performCoalescing(ARMFunction* func);
    
    /**
     * @brief 更新寄存器使用
     */
    void updateRegisterReferences(ARMFunction* func, int oldReg, int newReg);
    
    /// 可合并的移动指令列表
    std::vector<ARMInstruction*> coalescableMoves;
};

/**
 * @brief ARM尾调用优化Pass
 *
 * 注意：这与IR阶段的尾递归优化不同。
 * 尾递归优化：将递归调用转换为循环
 * 尾调用优化：将函数尾部的调用转换为跳转，避免栈帧开销
 */
class ARMTailCallOptimization : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMTailCallOptimization";
    }
    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 50; }

private:
    /**
     * @brief 识别尾调用（非递归）
     */
    bool identifyTailCalls(ARMFunction* func);

    /**
     * @brief 检查调用是否为尾调用
     */
    bool isTailCall(const ARMInstruction* callInst,
                   const ARMBasicBlock* block) const;

    /**
     * @brief 将尾调用转换为跳转
     */
    bool convertTailCallToJump(ARMInstruction* callInst);

    /**
     * @brief 检查函数调用约定是否兼容
     */
    bool isCallingConventionCompatible(const ARMFunction* caller,
                                      const std::string& calleeName) const;
};

/**
 * @brief ARM函数序言/尾声优化Pass
 *
 * 优化函数的序言和尾声代码，这是ARM特有的优化。
 */
class ARMPrologueEpilogueOptimization : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMPrologueEpilogueOptimization";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 60; }

private:
    /**
     * @brief 优化函数序言
     */
    bool optimizePrologue(ARMFunction* func);

    /**
     * @brief 优化函数尾声
     */
    bool optimizeEpilogue(ARMFunction* func);

    /**
     * @brief 合并栈指针调整
     */
    bool mergeStackAdjustments(ARMFunction* func);

    /**
     * @brief 优化寄存器保存/恢复
     */
    bool optimizeRegisterSaveRestore(ARMFunction* func);
};

/**
 * @brief ARM冗余指令消除Pass
 * 
 * 消除寄存器分配后产生的冗余指令。
 */
class ARMRedundantInstructionElimination : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMRedundantInstructionElimination"; 
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 60; }

private:
    /**
     * @brief 消除冗余的算术指令
     */
    bool eliminateRedundantArithmetic(ARMBasicBlock* block);
    
    /**
     * @brief 消除冗余的比较指令
     */
    bool eliminateRedundantComparisons(ARMBasicBlock* block);
    
    /**
     * @brief 消除冗余的加载指令
     */
    bool eliminateRedundantLoads(ARMBasicBlock* block);
    
    /**
     * @brief 检查指令是否冗余
     */
    bool isRedundantInstruction(const ARMInstruction* inst, 
                               const ARMBasicBlock* block) const;
};

/**
 * @brief ARM地址计算优化Pass
 * 
 * 优化地址计算，利用ARM64的寻址模式。
 */
class ARMAddressComputationOptimization : public PostRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMAddressComputationOptimization"; 
    }
    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 70; }

private:
    /**
     * @brief 优化基址+偏移寻址
     */
    bool optimizeBaseOffsetAddressing(ARMBasicBlock* block);
    
    /**
     * @brief 优化索引寻址
     */
    bool optimizeIndexedAddressing(ARMBasicBlock* block);
    
    /**
     * @brief 合并地址计算指令
     */
    bool combineAddressComputation(ARMBasicBlock* block);
    
    /**
     * @brief 检查是否可以使用复杂寻址模式
     */
    bool canUseComplexAddressing(const ARMInstruction* inst) const;
};

} // namespace ARM
} // namespace Target

#endif // ARM_POST_REG_ALLOC_PASSES_H
