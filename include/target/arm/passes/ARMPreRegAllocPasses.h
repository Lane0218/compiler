/**
 * @file ARMPreRegAllocPasses.h
 * @brief ARM寄存器分配前优化Pass集合
 * 
 * 本文件定义了各种寄存器分配前优化Pass的具体实现。
 * 这些Pass在指令选择后、寄存器分配前执行，操作虚拟寄存器。
 */

#ifndef ARM_PRE_REG_ALLOC_PASSES_H
#define ARM_PRE_REG_ALLOC_PASSES_H

#include "passes/ARMPassNew.h"
#include "ARM.h"
#include <unordered_map>
#include <unordered_set>

namespace Target {
namespace ARM {

/**
 * @brief ARM指令合并Pass (寄存器分配前版本)
 *
 * 专注于ARM特有的指令合并优化，避免与IR阶段重复：
 * - ARM寻址模式优化 (base+offset, indexed addressing)
 * - ARM条件执行指令合并
 * - ARM特有的指令形式优化 (如MADD, MSUB等)
 */
class ARMPreRegAllocInstructionCombining : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMPreRegAllocInstructionCombining";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 10; }

private:
    /**
     * @brief 优化ARM寻址模式
     */
    bool optimizeAddressingModes(ARMBasicBlock* block);

    /**
     * @brief 合并ARM条件执行指令
     */
    bool combineConditionalInstructions(ARMBasicBlock* block);

    /**
     * @brief 生成ARM复合指令 (MADD, MSUB等)
     */
    bool generateCompoundInstructions(ARMBasicBlock* block);

    /**
     * @brief 检查是否可以使用ARM条件执行
     */
    bool canUseConditionalExecution(const ARMInstruction* inst) const;
};

/**
 * @brief ARM窥孔优化Pass (寄存器分配前版本)
 *
 * 专注于ARM特有的窥孔优化，避免与IR/MIR阶段重复：
 * - ARM立即数优化 (利用ARM的12位立即数)
 * - ARM移位操作优化 (LSL, LSR, ASR, ROR)
 * - ARM条件码优化
 */
class ARMPreRegAllocPeepholeOptimization : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMPreRegAllocPeepholeOptimization";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 20; }

private:
    /**
     * @brief 优化ARM立即数使用
     */
    bool optimizeImmediateValues(ARMBasicBlock* block);

    /**
     * @brief 优化ARM移位操作
     */
    bool optimizeShiftOperations(ARMBasicBlock* block);

    /**
     * @brief 优化ARM条件码使用
     */
    bool optimizeConditionCodes(ARMBasicBlock* block);

    /**
     * @brief 检查立即数是否可以编码为ARM立即数
     */
    bool canEncodeAsARMImmediate(int64_t value) const;

    /**
     * @brief 检查是否可以使用移位操作
     */
    bool canUseShiftOperation(const ARMInstruction* inst) const;
};

/**
 * @brief ARM机器级窥孔优化Pass (寄存器分配前版本)
 *
 * 由于MIR阶段的窥孔优化被禁用，在ARM层面补充这些优化。
 * 专注于ARM特有的指令模式优化。
 */
class ARMPreRegAllocMachineCodePeephole : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMPreRegAllocMachineCodePeephole";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 25; }

private:
    /**
     * @brief 优化简单算术运算 (如 ADD x, y, #0 -> MOV x, y)
     */
    bool optimizeTrivialArithmetic(ARMBasicBlock* block);

    /**
     * @brief 优化乘法运算 (如 MUL x, y, #1 -> MOV x, y)
     */
    bool optimizeMultiplication(ARMBasicBlock* block);

    /**
     * @brief 消除冗余移动指令
     */
    bool eliminateRedundantMoves(ARMBasicBlock* block);

    /**
     * @brief 检查是否为幂次乘法（可转换为移位）
     */
    bool isPowerOfTwoMultiply(const ARMInstruction* inst) const;
};

/**
 * @brief ARM条件执行优化Pass
 *
 * 利用ARM的条件执行特性优化分支代码。
 * 这是ARM特有的优化，IR阶段无法处理。
 */
class ARMConditionalExecutionOptimization : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMConditionalExecutionOptimization";
    }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 30; }

private:
    /**
     * @brief 识别可以条件执行的指令序列
     */
    bool identifyConditionalSequences(ARMBasicBlock* block);

    /**
     * @brief 将分支转换为条件执行
     */
    bool convertBranchesToConditional(ARMFunction* func);

    /**
     * @brief 检查指令是否支持条件执行
     */
    bool supportsConditionalExecution(const ARMInstruction* inst) const;

    /**
     * @brief 分析条件码依赖
     */
    bool analyzeConditionCodeDependencies(ARMBasicBlock* block);
};

/**
 * @brief ARM虚拟寄存器合并Pass
 * 
 * 在寄存器分配前尝试合并可以使用同一物理寄存器的虚拟寄存器。
 */
class ARMVirtualRegisterCoalescing : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { 
        return "ARMVirtualRegisterCoalescing"; 
    }
    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 40; }

private:
    /**
     * @brief 收集移动指令
     */
    void collectMoveInstructions(ARMFunction* func);
    
    /**
     * @brief 检查两个虚拟寄存器是否可以合并
     */
    bool canCoalesceVirtualRegisters(int vreg1, int vreg2, ARMFunction* func) const;
    
    /**
     * @brief 执行虚拟寄存器合并
     */
    bool performCoalescing(ARMFunction* func);
    
    /**
     * @brief 更新寄存器使用
     */
    void updateRegisterUsage(ARMFunction* func, int oldVReg, int newVReg);
    
    /// 移动指令列表
    std::vector<ARMInstruction*> moveInstructions;
    
    /// 虚拟寄存器合并映射
    std::unordered_map<int, int> coalescingMap;
};

/**
 * @brief ARM指令调度Pass
 *
 * 针对ARM64流水线特性进行指令调度优化。
 * 这需要了解ARM64的具体流水线结构，是ARM特有的优化。
 */
class ARMInstructionScheduling : public PreRegAllocPass {
public:
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override {
        return "ARMInstructionScheduling";
    }
    int getMinOptLevel() const override { return 2; }
    int getPriority() const override { return 50; }

private:
    /**
     * @brief 构建ARM64特定的依赖图
     */
    void buildARMDependencyGraph(ARMBasicBlock* block);

    /**
     * @brief 执行ARM64优化的列表调度
     */
    bool performARMListScheduling(ARMBasicBlock* block);

    /**
     * @brief 计算ARM64指令的调度优先级
     */
    int calculateARMSchedulingPriority(const ARMInstruction* inst) const;

    /**
     * @brief 检查ARM64特定的资源冲突
     */
    bool hasARMResourceConflict(const ARMInstruction* inst1,
                               const ARMInstruction* inst2) const;

    /**
     * @brief 获取ARM64指令延迟
     */
    int getARMInstructionLatency(const ARMInstruction* inst) const;
};

} // namespace ARM
} // namespace Target

#endif // ARM_PRE_REG_ALLOC_PASSES_H
