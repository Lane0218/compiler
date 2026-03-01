/**
 * @file ARMLoopPrefetchOptimization.h
 * @brief ARM循环预取优化Pass
 * 
 * 本文件定义了ARM循环预取优化Pass，在寄存器分配后分析循环中的内存访问模式，
 * 并插入适当的预取指令（PLD/PLDW/PLI）来提高缓存命中率和内存访问性能。
 * 
 * 主要功能：
 * - 复用现有的ARM控制流分析来识别循环
 * - 分析循环中的规律性内存访问模式
 * - 基于ARM Cortex-A53缓存特性进行成本效益分析
 * - 插入最优的预取指令
 */

#ifndef ARM_LOOP_PREFETCH_OPTIMIZATION_H
#define ARM_LOOP_PREFETCH_OPTIMIZATION_H

#include "passes/ARMPassNew.h"
#include "passes/analysis/ARMControlFlowAnalysis.h"
#include "ARMInstructionSet.h"
#include "ARM.h"
#include <memory>
#include <vector>
#include <unordered_map>

namespace Target {
namespace ARM {

/**
 * @brief 内存访问模式分析结果
 * 
 * 描述循环中单个内存访问指令的特征，包括寻址模式、
 * 循环变量使用情况、访问步长等信息。
 */
struct MemoryAccessPattern {
    ARMInstruction* instruction;              // 原始内存访问指令
    ARMBasicBlock* block;                    // 所在基本块
    Analysis::LoopInfo* loop;                // 所属循环
    
    // 寻址模式分类
    enum AccessType {
        STACK_ACCESS,        // 栈访问：[fp, #offset]
        GLOBAL_ACCESS,       // 全局访问：[base, #offset] 
        ARRAY_ACCESS,        // 数组访问：[base, index, lsl #scale]
        POINTER_ACCESS,      // 指针访问：[ptr]
        UNKNOWN_ACCESS       // 未知模式
    } accessType;
    
    // 地址信息（寄存器分配后已确定）
    int baseRegister;                        // 基址寄存器（物理寄存器）
    int indexRegister;                       // 索引寄存器（如果有）
    int exactOffset;                         // 精确偏移量
    int scaleShift;                          // 缩放位移（lsl #n）
    int stride;                              // 访问步长
    
    // 循环相关信息
    bool isRegularAccess;                    // 是否为规律访问
    bool isWriteAccess;                      // 是否为写访问
    bool usesLoopVariable;                   // 是否使用循环变量
    int loopVariableReg;                     // 循环变量寄存器
    int accessFrequency;                     // 在循环中的访问频率
    
    MemoryAccessPattern() 
        : instruction(nullptr), block(nullptr), loop(nullptr),
          accessType(UNKNOWN_ACCESS), baseRegister(-1), indexRegister(-1),
          exactOffset(0), scaleShift(0), stride(0), isRegularAccess(false),
          isWriteAccess(false), usesLoopVariable(false), 
          loopVariableReg(-1), accessFrequency(1) {}
};

/**
 * @brief ARM循环预取优化Pass（寄存器分配后）
 * 
 * 在寄存器分配后执行的预取优化Pass，利用已确定的物理寄存器和
 * 精确的地址信息来分析内存访问模式并插入预取指令。
 */
class ARMLoopPrefetchOptimization : public PostRegAllocPass {
public:
    ARMLoopPrefetchOptimization();
    ~ARMLoopPrefetchOptimization() = default;
    
    bool runOnFunction(ARMFunction* func) override;
    std::string getName() const override { return "ARMLoopPrefetchOptimization"; }
    int getMinOptLevel() const override { return 1; }
    int getPriority() const override { return 10; }
    
    // 统计信息和调试支持
    void printStatistics() const;
    void resetStatistics();
    void printDetailedAnalysis(Analysis::LoopInfo* loop) const;
    void printMemoryAccessPattern(const MemoryAccessPattern& pattern) const;

    // 调试控制
    void enableVerboseLogging(bool enable) { verboseLogging = enable; }
    void enableDetailedAnalysis(bool enable) { detailedAnalysis = enable; }

private:
    // 复用现有的控制流分析
    Analysis::ARMControlFlowAnalysis controlFlowAnalyzer;
    std::unique_ptr<Analysis::ARMControlFlowInfo> controlFlowInfo;
    
    // 主要分析和优化方法
    bool analyzeAndOptimizeLoop(Analysis::LoopInfo* loop);
    std::vector<MemoryAccessPattern> analyzeMemoryAccesses(Analysis::LoopInfo* loop);
    bool shouldInsertPrefetch(const MemoryAccessPattern& pattern);
    bool insertPrefetchInstructions(const std::vector<MemoryAccessPattern>& patterns);
    
    // 内存访问模式分析
    bool analyzeMemoryInstruction(ARMInstruction* instr, ARMBasicBlock* block, 
                                 Analysis::LoopInfo* loop, MemoryAccessPattern& pattern);
    MemoryAccessPattern::AccessType classifyAccessType(ARMInstruction* instr);
    bool analyzeStackAccess(ARMInstruction* instr, MemoryAccessPattern& pattern);
    bool analyzeGlobalAccess(ARMInstruction* instr, MemoryAccessPattern& pattern);
    bool analyzeArrayAccess(ARMInstruction* instr, MemoryAccessPattern& pattern);
    
    // 循环变量分析
    bool isLoopVariable(int reg, Analysis::LoopInfo* loop);
    int calculateAccessStride(const MemoryAccessPattern& pattern);
    int analyzeLoopVariableStride(int reg, Analysis::LoopInfo* loop);
    int estimateLoopTripCount(Analysis::LoopInfo* loop) const;
    
    // 预取策略
    ::ARM::Opcode selectPrefetchType(const MemoryAccessPattern& pattern);
    int calculatePrefetchDistance(const MemoryAccessPattern& pattern);
    ARMBasicBlock* findOptimalInsertionBlock(const MemoryAccessPattern& pattern);
    size_t findOptimalInsertionPoint(ARMBasicBlock* block, const MemoryAccessPattern& pattern);
    
    // 预取指令构造
    std::unique_ptr<ARMInstruction> createPrefetchInstruction(
        const MemoryAccessPattern& pattern, int prefetchDistance);
    ARMOperand constructPrefetchAddress(const MemoryAccessPattern& pattern, int prefetchDistance);
    std::string generatePrefetchKey(const MemoryAccessPattern& pattern, int prefetchDistance) const;
    
    // 成本效益分析
    bool isProfitableToPrefetch(const MemoryAccessPattern& pattern);
    double estimatePrefetchBenefit(const MemoryAccessPattern& pattern);
    double estimatePrefetchCost(const MemoryAccessPattern& pattern);
    
    // 统计信息
    struct PrefetchStats {
        // 基础统计
        int functionsAnalyzed = 0;
        int loopsAnalyzed = 0;
        int memoryInstructionsFound = 0;
        int regularAccessPatternsFound = 0;
        int prefetchInstructionsInserted = 0;

        // 预取指令类型统计
        int pldInstructions = 0;
        int pldwInstructions = 0;

        // 访问类型统计
        int stackPrefetches = 0;
        int globalPrefetches = 0;
        int arrayPrefetches = 0;

        // 循环特征统计
        int nestedLoopsAnalyzed = 0;
        int loopVariablesFound = 0;
        int highFrequencyLoops = 0;

        // 决策统计
        int rejectedByStride = 0;
        int rejectedByFrequency = 0;
        int rejectedByCostBenefit = 0;
        int rejectedByTripCount = 0;

        // 性能预期
        double estimatedBenefitTotal = 0.0;
        double estimatedCostTotal = 0.0;
    } stats;

    // 调试控制标志
    bool verboseLogging = false;
    bool detailedAnalysis = false;
    
    // ARM Cortex-A53缓存参数
    static constexpr int CACHE_LINE_SIZE = 64;
    static constexpr int L1_CACHE_SIZE = 32768;
    static constexpr int DEFAULT_PREFETCH_DISTANCE = 1 * CACHE_LINE_SIZE;  // 减少预取距离
    static constexpr int MAX_PREFETCH_DISTANCE = 4 * CACHE_LINE_SIZE;
    static constexpr double MIN_EXECUTION_FREQUENCY = 5.0;  // 提高频率要求
    static constexpr int MIN_LOOP_TRIP_COUNT = 50;  // 提高迭代次数要求
};

} // namespace ARM
} // namespace Target

#endif // ARM_LOOP_PREFETCH_OPTIMIZATION_H
