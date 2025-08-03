/**
 * @file ARMRegisterAllocator.h
 * @brief 重构后的ARM寄存器分配器
 * 
 * 基于标准控制流分析和活跃性分析的图着色寄存器分配器
 */

#ifndef ARM_REGISTER_ALLOCATOR_H
#define ARM_REGISTER_ALLOCATOR_H

#include "passes/analysis/ARMAnalysisInfo.h"
#include "passes/analysis/ARMControlFlowAnalysis.h"
#include "passes/analysis/ARMLivenessAnalysis.h"
#include "ARM.h"
#include "ARMRegisterInfo.h"
#include "ARMInstructionSet.h"
#include <memory>
#include <map>
#include <set>
#include <vector>
#include <stack>
#include <unordered_map>

namespace Target {
namespace ARM {

class ARMFunction;
class ARMBasicBlock;
class ARMInstruction;

// 使用ARM命名空间中的类型
using ARMInstrType = ::ARM::Opcode;

/**
 * @brief 重构后的ARM寄存器分配器
 * 
 * 使用标准的控制流分析和活跃性分析，基于图着色算法进行寄存器分配
 */
class ARMRegisterAllocator {
public:
    ARMRegisterAllocator();
    ~ARMRegisterAllocator() = default;
    
    /**
     * @brief 对ARM函数进行寄存器分配
     * 
     * @param func ARM函数
     * @return true 分配成功，false 分配失败
     */
    bool runOnFunction(ARMFunction* func);
    
private:
    // ===== 主要流程 =====
    

    
    /**
     * @brief 执行寄存器分配
     *
     * @param func ARM函数
     * @param livenessInfo 活跃性分析结果
     * @param cfInfo 控制流分析结果
     * @return true 分配成功，false 需要溢出处理
     */
    bool performRegisterAllocation(ARMFunction* func,
                                 const Analysis::ARMLivenessInfo& livenessInfo,
                                 const Analysis::ARMControlFlowInfo& cfInfo);



    /**
     * @brief 收集所有虚拟寄存器并建立类型映射
     *
     * 通过扫描所有指令来收集虚拟寄存器，同时建立虚拟寄存器到类型的映射
     *
     * @param func ARM函数
     * @param intVRegs 输出参数：整数虚拟寄存器集合
     * @param fpVRegs 输出参数：浮点虚拟寄存器集合
     */
    void collectVirtualRegistersWithTypes(ARMFunction* func,
                                        std::set<int>& intVRegs,
                                        std::set<int>& fpVRegs);



    // ===== 干涉图构建 =====
    
    /**
     * @brief 构建干涉图
     * 
     * @param func ARM函数
     * @param livenessInfo 活跃性分析结果
     * @param cfInfo 控制流分析结果
     */
    void buildInterferenceGraph(ARMFunction* func,
                               const Analysis::ARMLivenessInfo& livenessInfo,
                               const Analysis::ARMControlFlowInfo& cfInfo);

    /**
     * @brief 添加标准干涉边
     *
     * 基于活跃性分析结果添加干涉边
     *
     * @param block 基本块
     * @param blockInfo 基本块活跃性信息
     */
    void addStandardInterferences(ARMBasicBlock* block,
                                const Analysis::BlockLivenessInfo& blockInfo);

    /**
     * @brief 标记跨函数调用存活的虚拟寄存器
     *
     * 在函数调用指令处标记那些在调用前后都活跃的虚拟寄存器，
     * 这些寄存器应该优先分配给callee-saved寄存器
     *
     * @param callInst 函数调用指令
     * @param liveVRegs 在函数调用时活跃的虚拟寄存器集合
     */
    void markCrossCallLiveRegisters(ARMInstruction* callInst,
                                   const std::set<int>& liveVRegs);

    /**
     * @brief 处理函数调用指令的活跃变量（使用预计算的结果）
     *
     * @param block 基本块
     * @param crossCallLiveVRegs 跨函数调用存活的虚拟寄存器集合
     */
    void handleCallInstructions(ARMBasicBlock* block, const std::set<int>& crossCallLiveVRegs);

    /**
     * @brief 为单条指令添加干涉边
     *
     * @param instrIndex 指令索引
     * @param defs 指令定义的寄存器集合
     * @param liveIn 指令执行前的活跃变量集合
     * @param liveOut 指令执行后的活跃变量集合
     */
    void addInterferenceEdges(int instrIndex, const std::set<int>& defs,
                            const std::set<int>& liveIn, const std::set<int>& liveOut);

    /**
     * @brief 检查虚拟寄存器是否跨函数调用存活
     *
     * @param vreg 虚拟寄存器编号
     * @return true 如果该寄存器跨函数调用存活，false 否则
     */
    bool isCrossCallLive(int vreg) const;

    /**
     * @brief 添加caller-saved寄存器的预着色干扰
     *
     * 在函数调用点，所有caller-saved寄存器与活跃的虚拟寄存器产生干扰，
     * 确保虚拟寄存器不会被分配到这些会被函数调用破坏的物理寄存器上
     *
     * @param liveVRegs 在函数调用时活跃的虚拟寄存器集合
     */
    void addCallerSavedInterferences(const std::set<int>& liveVRegs);

    /**
     * @brief 收集使用的callee-saved寄存器信息
     *
     * 在寄存器分配完成后，遍历colorMapping，识别哪些callee-saved寄存器被使用了，
     * 并将信息存储到ARMFunction中，供汇编生成器使用
     *
     * @param func ARM函数
     */
    void collectUsedCalleeSavedRegisters(ARMFunction* func);

    /**
     * @brief 收集使用的caller-saved寄存器信息
     *
     * 在寄存器分配完成后，遍历colorMapping，识别哪些caller-saved寄存器被使用了，
     * 并将信息存储到ARMFunction中，供汇编生成器使用
     *
     * @param func ARM函数
     */
    void collectUsedCallerSavedRegisters(ARMFunction* func);

    /**
     * @brief 增量更新虚拟寄存器集合
     *
     * 将新创建的溢出临时寄存器添加到相应的类型集合中，避免每轮重新扫描所有指令
     *
     * @param intVRegs 整数虚拟寄存器集合（输入输出）
     * @param fpVRegs 浮点虚拟寄存器集合（输入输出）
     */
    void updateVirtualRegisterSets(std::set<int>& intVRegs, std::set<int>& fpVRegs);




    
    /**
     * @brief 添加干涉边
     * 
     * @param vreg1 虚拟寄存器1
     * @param vreg2 虚拟寄存器2
     */
    void addInterference(int vreg1, int vreg2);
    
    // ===== 图着色算法 =====
    
    /**
     * @brief 图着色主算法
     *
     * @param virtualRegs 需要分配的虚拟寄存器集合
     * @param isFloatReg 是否为浮点寄存器
     * @return true 着色成功，false 需要溢出
     */
    bool colorGraph(const std::set<int>& virtualRegs, bool isFloatReg = false);
    
    /**
     * @brief 简化阶段：移除度数小于K的节点
     *
     * @param virtualRegs 虚拟寄存器集合
     * @param simplifyStack 简化栈(输出)
     * @param isFloatReg 是否为浮点寄存器
     * @return 剩余的高度数节点
     */
    std::set<int> simplify(const std::set<int>& virtualRegs, std::stack<int>& simplifyStack, bool isFloatReg = false);
    
    /**
     * @brief 选择阶段：为节点分配颜色
     *
     * @param simplifyStack 简化栈
     * @param spillCandidates 溢出候选节点
     * @param isFloatReg 是否为浮点寄存器
     * @return true 着色成功，false 有节点无法着色
     */
    bool select(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates, bool isFloatReg = false);
    
    /**
     * @brief 获取与指定虚拟寄存器冲突的已使用颜色索引
     *
     * @param vreg 虚拟寄存器
     * @param isFloatReg 是否为浮点寄存器
     * @return 已使用的颜色索引集合
     */
    std::set<int> getUsedColorIndices(int vreg, bool isFloatReg = false) const;





    // ===== 辅助函数 =====

    /**
     * @brief 计算虚拟寄存器在干涉图中的度数
     *
     * @param vreg 虚拟寄存器
     * @param remaining 剩余节点集合
     * @param isFloatReg 是否为浮点寄存器
     * @return 度数
     */
    int calculateDegree(int vreg, const std::set<int>& remaining, bool isFloatReg) const;

    /**
     * @brief 为虚拟寄存器分配颜色
     *
     * @param vreg 虚拟寄存器
     * @param isFloatReg 是否为浮点寄存器
     * @return 分配的颜色索引，-1表示分配失败
     */
    int assignColor(int vreg, bool isFloatReg);

    // isCrossCallLiveFP 已删除，合并到 isCrossCallLive() 中

    // ===== 溢出处理 =====
    
    /**
     * @brief 处理单个寄存器溢出
     *
     * @param func ARM函数
     * @param spilledVReg 需要溢出的虚拟寄存器
     */
    void handleSpill(ARMFunction* func, int spilledVReg);




    

    
    // ===== 寄存器池管理 =====
    

    
    // ===== 代码重写 =====
    
    /**
     * @brief 重写函数中的虚拟寄存器
     * 
     * @param func ARM函数
     */
    void rewriteFunction(ARMFunction* func);
    


    /**
     * @brief 检查指令是否设置条件标志位
     *
     * @param inst ARM指令
     * @return 如果指令设置条件标志位则返回true
     */
    bool setsConditionFlags(ARMInstruction* inst);

    /**
     * @brief 检查指令是否使用条件标志位
     *
     * @param inst ARM指令
     * @return 如果指令使用条件标志位则返回true
     */
    bool usesConditionFlags(ARMInstruction* inst);

    /**
     * @brief 检查指令是否可能破坏条件标志位
     *
     * @param inst ARM指令
     * @return 如果指令可能破坏条件标志位则返回true
     */
    bool mayCorruptConditionFlags(ARMInstruction* inst);

    /**
     * @brief 处理函数中的溢出寄存器
     *
     * @param func ARM函数
     */
    void handleSpilledRegistersInFunction(ARMFunction* func);


    
    // ===== 数据成员 =====

    // 当前处理的函数
    ARMFunction* currentFunc;

    // 分析器
    std::unique_ptr<Analysis::ARMControlFlowAnalysis> cfAnalyzer;
    std::unique_ptr<Analysis::ARMLivenessAnalysis> livenessAnalyzer;
    
    // 干涉图：虚拟寄存器 -> 冲突的虚拟寄存器集合
    std::map<int, std::set<int>> interferenceGraph;
    std::map<int, std::set<int>> fpInterferenceGraph; // 浮点寄存器干涉图

    // 着色结果：虚拟寄存器 -> 物理寄存器ID
    std::map<int, int> colorMapping;
    std::map<int, int> fpColorMapping; // 浮点寄存器着色结果

    // 可用物理寄存器ID
    std::vector<int> availableGPRegisters;
    std::vector<int> availableFPRegisters; // 可用浮点寄存器
    
    // 溢出相关
    std::set<int> spilledVRegs;
    std::set<int> spilledFPVRegs; // 溢出的浮点寄存器
    int spillSlotOffset;

    // 溢出临时寄存器管理
    std::set<int> newlyCreatedSpillRegs; // 本轮新创建的溢出临时寄存器

    // 寄存器集合缓存（用于增量更新）
    std::set<int> cachedIntVRegs;  // 缓存的整数虚拟寄存器集合
    std::set<int> cachedFpVRegs;   // 缓存的浮点虚拟寄存器集合
    bool isFirstAllocation;        // 是否是第一次分配

    // 跨函数调用存活的虚拟寄存器集合
    std::set<int> crossCallLiveVRegs;
    std::set<int> crossCallLiveFPVRegs; // 跨函数调用存活的浮点虚拟寄存器

    // Move指令信息（用于寄存器合并优化）
    struct MoveInstruction {
        int src;  // 源寄存器
        int dst;  // 目标寄存器
        ARMInstruction* inst; // 指令指针
    };
    std::vector<MoveInstruction> moveInstructions;

    // 大偏移量处理辅助函数
    /**
     * @brief 处理大偏移量的内存访问
     * @param stackOffset 栈偏移量
     * @param baseReg 基址寄存器（通常是29，即x29/fp）
     * @param newInstructions 新指令列表
     * @param func ARM函数对象
     * @return 返回用于内存访问的ARMOperand（可能是原始偏移量或新的基址寄存器）
     */
    ARMOperand handleLargeOffset(int stackOffset, int baseReg,
                                std::vector<std::unique_ptr<ARMInstruction>>& newInstructions,
                                ARMFunction* func);

};

} // namespace ARM
} // namespace Target

#endif // ARM_REGISTER_ALLOCATOR_H
