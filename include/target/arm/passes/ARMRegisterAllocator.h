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
     * @brief 执行控制流分析
     * 
     * @param func ARM函数
     * @return 控制流分析结果
     */
    std::unique_ptr<Analysis::ARMControlFlowInfo> performControlFlowAnalysis(ARMFunction* func);
    
    /**
     * @brief 执行活跃性分析
     * 
     * @param func ARM函数
     * @param cfInfo 控制流分析结果
     * @return 活跃性分析结果
     */
    std::unique_ptr<Analysis::ARMLivenessInfo> performLivenessAnalysis(
        ARMFunction* func, const Analysis::ARMControlFlowInfo& cfInfo);
    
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
     * @brief 执行fallback寄存器分配
     *
     * 当正常的图着色算法失败时，使用简单的策略为所有未分配的虚拟寄存器分配物理寄存器
     *
     * @param func ARM函数
     * @return true 分配成功，false 分配失败
     */
    bool performFallbackAllocation(ARMFunction* func);

    /**
     * @brief 收集所有虚拟寄存器（包括临时寄存器）
     *
     * 通过扫描所有指令来收集虚拟寄存器，确保包含指令选择阶段创建的临时寄存器
     *
     * @param func ARM函数
     * @return 所有虚拟寄存器的集合
     */
    std::set<int> collectAllVirtualRegisters(ARMFunction* func);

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

    /**
     * @brief 获取虚拟寄存器的类型
     *
     * @param vreg 虚拟寄存器ID
     * @return 寄存器类型
     */
    MIR::VRegType getVRegType(int vreg) const;

    /**
     * @brief 判断指令是否为浮点指令
     *
     * @param instrType ARM指令类型
     * @return true 如果是浮点指令，否则为false
     */
    bool isFPInstruction(ARMInstrType instrType) const;

    /**
     * @brief 判断指令是否为类型转换指令
     *
     * @param instrType ARM指令类型
     * @return true 如果是类型转换指令，否则为false
     */
    bool isTypeConversionInstruction(ARMInstrType instrType) const;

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
     * @brief 为phi指令的目标寄存器之间添加干涉边
     * @param func ARM函数
     */
    void addPhiInterferences(ARMFunction* func);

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
     * @brief 添加临时寄存器的干涉边
     *
     * 为指令选择阶段创建的临时寄存器添加适当的干涉边
     *
     * @param func ARM函数
     * @param livenessInfo 活跃性分析结果
     */
    void addTemporaryRegisterInterferences(ARMFunction* func,
                                         const Analysis::ARMLivenessInfo& livenessInfo);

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
     * @brief 将寄存器集合转换为字符串（用于调试）
     *
     * @param regSet 寄存器集合
     * @return 字符串表示
     */
    std::string setToString(const std::set<int>& regSet);

    /**
     * @brief 添加循环相关的干涉边
     *
     * 对循环变量进行特殊处理
     *
     * @param cfInfo 控制流分析结果
     * @param livenessInfo 活跃性分析结果
     */
    void addLoopInterferences(const Analysis::ARMControlFlowInfo& cfInfo,
                            const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 添加函数参数的特殊干涉边
     *
     * 确保函数参数与其生命周期内定义的所有变量都有干涉边，
     * 防止寄存器分配冲突
     *
     * @param func ARM函数
     * @param livenessInfo 活跃性分析结果
     */
    void addFunctionParameterInterferences(ARMFunction* func,
                                         const Analysis::ARMLivenessInfo& livenessInfo);
    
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
     * @return true 着色成功，false 需要溢出
     */
    bool colorGraph(const std::set<int>& virtualRegs);

    /**
     * @brief 浮点寄存器图着色算法
     *
     * @param fpVirtualRegs 需要分配的浮点虚拟寄存器集合
     * @return true 着色成功，false 需要溢出
     */
    bool colorFPGraph(const std::set<int>& fpVirtualRegs);
    
    /**
     * @brief 简化阶段：移除度数小于K的节点
     * 
     * @param virtualRegs 虚拟寄存器集合
     * @param simplifyStack 简化栈(输出)
     * @return 剩余的高度数节点
     */
    std::set<int> simplify(const std::set<int>& virtualRegs, std::stack<int>& simplifyStack);
    
    /**
     * @brief 选择阶段：为节点分配颜色
     * 
     * @param simplifyStack 简化栈
     * @param spillCandidates 溢出候选节点
     * @return true 着色成功，false 有节点无法着色
     */
    bool select(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates);
    
    /**
     * @brief 获取节点的度数
     * 
     * @param vreg 虚拟寄存器
     * @return 度数
     */
    int getDegree(int vreg) const;
    
    /**
     * @brief 获取节点的邻居中已着色的颜色集合
     *
     * @param vreg 虚拟寄存器
     * @return 已使用的颜色集合
     */
    std::set<::ARM::Register> getUsedColors(int vreg) const;

    /**
     * @brief 获取与指定虚拟寄存器冲突的已使用颜色索引
     *
     * @param vreg 虚拟寄存器
     * @return 已使用的颜色索引集合
     */
    std::set<int> getUsedColorIndices(int vreg) const;

    /**
     * @brief 获取浮点寄存器节点的邻居中已着色的颜色集合
     *
     * @param vreg 浮点虚拟寄存器
     * @return 已使用的浮点颜色集合
     */
    std::set<::ARM::Register> getUsedFPColors(int vreg) const;

    /**
     * @brief 获取与指定浮点虚拟寄存器冲突的已使用颜色索引
     *
     * @param vreg 浮点虚拟寄存器
     * @return 已使用的浮点颜色索引集合
     */
    std::set<int> getUsedFPColorIndices(int vreg) const;

    /**
     * @brief 浮点寄存器图简化阶段
     *
     * @param fpVirtualRegs 浮点虚拟寄存器集合
     * @param simplifyStack 简化栈
     * @return 溢出候选集合
     */
    std::set<int> simplifyFP(const std::set<int>& fpVirtualRegs, std::stack<int>& simplifyStack);

    /**
     * @brief 浮点寄存器图选择阶段
     *
     * @param simplifyStack 简化栈
     * @param spillCandidates 溢出候选集合
     * @return true 选择成功，false 需要溢出
     */
    bool selectFP(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates);

    /**
     * @brief 检查浮点虚拟寄存器是否跨函数调用存活
     *
     * @param vreg 浮点虚拟寄存器
     * @return true 如果跨函数调用存活
     */
    bool isCrossCallLiveFP(int vreg) const;

    // ===== 溢出处理 =====
    
    /**
     * @brief 处理单个寄存器溢出
     *
     * @param func ARM函数
     * @param spilledVReg 需要溢出的虚拟寄存器
     */
    void handleSpill(ARMFunction* func, int spilledVReg);

    /**
     * @brief 为溢出寄存器插入load/store指令
     *
     * @param func ARM函数
     * @param vreg 溢出的虚拟寄存器
     * @param stackOffset 栈偏移量
     */
    void insertSpillInstructions(ARMFunction* func, int vreg, int stackOffset);

    /**
     * @brief 分析指令的def/use信息
     *
     * @param inst ARM指令
     * @param defs 定义的寄存器及其操作数索引
     * @param uses 使用的寄存器及其操作数索引
     */
    void analyzeDefUse(ARMInstruction* inst, std::map<int,int>& defs, std::map<int,int>& uses);
    
    /**
     * @brief 选择溢出候选
     * 
     * @param candidates 候选集合
     * @return 选择的溢出寄存器
     */
    int selectSpillCandidate(const std::set<int>& candidates);
    
    // ===== 寄存器池管理 =====
    
    /**
     * @brief 初始化可用寄存器
     */
    void initializeAvailableRegisters();
    
    /**
     * @brief 获取可用颜色数量
     *
     * @return 颜色数量
     */
    int getNumColors() const;

    /**
     * @brief 获取可用浮点颜色数量
     *
     * @return 浮点颜色数量
     */
    int getNumFPColors() const;
    
    // ===== 代码重写 =====
    
    /**
     * @brief 重写函数中的虚拟寄存器
     * 
     * @param func ARM函数
     */
    void rewriteFunction(ARMFunction* func);
    
    /**
     * @brief 重写指令中的虚拟寄存器
     *
     * @param inst ARM指令
     */
    void rewriteInstruction(ARMInstruction* inst);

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

    /**
     * @brief 为跨函数调用存活的caller-saved寄存器插入保存/恢复代码
     *
     * @param func ARM函数
     */
    void insertCallerSavedPreservationCode(ARMFunction* func);

    /**
     * @brief 判断是否为已知的库函数，这些函数不需要完整的寄存器保护
     *
     * @param functionName 函数名
     * @return 如果是已知库函数返回true
     */
    bool isKnownLibraryFunction(const std::string& functionName) const;
    
    // ===== 数据成员 =====

    // 当前处理的函数
    ARMFunction* currentFunc;

    // 分析器
    std::unique_ptr<Analysis::ARMControlFlowAnalysis> cfAnalyzer;
    std::unique_ptr<Analysis::ARMLivenessAnalysis> livenessAnalyzer;
    
    // 干涉图：虚拟寄存器 -> 冲突的虚拟寄存器集合
    std::map<int, std::set<int>> interferenceGraph;
    std::map<int, std::set<int>> fpInterferenceGraph; // 浮点寄存器干涉图

    // 着色结果：虚拟寄存器 -> 物理寄存器
    std::map<int, ::ARM::Register> colorMapping;
    std::map<int, ::ARM::Register> fpColorMapping; // 浮点寄存器着色结果

    // 可用物理寄存器
    std::vector<::ARM::Register> availableGPRegisters;
    std::vector<::ARM::Register> availableFPRegisters; // 可用浮点寄存器
    
    // 溢出相关
    std::set<int> spilledVRegs;
    std::set<int> spilledFPVRegs; // 溢出的浮点寄存器
    int spillSlotOffset;

    // 跨函数调用存活的虚拟寄存器集合
    std::set<int> crossCallLiveVRegs;
    std::set<int> crossCallLiveFPVRegs; // 跨函数调用存活的浮点虚拟寄存器

    // 虚拟寄存器类型映射
    std::map<int, MIR::VRegType> vregTypeMap;

    // Move指令信息（用于寄存器合并优化）
    struct MoveInstruction {
        int src;  // 源寄存器
        int dst;  // 目标寄存器
        ARMInstruction* inst; // 指令指针
    };
    std::vector<MoveInstruction> moveInstructions;

    // 统计信息
    int totalVirtualRegs;
    int totalFPVirtualRegs;
    int successfullyAllocated;
    int successfullyAllocatedFP;
    int spilledRegs;
    int spilledFPRegs;
};

} // namespace ARM
} // namespace Target

#endif // ARM_REGISTER_ALLOCATOR_H
