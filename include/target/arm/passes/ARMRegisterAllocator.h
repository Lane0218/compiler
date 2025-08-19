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

    // *** 新增：预着色相关函数声明 ***

    /**
     * @brief 预着色函数参数
     *
     * 基于MIR函数的参数信息，将参数虚拟寄存器预着色到对应的传参物理寄存器
     *
     * @param func ARM函数
     */
    void precolorFunctionArguments(ARMFunction* func);

    /**
     * @brief 预着色返回值虚拟寄存器
     *
     * 将函数自身返回值虚拟寄存器预着色到对应的返回值物理寄存器（X0/V0）
     *
     * @param func ARM函数
     */
    void precolorReturnValues(ARMFunction* func);

    /**
     * @brief 预着色函数调用返回值虚拟寄存器
     *
     * 将函数调用返回值虚拟寄存器根据被调用函数的返回类型预着色到对应的返回值物理寄存器（X0/V0）
     *
     * @param func ARM函数
     */
    void precolorCallReturnValues(ARMFunction* func);

    /**
     * @brief 预着色函数调用参数传递虚拟寄存器
     *
     * 将函数调用参数传递虚拟寄存器预着色到对应的参数物理寄存器（X0-X7/V0-V7）
     *
     * @param func ARM函数
     */
    void precolorCallArguments(ARMFunction* func);

    /**
     * @brief 添加虚拟寄存器与物理寄存器的冲突
     *
     * @param vreg 虚拟寄存器ID
     * @param physReg 物理寄存器ID
     */
    void addPhysicalRegisterConflict(int vreg, int physReg);

    /**
     * @brief 获取物理寄存器在可分配寄存器列表中的颜色索引
     *
     * @param physReg 物理寄存器ID
     * @param isFloatReg 是否为浮点寄存器
     * @return 颜色索引，如果不在列表中返回-1
     */
    int getColorIndexForPhysicalRegister(int physReg, bool isFloatReg) const;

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
     * @brief 添加w/x寄存器别名冲突检测
     *
     * @param defs 定义的寄存器集合
     * @param uses 使用的寄存器集合
     * @param liveIn 指令前活跃的寄存器
     * @param liveOut 指令后活跃的寄存器
     */
    void addRegisterAliasInterferences(const std::set<int>& defs, const std::set<int>& uses,
                                     const std::set<int>& liveIn, const std::set<int>& liveOut);

    /**
     * @brief 检查寄存器是否会被用作内存地址
     *
     * @param vreg 虚拟寄存器ID
     * @param currentBlock 当前基本块
     * @return true 如果寄存器被用作地址
     */
    bool isRegisterUsedAsAddress(int vreg, ARMBasicBlock* currentBlock);

    /**
     * @brief 检查两个寄存器是否存在w/x别名冲突
     *
     * @param reg1 第一个寄存器ID
     * @param type1 第一个寄存器类型
     * @param reg2 第二个寄存器ID
     * @param type2 第二个寄存器类型
     * @return true 如果存在别名冲突
     */
    bool hasRegisterAliasConflict(int reg1, Target::ARM::ARMRegType type1,
                                int reg2, Target::ARM::ARMRegType type2);

    /**
     * @brief 获取寄存器类型的字符串表示
     *
     * @param type 寄存器类型
     * @return 类型字符串
     */
    std::string getRegTypeString(Target::ARM::ARMRegType type);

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

    // *** 溢出候选选择优化相关数据结构 ***
    struct SpillCandidate {
        int vreg;
        double useFrequency;     // 使用频率
        int lifetimeLength;      // 生命周期长度
        double spillCost;        // 溢出成本
        int interfereDegree;     // 干涉度数

        double calculateScore() const {
            // 综合评分：越小越适合溢出
            return spillCost / (lifetimeLength + 1.0);
        }
    };

    /**
     * @brief 处理单个寄存器溢出
     *
     * @param func ARM函数
     * @param spilledVReg 需要溢出的虚拟寄存器
     */
    void handleSpill(ARMFunction* func, int spilledVReg);

    /**
     * @brief 为指定的溢出寄存器插入load/store指令
     *
     * 遍历函数中的所有指令，为指定溢出寄存器的使用和定义插入相应的load/store指令。
     * 使用物理寄存器处理溢出，不创建临时虚拟寄存器。
     *
     * @param func ARM函数
     * @param spilledVRegs 需要插入load/store指令的所有溢出寄存器集合
     */
    void insertSpillInstructions(ARMFunction* func, const std::set<int>& spilledVRegs);

    // *** 新增：溢出候选选择优化相关方法 ***

    /**
     * @brief 统计虚拟寄存器的使用和定义频率
     * @param func ARM函数
     */
    void collectVRegUsageStatistics(ARMFunction* func);

    /**
     * @brief 计算虚拟寄存器的使用频率
     * @param vreg 虚拟寄存器ID
     * @return 使用频率
     */
    double calculateUseFrequency(int vreg) const;

    /**
     * @brief 计算虚拟寄存器的生命周期长度
     * @param vreg 虚拟寄存器ID
     * @param func ARM函数
     * @return 生命周期长度（指令数）
     */
    int calculateLifetimeLength(int vreg, ARMFunction* func) const;

    /**
     * @brief 计算虚拟寄存器的溢出成本
     * @param vreg 虚拟寄存器ID
     * @return 溢出成本
     */
    double calculateSpillCost(int vreg) const;

    /**
     * @brief 智能选择溢出候选
     * @param remaining 剩余的高度数节点
     * @param isFloatReg 是否为浮点寄存器
     * @return 按优先级排序的溢出候选列表
     */
    std::vector<SpillCandidate> selectBestSpillCandidates(const std::set<int>& remaining, bool isFloatReg) const;




    

    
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

    // 溢出临时寄存器ID
    std::vector<int> spillTempGPRegisters; // 溢出临时整数寄存器 (X19,X20,X21)
    std::vector<int> spillTempFPRegisters; // 溢出临时浮点寄存器 (V16,V17,V18)

    // 溢出相关
    std::set<int> spilledVRegs;
    std::set<int> spilledFPVRegs; // 溢出的浮点寄存器
    int spillSlotOffset;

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

    // *** 新增：预着色相关成员变量 ***
    std::set<int> precoloredVRegs;                              // 预着色的虚拟寄存器集合
    std::unordered_map<int, int> argumentVRegMapping;           // 参数虚拟寄存器到物理寄存器的映射
    std::unordered_map<int, std::set<int>> physicalRegConflicts; // 虚拟寄存器与物理寄存器的冲突关系

    // *** 新增：溢出候选选择优化相关成员变量 ***
    std::unordered_map<int, int> vregUseCount;    // 虚拟寄存器使用次数统计
    std::unordered_map<int, int> vregDefCount;    // 虚拟寄存器定义次数统计

};

} // namespace ARM
} // namespace Target

#endif // ARM_REGISTER_ALLOCATOR_H
