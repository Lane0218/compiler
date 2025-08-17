/**
 * @file GlobalArrayAccessOptimization.h
 * @brief 全局数组访存优化Pass
 * 
 * 该文件定义了全局数组访存优化Pass，用于优化对全局数组的重复访存。
 * 对于每个全局数组访存，只保留第一次出现的ADRP+ADRPL指令对，
 * 后续相同的访存将复用第一次计算的地址。
 * 
 * 主要功能：
 * - 识别ADRP+ADRPL指令对模式
 * - 检测对同一全局数组的重复访存
 * - 消除冗余的地址计算指令
 * - 复用已计算的全局数组地址
 */

#ifndef MIR_GLOBAL_ARRAY_ACCESS_OPTIMIZATION_H
#define MIR_GLOBAL_ARRAY_ACCESS_OPTIMIZATION_H

#include "MIR.h"
#include "MIROptimizer.h"
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <memory>
#include <string>

namespace MIR {

/**
 * @brief 全局数组访存信息结构
 * 
 * 记录一个全局数组访存的相关信息，包括ADRP和ADRPL指令
 */
struct GlobalArrayAccess {
    std::string globalSymbol;           // 全局符号名称
    MachineInstruction* adrpInst;       // ADRP指令
    MachineInstruction* adrplInst;      // ADRPL指令
    int targetRegister;                 // 目标寄存器ID
    MachineBasicBlock* block;           // 所在基本块

    // 默认构造函数
    GlobalArrayAccess()
        : globalSymbol(""), adrpInst(nullptr), adrplInst(nullptr),
          targetRegister(-1), block(nullptr) {}

    // 带参数的构造函数
    GlobalArrayAccess(const std::string& symbol, MachineInstruction* adrp,
                     MachineInstruction* adrpl, int reg, MachineBasicBlock* bb)
        : globalSymbol(symbol), adrpInst(adrp), adrplInst(adrpl),
          targetRegister(reg), block(bb) {}
};

/**
 * @brief 全局数组访存优化Pass
 *
 * 该Pass用于优化全局数组的访存模式。通过识别ADRP+ADRPL指令对，
 * 检测对同一全局数组的重复访存，并消除冗余的地址计算指令。
 *
 * 优化策略：
 * 1. 扫描函数中的所有ADRP+ADRPL指令对
 * 2. 记录每个全局符号的第一次访存
 * 3. 对于后续相同符号的访存，替换为对第一次结果的复用
 * 4. 删除冗余的ADRP+ADRPL指令对
 */
class GlobalArrayAccessOptimizationPass : public MachineFunctionPass {
private:
    // 统计信息
    int redundantAccessesEliminated = 0;
    int instructionsRemoved = 0;
    int registersReused = 0;
    
    // 每个全局符号的第一次访存记录
    std::unordered_map<std::string, GlobalArrayAccess> firstAccesses;
    
    // 待删除的指令集合
    std::unordered_set<MachineInstruction*> instructionsToDelete;
    
    // 寄存器替换映射 (旧寄存器 -> 新寄存器)
    std::unordered_map<int, int> registerReplacements;

    // entry块中为每个全局符号分配的寄存器
    std::unordered_map<std::string, int> entryBlockRegisters;

public:
    GlobalArrayAccessOptimizationPass() 
        : MachineFunctionPass("GlobalArrayAccessOptimization") {}
    ~GlobalArrayAccessOptimizationPass() = default;

    /**
     * @brief 对MIR函数执行全局数组访存优化
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool runOnFunction(MachineFunction* func) override;
    
    /**
     * @brief 获取统计信息
     */
    int getRedundantAccessesEliminated() const { return redundantAccessesEliminated; }
    int getInstructionsRemoved() const { return instructionsRemoved; }
    int getRegistersReused() const { return registersReused; }
    
    /**
     * @brief 重置统计信息
     */
    void resetStatistics() override;

    /**
     * @brief 打印统计信息
     */
    void printStatistics() const override;

private:
    /**
     * @brief 识别并收集函数中的所有全局数组访存
     * @param func 目标函数
     * @return 收集到的访存列表
     */
    std::vector<GlobalArrayAccess> collectGlobalArrayAccesses(MachineFunction* func);
    
    /**
     * @brief 检查指令是否为ADRP指令
     * @param inst 指令
     * @return 是否为ADRP指令
     */
    bool isAdrpInstruction(const MachineInstruction* inst) const;
    
    /**
     * @brief 检查指令是否为ADRPL指令
     * @param inst 指令
     * @return 是否为ADRPL指令
     */
    bool isAdrplInstruction(const MachineInstruction* inst) const;
    
    /**
     * @brief 查找与ADRP指令配对的ADRPL指令
     * @param adrpInst ADRP指令
     * @param block 所在基本块
     * @return 配对的ADRPL指令，如果没找到返回nullptr
     */
    MachineInstruction* findMatchingAdrpl(MachineInstruction* adrpInst, 
                                         MachineBasicBlock* block);
    
    /**
     * @brief 获取指令中的全局符号名称
     * @param inst 指令
     * @return 全局符号名称，如果不是全局符号返回空字符串
     */
    std::string getGlobalSymbol(const MachineInstruction* inst) const;
    
    /**
     * @brief 获取指令的目标寄存器ID
     * @param inst 指令
     * @return 目标寄存器ID，如果没有返回-1
     */
    int getTargetRegister(const MachineInstruction* inst) const;
    
    /**
     * @brief 处理冗余的全局数组访存
     * @param accesses 所有访存列表
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool processRedundantAccesses(const std::vector<GlobalArrayAccess>& accesses,
                                 MachineFunction* func);

    /**
     * @brief 简化的优化策略：在entry块插入全局变量访存，删除其他所有访存
     * @param accesses 所有访存列表
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool optimizeWithEntryBlockInsertion(const std::vector<GlobalArrayAccess>& accesses,
                                        MachineFunction* func);

    /**
     * @brief 在entry块开头为全局符号插入ADRP+ADRPL指令
     * @param entryBlock entry基本块
     * @param symbolToRegister 全局符号到寄存器的映射
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool insertGlobalAccessesInEntryBlock(MachineBasicBlock* entryBlock,
                                         const std::unordered_map<std::string, int>& symbolToRegister,
                                         MachineFunction* func);
    
    /**
     * @brief 替换函数中使用旧寄存器的地方为新寄存器
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool replaceRegisterUsages(MachineFunction* func);
    
    /**
     * @brief 删除标记为删除的指令
     * @param func 目标函数
     * @return 是否进行了修改
     */
    bool removeMarkedInstructions(MachineFunction* func);
    
    /**
     * @brief 检查两个全局符号是否相同
     * @param symbol1 第一个符号
     * @param symbol2 第二个符号
     * @return 是否相同
     */
    bool isSameGlobalSymbol(const std::string& symbol1, const std::string& symbol2) const;

    /**
     * @brief 检查是否可以安全地优化访存
     * @param currentAccess 当前访存
     * @param firstAccess 第一次访存
     * @param func 目标函数
     * @return 是否可以安全优化
     */
    bool canOptimizeAccess(const GlobalArrayAccess& currentAccess,
                          const GlobalArrayAccess& firstAccess,
                          MachineFunction* func) const;

    /**
     * @brief 检查从入口点到目标指令的所有路径是否都包含指定的全局符号访存
     * @param targetBlock 目标基本块
     * @param targetInst 目标指令
     * @param globalSymbol 全局符号名称
     * @param func 目标函数
     * @return 是否所有路径都包含该符号的访存
     */
    bool allPathsContainAccess(MachineBasicBlock* targetBlock,
                              MachineInstruction* targetInst,
                              const std::string& globalSymbol,
                              MachineFunction* func) const;

    /**
     * @brief 在基本块中查找指定全局符号的ADRP指令
     * @param block 基本块
     * @param globalSymbol 全局符号名称
     * @param beforeInst 在此指令之前查找（可选）
     * @return 找到的ADRP指令，如果没找到返回nullptr
     */
    MachineInstruction* findAdrpInBlock(MachineBasicBlock* block,
                                       const std::string& globalSymbol,
                                       MachineInstruction* beforeInst = nullptr) const;

    /**
     * @brief 深度优先搜索检查所有路径是否都包含指定符号的访存
     * @param currentBlock 当前基本块
     * @param targetBlock 目标基本块
     * @param globalSymbol 全局符号名称
     * @param visited 已访问的基本块集合
     * @return 是否所有路径都包含该符号的访存
     */
    bool dfsCheckAllPaths(MachineBasicBlock* currentBlock,
                         MachineBasicBlock* targetBlock,
                         const std::string& globalSymbol,
                         std::unordered_set<MachineBasicBlock*>& visited) const;

    /**
     * @brief 获取基本块的后继基本块列表
     * @param block 基本块
     * @return 后继基本块列表
     */
    std::vector<MachineBasicBlock*> getSuccessors(MachineBasicBlock* block) const;

    /**
     * @brief 清理内部状态，为下一个函数做准备
     */
    void cleanup();
};

} // namespace MIR

#endif // MIR_GLOBAL_ARRAY_ACCESS_OPTIMIZATION_H
