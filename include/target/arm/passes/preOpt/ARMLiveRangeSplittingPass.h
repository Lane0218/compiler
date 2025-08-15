#pragma once

#include "target/arm/passes/ARMPassNew.h"
#include "target/arm/passes/analysis/ARMLivenessAnalysis.h"
#include "target/arm/ARM.h"
#include <vector>
#include <map>
#include <set>

namespace Target {
namespace ARM {

/**
 * @brief ARM活跃区间分裂优化遍
 * 
 * 这个优化遍在指令选择后、寄存器分配前执行，通过将长活跃区间分裂成短片段
 * 来减少寄存器压力，提高寄存器分配的成功率。
 * 
 * 主要功能：
 * 1. 分析活跃变量信息，识别长活跃区间的寄存器
 * 2. 基于启发式规则选择分裂点
 * 3. 在分裂点插入移动指令，将活跃区间分割成短片段
 * 4. 重命名分裂点后的寄存器使用
 */
class ARMLiveRangeSplittingPass : public PreRegAllocPass {
public:
    /**
     * @brief 构造函数
     */
    ARMLiveRangeSplittingPass() = default;

    /**
     * @brief 析构函数
     */
    ~ARMLiveRangeSplittingPass() = default;

    /**
     * @brief 执行活跃区间分裂优化
     *
     * @param func ARM函数
     * @return true 如果函数被修改
     */
    bool runOnFunction(ARMFunction* func) override;

    /**
     * @brief 获取优化遍名称
     *
     * @return 优化遍名称
     */
    std::string getName() const override {
        return "ARMLiveRangeSplittingPass";
    }

    /**
     * @brief 获取最小优化级别
     *
     * @return 最小优化级别
     */
    int getMinOptLevel() const override { return 1; }

    /**
     * @brief 获取优化遍优先级
     *
     * @return 优先级
     */
    int getPriority() const override { return 15; }

private:
    // ===== 分析阶段 =====

    /**
     * @brief 进行活跃变量分析
     * 
     * @param func ARM函数
     * @return 活跃变量分析结果
     */
    Analysis::ARMLivenessInfo analyzeLiveness(ARMFunction* func);

    /**
     * @brief 识别需要分裂的长活跃区间寄存器
     *
     * @param func ARM函数
     * @param livenessInfo 活跃变量分析结果
     * @return 候选分裂寄存器列表
     */
    std::vector<int> findLongLiveIntervals(ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 计算寄存器的活跃区间长度
     *
     * @param func ARM函数
     * @param vreg 虚拟寄存器ID
     * @param livenessInfo 活跃变量分析结果
     * @return 活跃区间长度（指令数）
     */
    int getLiveIntervalLength(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 计算寄存器跨越的基本块数量
     *
     * @param func ARM函数
     * @param vreg 虚拟寄存器ID
     * @param livenessInfo 活跃变量分析结果
     * @return 跨越的基本块数量
     */
    int getSpannedBlockCount(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo);

    // ===== 分裂决策 =====

    /**
     * @brief 判断是否应该分裂寄存器
     *
     * @param func ARM函数
     * @param vreg 虚拟寄存器ID
     * @param livenessInfo 活跃变量分析结果
     * @return true 如果应该分裂
     */
    bool shouldSplitRegister(ARMFunction* func, int vreg, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 选择分裂点位置
     * 
     * @param vreg 虚拟寄存器ID
     * @param func ARM函数
     * @param livenessInfo 活跃变量分析结果
     * @return 分裂点的全局指令索引列表
     */
    std::vector<int> selectSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 检查分裂点是否安全
     * 
     * @param func ARM函数
     * @param instrIndex 全局指令索引
     * @return true 如果分裂点安全
     */
    bool isSafeSplitPoint(ARMFunction* func, int instrIndex);

    // ===== 分裂执行 =====

    /**
     * @brief 执行寄存器分裂
     * 
     * @param func ARM函数
     * @param vreg 要分裂的虚拟寄存器ID
     * @param splitPoints 分裂点的全局指令索引列表
     */
    void performSplit(ARMFunction* func, int vreg, const std::vector<int>& splitPoints);

    /**
     * @brief 在指定位置插入移动指令
     * 
     * @param func ARM函数
     * @param instrIndex 全局指令索引
     * @param srcVReg 源寄存器
     * @param dstVReg 目标寄存器
     */
    void insertMoveInstruction(ARMFunction* func, int instrIndex, int srcVReg, int dstVReg);

    /**
     * @brief 重命名分裂点之后的寄存器使用
     * 
     * @param func ARM函数
     * @param startIndex 开始重命名的全局指令索引
     * @param oldVReg 旧寄存器ID
     * @param newVReg 新寄存器ID
     */
    void renameUsesAfter(ARMFunction* func, int startIndex, int oldVReg, int newVReg);

    // ===== 工具方法 =====

    /**
     * @brief 根据全局指令索引找到指令位置
     * 
     * @param func ARM函数
     * @param globalIndex 全局指令索引
     * @return 基本块指针和局部指令索引的pair
     */
    std::pair<ARMBasicBlock*, int> findInstructionLocation(ARMFunction* func, int globalIndex);

    /**
     * @brief 计算指令的全局索引
     * 
     * @param func ARM函数
     * @param bb 基本块
     * @param localIndex 局部指令索引
     * @return 全局指令索引
     */
    int getGlobalInstructionIndex(ARMFunction* func, ARMBasicBlock* bb, int localIndex);

    /**
     * @brief 安全地替换指令操作数
     *
     * @param inst 指令指针
     * @param operandIndex 操作数索引
     * @param newVReg 新寄存器ID
     */
    void replaceOperand(ARMInstruction* inst, size_t operandIndex, int newVReg);

    /**
     * @brief 替换内存操作数的基址寄存器
     *
     * @param inst 指令指针
     * @param operandIndex 操作数索引
     * @param newVReg 新寄存器ID
     */
    void replaceMemoryBaseRegister(ARMInstruction* inst, size_t operandIndex, int newVReg);

    /**
     * @brief 检查指令是否为控制流指令
     * 
     * @param inst 指令指针
     * @return true 如果是控制流指令
     */
    bool isControlFlowInstruction(ARMInstruction* inst);

    /**
     * @brief 检查指令是否为函数调用指令
     *
     * @param inst 指令指针
     * @return true 如果是函数调用指令
     */
    bool isFunctionCallInstruction(ARMInstruction* inst);

    /**
     * @brief 在基本块边界选择分裂点
     *
     * @param vreg 虚拟寄存器ID
     * @param func ARM函数
     * @param livenessInfo 活跃变量分析结果
     * @return 分裂点列表
     */
    std::vector<int> selectBasicBlockBoundarySplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 在活跃区间中点选择分裂点
     *
     * @param vreg 虚拟寄存器ID
     * @param func ARM函数
     * @param livenessInfo 活跃变量分析结果
     * @return 分裂点列表
     */
    std::vector<int> selectMidPointSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 在函数调用前后选择分裂点
     *
     * @param vreg 虚拟寄存器ID
     * @param func ARM函数
     * @param livenessInfo 活跃变量分析结果
     * @return 分裂点列表
     */
    std::vector<int> selectFunctionCallSplitPoints(int vreg, ARMFunction* func, const Analysis::ARMLivenessInfo& livenessInfo);

    /**
     * @brief 检查寄存器在指定索引处是否活跃
     *
     * @param vreg 虚拟寄存器ID
     * @param globalIndex 全局指令索引
     * @param livenessInfo 活跃变量分析结果
     * @return true 如果寄存器在此处活跃
     */
    bool isRegisterLiveAtIndex(int vreg, int globalIndex, const Analysis::ARMLivenessInfo& livenessInfo);

    // ===== 配置参数 =====

    /// 活跃区间长度阈值（超过此值考虑分裂）
    static constexpr int LIVE_INTERVAL_LENGTH_THRESHOLD = 50;

    /// 跨越基本块数量阈值（超过此值考虑分裂）
    static constexpr int SPANNED_BLOCKS_THRESHOLD = 3;

    /// 每个寄存器的最大分裂点数量
    static constexpr int MAX_SPLIT_POINTS_PER_REGISTER = 3;
};

} // namespace ARM
} // namespace Target
