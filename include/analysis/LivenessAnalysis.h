// 活跃性分析
#pragma once

#include "codegen/MIR.h"
#include <unordered_set>
#include <unordered_map>
#include <vector>

namespace MIR {

// 活跃区间段
struct LiveSegment {
    int begin;  // 开始指令编号
    int end;    // 结束指令编号
};

// 活跃区间
class LiveInterval {
public:
    void addSegment(const LiveSegment& segment);
    bool intersectWith(const LiveInterval& other) const;
    void optimize();  // 合并相邻区间
    bool verify() const;  // 验证区间有效性
    
    const std::vector<LiveSegment>& getSegments() const { return segments; }

private:
    std::vector<LiveSegment> segments;
};

class LivenessAnalysis {
public:
    LivenessAnalysis(MachineFunction* function);
    
    // 分析整个函数的活跃性
    void analyze();
    
    // 获取指令的活跃变量集合
    std::unordered_set<int> getLiveIn(MachineInstruction* inst) const;
    std::unordered_set<int> getLiveOut(MachineInstruction* inst) const;
    
    // 获取基本块的活跃变量集合
    std::unordered_set<int> getBlockLiveIn(MachineBasicBlock* block) const;
    std::unordered_set<int> getBlockLiveOut(MachineBasicBlock* block) const;

    // 获取变量的活跃区间
    const LiveInterval& getLiveInterval(int vreg) const;
    
    // 获取指令编号
    int getInstNum(MachineInstruction* inst) const;

    // 获取指令定义和使用的虚拟寄存器
    std::unordered_set<int> getDefs(MachineInstruction* inst);
    std::unordered_set<int> getUses(MachineInstruction* inst);

private:
    MachineFunction* function;
    
    // 指令级别的活跃信息
    std::unordered_map<MachineInstruction*, std::unordered_set<int>> liveIn;
    std::unordered_map<MachineInstruction*, std::unordered_set<int>> liveOut;
    
    // 基本块级别的活跃信息
    std::unordered_map<MachineBasicBlock*, std::unordered_set<int>> blockLiveIn;
    std::unordered_map<MachineBasicBlock*, std::unordered_set<int>> blockLiveOut;
    
    // 新增：变量到活跃区间的映射
    std::unordered_map<int, LiveInterval> regToInterval;
    
    // 新增：指令到编号的映射
    std::unordered_map<MachineInstruction*, int> instToNum;
    
    // 分析单个基本块
    void analyzeBlock(MachineBasicBlock* block);
    
    // 分析单条指令
    void analyzeInstruction(MachineInstruction* inst);
    
    // 为指令分配编号
    void assignInstNums();
    
    // 构建活跃区间
    void buildLiveIntervals();
};

} // namespace MIR