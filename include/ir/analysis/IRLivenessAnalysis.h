// IR活跃性分析
#pragma once

#include "ir/IR.h"
#include <unordered_set>
#include <unordered_map>
#include <vector>

using namespace sysy;

namespace IRpass {

// IR活跃性分析
class IRLivenessAnalysis {
public:
    IRLivenessAnalysis(Function* function);
    
    // 分析整个函数的活跃性
    void analyze();
    
    // 获取指令的活跃变量集合
    std::unordered_set<Value*> getLiveIn(Instruction* inst) const;
    std::unordered_set<Value*> getLiveOut(Instruction* inst) const;
    
    // 获取基本块的活跃变量集合
    std::unordered_set<Value*> getBlockLiveIn(BasicBlock* block) const;
    std::unordered_set<Value*> getBlockLiveOut(BasicBlock* block) const;
    
    // 获取指令编号
    int getInstNum(Instruction* inst) const;

    // 获取指令定义和使用的值
    std::unordered_set<Value*> getDefs(Instruction* inst);
    std::unordered_set<Value*> getUses(Instruction* inst);

private:
    Function* function;
    
    // 指令级别的活跃信息
    std::unordered_map<Instruction*, std::unordered_set<Value*>> liveIn;
    std::unordered_map<Instruction*, std::unordered_set<Value*>> liveOut;
    
    // 基本块级别的活跃信息
    std::unordered_map<BasicBlock*, std::unordered_set<Value*>> blockLiveIn;
    std::unordered_map<BasicBlock*, std::unordered_set<Value*>> blockLiveOut;
    
    // 指令到编号的映射
    std::unordered_map<Instruction*, int> instToNum;
    
    // 分析单个基本块
    void analyzeBlock(BasicBlock* block);
    
    // 分析单条指令
    void analyzeInstruction(Instruction* inst);
    
    // 为指令分配编号
    void assignInstNums();
};

} // namespace sysy 