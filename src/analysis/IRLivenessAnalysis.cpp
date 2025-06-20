#include "analysis/IRLivenessAnalysis.h"
#include <iostream>
#include <algorithm>

namespace sysy {

IRLivenessAnalysis::IRLivenessAnalysis(Function* function) 
    : function(function) {
}

void IRLivenessAnalysis::analyze() {
    if (!function) return;
    
    // 清空之前的结果
    liveIn.clear();
    liveOut.clear();
    blockLiveIn.clear();
    blockLiveOut.clear();
    instToNum.clear();
    
    // 为指令分配编号
    assignInstNums();
    
    // 分析每个基本块
    for (auto& bb : function->getBasicBlocks()) {
        analyzeBlock(bb.get());
    }
}

void IRLivenessAnalysis::assignInstNums() {
    int num = 0;
    for (auto& bb : function->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            instToNum[inst.get()] = num++;
        }
    }
}

void IRLivenessAnalysis::analyzeBlock(BasicBlock* block) {
    if (!block) return;
    
    // 初始化基本块的活跃信息
    blockLiveIn[block] = std::unordered_set<Value*>();
    blockLiveOut[block] = std::unordered_set<Value*>();
    
    // 从后往前分析指令
    std::vector<Instruction*> instructions;
    for (auto& inst : block->getInstructions()) {
        instructions.push_back(inst.get());
    }
    
    std::unordered_set<Value*> live = blockLiveOut[block];
    
    for (auto it = instructions.rbegin(); it != instructions.rend(); ++it) {
        Instruction* inst = *it;
        
        // 初始化指令的活跃信息
        liveIn[inst] = std::unordered_set<Value*>();
        liveOut[inst] = std::unordered_set<Value*>();
        
        // 指令出口的活跃变量 = 下一条指令入口的活跃变量
        liveOut[inst] = live;
        
        // 指令入口的活跃变量 = 指令出口的活跃变量 - 指令定义的变量 + 指令使用的变量
        live = liveOut[inst];
        
        // 减去指令定义的变量
        auto defs = getDefs(inst);
        for (auto* def : defs) {
            live.erase(def);
        }
        
        // 加上指令使用的变量
        auto uses = getUses(inst);
        for (auto* use : uses) {
            live.insert(use);
        }
        
        liveIn[inst] = live;
    }
    
    // 更新基本块的活跃信息
    if (!instructions.empty()) {
        blockLiveIn[block] = liveIn[instructions.front()];
    }
}

std::unordered_set<Value*> IRLivenessAnalysis::getLiveIn(Instruction* inst) const {
    auto it = liveIn.find(inst);
    return it != liveIn.end() ? it->second : std::unordered_set<Value*>();
}

std::unordered_set<Value*> IRLivenessAnalysis::getLiveOut(Instruction* inst) const {
    auto it = liveOut.find(inst);
    return it != liveOut.end() ? it->second : std::unordered_set<Value*>();
}

std::unordered_set<Value*> IRLivenessAnalysis::getBlockLiveIn(BasicBlock* block) const {
    auto it = blockLiveIn.find(block);
    return it != blockLiveIn.end() ? it->second : std::unordered_set<Value*>();
}

std::unordered_set<Value*> IRLivenessAnalysis::getBlockLiveOut(BasicBlock* block) const {
    auto it = blockLiveOut.find(block);
    return it != blockLiveOut.end() ? it->second : std::unordered_set<Value*>();
}

int IRLivenessAnalysis::getInstNum(Instruction* inst) const {
    auto it = instToNum.find(inst);
    return it != instToNum.end() ? it->second : -1;
}

std::unordered_set<Value*> IRLivenessAnalysis::getDefs(Instruction* inst) {
    std::unordered_set<Value*> defs;
    
    if (!inst) return defs;
    
    // 指令本身可能是定义（除了某些特殊指令）
    if (inst->getKind() != sysy::Value::kStore && 
        inst->getKind() != sysy::Value::kReturn &&
        inst->getKind() != sysy::Value::kBr &&
        inst->getKind() != sysy::Value::kCondBr) {
        defs.insert(inst);
    }
    
    return defs;
}

std::unordered_set<Value*> IRLivenessAnalysis::getUses(Instruction* inst) {
    std::unordered_set<Value*> uses;
    
    if (!inst) return uses;
    
    // 收集指令的所有操作数
    for (auto* operand : inst->getOperands()) {
        if (operand) {
            uses.insert(operand);
        }
    }
    
    return uses;
}

} // namespace sysy 