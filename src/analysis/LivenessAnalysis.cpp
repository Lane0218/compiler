#include "analysis/LivenessAnalysis.h"
#include <algorithm>
#include <cassert>

namespace MIR {

// LiveInterval 实现
void LiveInterval::addSegment(const LiveSegment& segment) {
    segments.push_back(segment);
}

bool LiveInterval::intersectWith(const LiveInterval& other) const {
    auto it = other.segments.begin();
    for (auto& [begin, end] : segments) {
        while (it != other.segments.end() && it->end <= begin) ++it;
        if (it != other.segments.end() && it->begin < end) return true;
    }
    return false;
}

void LiveInterval::optimize() {
    if (segments.empty()) return;
    
    // 按开始位置排序
    std::sort(segments.begin(), segments.end(), 
              [](const LiveSegment& a, const LiveSegment& b) {
                  return a.begin < b.begin;
              });
    
    // 合并相邻区间
    auto cur = segments.begin();
    for (auto it = segments.begin(); it != segments.end(); ++it) {
        if (it == cur) continue;
        if (cur->end < it->begin) {
            ++cur;
            *cur = *it;
        } else {
            cur->end = std::max(cur->end, it->end);
        }
    }
    segments.erase(std::next(cur), segments.end());
}

bool LiveInterval::verify() const {
    if (segments.empty()) return true;
    
    int lastEnd = 0;
    for (auto& [begin, end] : segments) {
        if (begin >= end) return false;
        if (lastEnd >= begin) return false;
        lastEnd = end;
    }
    return true;
}

// LivenessAnalysis 实现
LivenessAnalysis::LivenessAnalysis(MachineFunction* function) 
    : function(function) {}

void LivenessAnalysis::analyze() {
    // 1. 初始化所有集合为空
    for (auto& block : function->getBasicBlocks()) {
        blockLiveIn[block.get()].clear();
        blockLiveOut[block.get()].clear();
    }
    
    bool changed;
    do {
        changed = false;
        
        // 2. 对每个基本块进行后向数据流分析
        for (auto& block : function->getBasicBlocks()) {
            // 保存旧的live-out集合
            auto oldLiveOut = blockLiveOut[block.get()];
            
            // 计算新的live-out集合
            blockLiveOut[block.get()].clear();
            for (auto* succ : block->getSuccessors()) {
                auto& succLiveIn = blockLiveIn[succ];
                blockLiveOut[block.get()].insert(
                    succLiveIn.begin(), succLiveIn.end());
            }
            
            // 计算新的live-in集合
            auto& liveIn = blockLiveIn[block.get()];
            liveIn = blockLiveOut[block.get()];
            
            // 从后向前遍历指令
            for (auto it = block->getInstructions().rbegin(); 
                 it != block->getInstructions().rend(); ++it) {
                auto* inst = it->get();
                
                // 获取指令的定义和使用
                auto defs = getDefs(inst);
                auto uses = getUses(inst);
                
                // 从live-in中移除定义
                for (int def : defs) {
                    liveIn.erase(def);
                }
                
                // 将使用添加到live-in
                for (int use : uses) {
                    liveIn.insert(use);
                }
            }
            
            // 检查是否有变化
            if (oldLiveOut != blockLiveOut[block.get()]) {
                changed = true;
            }
        }
    } while (changed);
    
    // 3. 计算指令级别的活跃信息
    for (auto& block : function->getBasicBlocks()) {
        analyzeBlock(block.get());
    }
    
    // 4. 为指令分配编号
    assignInstNums();
    
    // 5. 构建活跃区间
    buildLiveIntervals();
}

void LivenessAnalysis::analyzeBlock(MachineBasicBlock* block) {
    auto& blockLiveInSet = blockLiveIn[block];
    
    // 初始化第一条指令的live-in
    if (!block->getInstructions().empty()) {
        liveIn[block->getInstructions().front().get()] = blockLiveInSet;
    }
    
    // 从前向后遍历指令
    for (size_t i = 0; i < block->getInstructions().size(); ++i) {
        auto* inst = block->getInstructions()[i].get();
        auto& instLiveIn = liveIn[inst];
        
        // 计算live-out
        if (i + 1 < block->getInstructions().size()) {
            auto* nextInst = block->getInstructions()[i + 1].get();
            liveOut[inst] = liveIn[nextInst];
        } else {
            liveOut[inst] = blockLiveOut[block];
        }
        
        // 更新下一条指令的live-in
        if (i + 1 < block->getInstructions().size()) {
            auto* nextInst = block->getInstructions()[i + 1].get();
            auto& nextLiveIn = liveIn[nextInst];
            
            // 从live-in中移除定义
            auto defs = getDefs(inst);
            for (int def : defs) {
                nextLiveIn.erase(def);
            }
            
            // 将使用添加到live-in
            auto uses = getUses(inst);
            for (int use : uses) {
                nextLiveIn.insert(use);
            }
        }
    }
}

std::unordered_set<int> LivenessAnalysis::getDefs(MachineInstruction* inst) {
    std::unordered_set<int> defs;
    
    // 遍历指令的操作数
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        auto& op = inst->getOperand(i);
        
        // 如果是虚拟寄存器且是定义操作数
        if (op.isVirtualRegister() && inst->isDefOperand(i)) {
            defs.insert(op.getVirtualReg());
        }
    }
    
    return defs;
}

std::unordered_set<int> LivenessAnalysis::getUses(MachineInstruction* inst) {
    std::unordered_set<int> uses;
    
    // 遍历指令的操作数
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        auto& op = inst->getOperand(i);
        
        // 如果是虚拟寄存器且是使用操作数
        if (op.isVirtualRegister() && inst->isUseOperand(i)) {
            uses.insert(op.getVirtualReg());
        }
    }
    
    return uses;
}

std::unordered_set<int> LivenessAnalysis::getLiveIn(MachineInstruction* inst) const {
    auto it = liveIn.find(inst);
    return it != liveIn.end() ? it->second : std::unordered_set<int>();
}

std::unordered_set<int> LivenessAnalysis::getLiveOut(MachineInstruction* inst) const {
    auto it = liveOut.find(inst);
    return it != liveOut.end() ? it->second : std::unordered_set<int>();
}

std::unordered_set<int> LivenessAnalysis::getBlockLiveIn(MachineBasicBlock* block) const {
    auto it = blockLiveIn.find(block);
    return it != blockLiveIn.end() ? it->second : std::unordered_set<int>();
}

std::unordered_set<int> LivenessAnalysis::getBlockLiveOut(MachineBasicBlock* block) const {
    auto it = blockLiveOut.find(block);
    return it != blockLiveOut.end() ? it->second : std::unordered_set<int>();
}

void LivenessAnalysis::assignInstNums() {
    int current = 0;
    for (auto& block : function->getBasicBlocks()) {
        for (auto& inst : block->getInstructions()) {
            instToNum[inst.get()] = current;
            current += 2;  // 使用偶数间隔，为后续插入指令留出空间
        }
    }
}

void LivenessAnalysis::buildLiveIntervals() {
    // 遍历所有基本块
    for (auto& block : function->getBasicBlocks()) {
        // 获取基本块的活跃变量
        auto& blockInfo = blockLiveIn[block.get()];
        
        // 为每个活跃变量创建区间段
        for (int vreg : blockInfo) {
            LiveSegment segment;
            segment.begin = instToNum[block->getInstructions().front().get()];
            segment.end = instToNum[block->getInstructions().back().get()] + 2;
            regToInterval[vreg].addSegment(segment);
        }
        
        // 处理指令级别的活跃信息
        for (auto& inst : block->getInstructions()) {
            auto instNum = instToNum[inst.get()];
            
            // 处理定义
            for (int def : getDefs(inst.get())) {
                if (regToInterval.count(def)) {
                    auto& interval = regToInterval[def];
                    interval.addSegment({instNum, instNum + 2});
                }
            }
            
            // 处理使用
            for (int use : getUses(inst.get())) {
                if (regToInterval.count(use)) {
                    auto& interval = regToInterval[use];
                    interval.addSegment({instNum, instNum + 2});
                }
            }
        }
    }
    
    // 优化所有活跃区间
    for (auto& [vreg, interval] : regToInterval) {
        interval.optimize();
        assert(interval.verify());
    }
}

const LiveInterval& LivenessAnalysis::getLiveInterval(int vreg) const {
    static const LiveInterval empty;
    auto it = regToInterval.find(vreg);
    return it != regToInterval.end() ? it->second : empty;
}

int LivenessAnalysis::getInstNum(MachineInstruction* inst) const {
    auto it = instToNum.find(inst);
    return it != instToNum.end() ? it->second : -1;
}

} // namespace sysy