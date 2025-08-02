/**
 * @file ARMAnalysisInfo.cpp
 * @brief ARM分析结果数据结构实现
 */

#include "passes/analysis/ARMAnalysisInfo.h"
#include "ARM.h"
#include "Debug.h"
#include "Register.h"
#include <iostream>

namespace Target {
namespace ARM {
namespace Analysis {

// ===== ARMControlFlowInfo 实现 =====

const BlockCFGInfo& ARMControlFlowInfo::getBlockInfo(ARMBasicBlock* block) const {
    auto it = blockInfoMap.find(block);
    if (it == blockInfoMap.end()) {
        static BlockCFGInfo emptyInfo;
        return emptyInfo;
    }
    return it->second;
}

BlockCFGInfo& ARMControlFlowInfo::getBlockInfoMutable(ARMBasicBlock* block) {
    return blockInfoMap[block];
}

LoopInfo* ARMControlFlowInfo::getLoopForBlock(ARMBasicBlock* block) const {
    auto it = blockToLoop.find(block);
    return (it != blockToLoop.end()) ? it->second : nullptr;
}

bool ARMControlFlowInfo::isLoopHeader(ARMBasicBlock* block) const {
    return getBlockInfo(block).isLoopHeader;
}

bool ARMControlFlowInfo::isInLoop(ARMBasicBlock* block) const {
    return getLoopForBlock(block) != nullptr;
}

int ARMControlFlowInfo::getLoopNestingLevel(ARMBasicBlock* block) const {
    return getBlockInfo(block).loopNestingLevel;
}

void ARMControlFlowInfo::addLoop(std::unique_ptr<LoopInfo> loop) {
    LoopInfo* loopPtr = loop.get();
    loops.push_back(std::move(loop));
    
    // 设置循环头信息
    auto& headerInfo = getBlockInfoMutable(loopPtr->header);
    headerInfo.isLoopHeader = true;
    headerInfo.belongsToLoop = loopPtr->header;
    
    // 为循环中的所有基本块设置循环信息
    for (ARMBasicBlock* block : loopPtr->blocks) {
        setBlockLoop(block, loopPtr);
        auto& blockInfo = getBlockInfoMutable(block);
        // 修复：直接使用循环的嵌套层级，不需要+1
        blockInfo.loopNestingLevel = std::max(blockInfo.loopNestingLevel, loopPtr->nestingLevel);
        blockInfo.belongsToLoop = loopPtr->header;
    }
}

void ARMControlFlowInfo::setBlockLoop(ARMBasicBlock* block, LoopInfo* loop) {
    blockToLoop[block] = loop;
}

void ARMControlFlowInfo::dump() const {
    Utils::Debug::debug("=== ARM控制流分析结果 ===");
    
    for (const auto& [block, info] : blockInfoMap) {
        Utils::Debug::debug("基本块: " + block->getName());
        Utils::Debug::debug("  前驱: " + std::to_string(info.predecessors.size()) + " 个");
        Utils::Debug::debug("  后继: " + std::to_string(info.successors.size()) + " 个");
        Utils::Debug::debug("  执行频率: " + std::to_string(info.executionFrequency));
        Utils::Debug::debug("  循环嵌套层级: " + std::to_string(info.loopNestingLevel));
        Utils::Debug::debug("  是否循环头: " + std::string(info.isLoopHeader ? "是" : "否"));
    }
    
    Utils::Debug::debug("识别到 " + std::to_string(loops.size()) + " 个循环:");
    for (const auto& loop : loops) {
        Utils::Debug::debug("循环头: " + loop->header->getName() + 
                          ", 嵌套层级: " + std::to_string(loop->nestingLevel) +
                          ", 包含 " + std::to_string(loop->blocks.size()) + " 个基本块");
    }
}

// ===== ARMLivenessInfo 实现 =====

const BlockLivenessInfo& ARMLivenessInfo::getBlockInfo(ARMBasicBlock* block) const {
    auto it = blockInfoMap.find(block);
    if (it == blockInfoMap.end()) {
        static BlockLivenessInfo emptyInfo;
        return emptyInfo;
    }
    return it->second;
}

BlockLivenessInfo& ARMLivenessInfo::getBlockInfoMutable(ARMBasicBlock* block) {
    return blockInfoMap[block];
}

const std::set<int>& ARMLivenessInfo::getLiveIn(ARMBasicBlock* block) const {
    return getBlockInfo(block).liveIn;
}

const std::set<int>& ARMLivenessInfo::getLiveOut(ARMBasicBlock* block) const {
    return getBlockInfo(block).liveOut;
}

const std::set<int>& ARMLivenessInfo::getDefs(ARMBasicBlock* block) const {
    return getBlockInfo(block).defs;
}

const std::set<int>& ARMLivenessInfo::getUses(ARMBasicBlock* block) const {
    return getBlockInfo(block).uses;
}

// 新增：指令级活跃性查询方法
const std::vector<std::set<int>>& ARMLivenessInfo::getInstructionLiveIn(ARMBasicBlock* block) const {
    return getBlockInfo(block).instructionLiveIn;
}

const std::vector<std::set<int>>& ARMLivenessInfo::getInstructionLiveOut(ARMBasicBlock* block) const {
    return getBlockInfo(block).instructionLiveOut;
}

const std::set<int>& ARMLivenessInfo::getCrossCallLiveVRegs(ARMBasicBlock* block) const {
    return getBlockInfo(block).crossCallLiveVRegs;
}

const std::set<int>& ARMLivenessInfo::getInstructionLiveIn(ARMBasicBlock* block, size_t instrIndex) const {
    const auto& instructionLiveIn = getInstructionLiveIn(block);
    if (instrIndex < instructionLiveIn.size()) {
        return instructionLiveIn[instrIndex];
    }
    static std::set<int> emptySet;
    return emptySet;
}

const std::set<int>& ARMLivenessInfo::getInstructionLiveOut(ARMBasicBlock* block, size_t instrIndex) const {
    const auto& instructionLiveOut = getInstructionLiveOut(block);
    if (instrIndex < instructionLiveOut.size()) {
        return instructionLiveOut[instrIndex];
    }
    static std::set<int> emptySet;
    return emptySet;
}

std::set<int> ARMLivenessInfo::getAllVirtualRegisters() const {
    std::set<int> allVRegs;
    
    for (const auto& [block, info] : blockInfoMap) {
        allVRegs.insert(info.defs.begin(), info.defs.end());
        allVRegs.insert(info.uses.begin(), info.uses.end());
    }
    
    return allVRegs;
}

void ARMLivenessInfo::dump() const {
    Utils::Debug::debug("=== ARM活跃性分析结果 ===");
    
    for (const auto& [block, info] : blockInfoMap) {
        Utils::Debug::debug("基本块: " + block->getName());
        
        // 输出defs
        std::string defsStr = "  定义: ";
        for (int def : info.defs) {
            defsStr += RegPrinter::formatVReg(def) + " ";
        }
        Utils::Debug::debug(defsStr);

        // 输出uses
        std::string usesStr = "  使用: ";
        for (int use : info.uses) {
            usesStr += RegPrinter::formatVReg(use) + " ";
        }
        Utils::Debug::debug(usesStr);

        // 输出liveIn
        std::string liveInStr = "  活跃输入: ";
        for (int liveIn : info.liveIn) {
            liveInStr += RegPrinter::formatVReg(liveIn) + " ";
        }
        Utils::Debug::debug(liveInStr);

        // 输出liveOut
        std::string liveOutStr = "  活跃输出: ";
        for (int liveOut : info.liveOut) {
            liveOutStr += RegPrinter::formatVReg(liveOut) + " ";
        }
        Utils::Debug::debug(liveOutStr);

        // 输出指令级活跃性信息（如果存在）
        if (!info.instructionLiveIn.empty()) {
            Utils::Debug::debug("  指令级活跃性: " + std::to_string(info.instructionLiveIn.size()) + " 条指令");
        }

        // 输出跨函数调用活跃变量（如果存在）
        if (!info.crossCallLiveVRegs.empty()) {
            std::string crossCallStr = "  跨调用活跃: ";
            for (int vreg : info.crossCallLiveVRegs) {
                crossCallStr += RegPrinter::formatVReg(vreg) + " ";
            }
            Utils::Debug::debug(crossCallStr);
        }
    }
}

} // namespace Analysis
} // namespace ARM
} // namespace Target
