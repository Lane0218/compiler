/**
 * @file ARMControlFlowAnalysis.cpp
 * @brief ARM控制流分析实现
 */

#include "passes/analysis/ARMControlFlowAnalysis.h"
#include "ARM.h"
#include "Debug.h"
#include <algorithm>
#include <queue>
#include <stack>
#include <cmath>
#include <unordered_map>
#include <string>

namespace Target {
namespace ARM {
namespace Analysis {

std::unique_ptr<ARMControlFlowInfo> ARMControlFlowAnalysis::analyze(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMControlFlowAnalysis: 空函数指针");
        return nullptr;
    }

    Utils::Debug::debug("开始对函数 " + func->getName() + " 进行控制流分析");

    // 清空缓存，确保每次分析都从干净状态开始
    invalidateCache();

    auto info = std::make_unique<ARMControlFlowInfo>();
    
    // 1. 构建基本块前驱后继关系
    buildCFG(func, *info);
    
    // 2. 识别循环结构
    identifyLoops(func, *info);
    
    // 3. 计算循环嵌套层级
    computeLoopNesting(*info);
    
    // 4. 计算基本块执行频率
    computeBlockFrequency(func, *info);
    
    Utils::Debug::debug("函数 " + func->getName() + " 控制流分析完成");

    // 输出详细的分析结果
    // printAnalysisResults(func, *info);

    if (Utils::Debug::shouldPrint(Utils::DebugLevel::VERBOSE)) {
        info->dump();
    }

    return info;
}

void ARMControlFlowAnalysis::buildCFG(ARMFunction* func, ARMControlFlowInfo& info) {
    Utils::Debug::verbose("构建控制流图");
    
    // 遍历所有基本块，建立前驱后继关系
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        auto& blockInfo = info.getBlockInfoMutable(block);
        
        // 获取后继基本块
        auto successors = getSuccessors(block);
        blockInfo.successors = successors;
        
        // 为每个后继基本块添加前驱关系
        for (ARMBasicBlock* succ : successors) {
            auto& succInfo = info.getBlockInfoMutable(succ);
            succInfo.predecessors.push_back(block);
        }
    }
    
    Utils::Debug::verbose("控制流图构建完成，共 " + 
                        std::to_string(func->getBasicBlocks().size()) + " 个基本块");
}

void ARMControlFlowAnalysis::identifyLoops(ARMFunction* func, ARMControlFlowInfo& info) {
    Utils::Debug::verbose("识别循环结构");
    
    // 计算支配关系
    auto dominators = computeDominators(func);
    
    // 查找所有反向边
    std::vector<std::pair<ARMBasicBlock*, ARMBasicBlock*>> backEdges;
    
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = info.getBlockInfo(block);
        
        for (ARMBasicBlock* succ : blockInfo.successors) {
            if (isBackEdge(block, succ, dominators)) {
                backEdges.push_back({block, succ});
                Utils::Debug::verbose("发现反向边: " + block->getName() + " -> " + succ->getName());
            }
        }
    }
    
    // 为每个反向边创建循环
    for (const auto& [latch, header] : backEdges) {
        auto loop = std::make_unique<LoopInfo>(header);
        
        // 收集循环体中的基本块
        collectLoopBlocks(header, latch, *loop, info);
        
        // 计算循环出口
        computeLoopExits(*loop, info);
        
        Utils::Debug::verbose("识别到循环，头: " + header->getName() + 
                            ", 包含 " + std::to_string(loop->blocks.size()) + " 个基本块");
        
        info.addLoop(std::move(loop));
    }
    
    Utils::Debug::verbose("循环识别完成，共识别到 " + std::to_string(info.getLoops().size()) + " 个循环");
}

void ARMControlFlowAnalysis::computeLoopNesting(ARMControlFlowInfo& info) {
    Utils::Debug::verbose("计算循环嵌套层级");

    auto& loops = const_cast<std::vector<std::unique_ptr<LoopInfo>>&>(info.getLoops());

    // 初始化所有循环的嵌套层级为0
    for (auto& loop : loops) {
        loop->nestingLevel = 0;
        loop->parentLoop = nullptr;
    }

    // 计算嵌套关系：对于每个循环，检查它是否被其他循环包含
    for (size_t i = 0; i < loops.size(); ++i) {
        LoopInfo* currentLoop = loops[i].get();
        LoopInfo* bestParent = nullptr;
        size_t minParentSize = SIZE_MAX;

        for (size_t j = 0; j < loops.size(); ++j) {
            if (i == j) continue;

            LoopInfo* candidateParent = loops[j].get();

            // 检查currentLoop是否完全包含在candidateParent中
            bool isNested = true;
            for (ARMBasicBlock* block : currentLoop->blocks) {
                if (candidateParent->blocks.find(block) == candidateParent->blocks.end()) {
                    isNested = false;
                    break;
                }
            }

            // 如果是嵌套关系，选择最小的外层循环作为直接父循环
            if (isNested && candidateParent->blocks.size() < minParentSize) {
                bestParent = candidateParent;
                minParentSize = candidateParent->blocks.size();
            }
        }

        if (bestParent) {
            currentLoop->parentLoop = bestParent;
            Utils::Debug::verbose("建立嵌套关系: " + currentLoop->header->getName() +
                                " 嵌套在 " + bestParent->header->getName() + " 中");
        }
    }

    // 计算嵌套层级：基于父子关系计算
    for (auto& loop : loops) {
        if (loop->parentLoop == nullptr) {
            loop->nestingLevel = 0;
        } else {
            // 计算从根到当前循环的路径长度
            int level = 0;
            LoopInfo* current = loop->parentLoop;
            while (current != nullptr) {
                level++;
                current = current->parentLoop;
            }
            loop->nestingLevel = level;
        }
        Utils::Debug::verbose("循环 " + loop->header->getName() + " 嵌套层级: " + std::to_string(loop->nestingLevel));
    }
}

void ARMControlFlowAnalysis::computeBlockFrequency(ARMFunction* func, ARMControlFlowInfo& info) {
    Utils::Debug::verbose("计算基本块执行频率");
    
    // 基于循环嵌套层级的频率计算：循环内的基本块频率更高
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        auto& blockInfo = info.getBlockInfoMutable(block);
        
        // 基础频率为1.0
        double frequency = 1.0;
        
        // 循环内的基本块频率乘以循环嵌套层级的权重
        if (blockInfo.loopNestingLevel > 0) {
            // 每增加一层嵌套，频率乘以10
            frequency *= std::pow(10.0, blockInfo.loopNestingLevel);
        }
        
        blockInfo.executionFrequency = frequency;
    }
    
    Utils::Debug::verbose("基本块执行频率计算完成");
}



std::vector<ARMBasicBlock*> ARMControlFlowAnalysis::getSuccessors(ARMBasicBlock* block) {
    if (!block) {
        return {};
    }

    // 检查缓存
    auto cacheIt = successorCache_.find(block);
    if (cacheIt != successorCache_.end()) {
        return cacheIt->second;
    }

    std::vector<ARMBasicBlock*> successors;
    ARMFunction* func = block->getParent();
    if (!func) {
        return successors;
    }

    // 确保标签映射已构建
    if (!cacheBuilt_) {
        buildLabelMap(func);
        cacheBuilt_ = true;
    }

    // 如果基本块为空，查找下一个基本块
    if (block->getInstructions().empty()) {
        ARMBasicBlock* nextBlock = getNextBlock(block, func);
        if (nextBlock) {
            successors.push_back(nextBlock);
        }
        successorCache_[block] = successors;
        return successors;
    }

    // 遍历所有指令，查找控制流指令
    auto& instructions = block->getInstructions();
    bool hasUnconditionalJump = false;

    for (auto& instr : instructions) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instr.get());
        if (!armInst) continue;

        ARMInstrType instrType = armInst->getType();

        switch (instrType) {
            case ARMInstrType::B: {
                // 无条件跳转
                if (armInst->getOperands().size() > 0) {
                    auto& operand = armInst->getOperands()[0];
                    if (operand.isLabel()) {
                        ARMBasicBlock* target = findBlockByLabel(operand.getLabel());
                        if (target) {
                            successors.push_back(target);
                        }
                    }
                }
                hasUnconditionalJump = true;
                break;
            }

            case ARMInstrType::BCOND: {
                // 条件跳转：添加跳转目标
                if (armInst->getOperands().size() > 0) {
                    auto& operand = armInst->getOperands()[0];
                    if (operand.isLabel()) {
                        ARMBasicBlock* target = findBlockByLabel(operand.getLabel());
                        if (target) {
                            successors.push_back(target);
                        }
                    }
                }
                // 注意：不设置hasUnconditionalJump，因为可能fallthrough
                break;
            }

            case ARMInstrType::CBZ:
            case ARMInstrType::CBNZ: {
                // CBZ/CBNZ指令：条件跳转
                if (armInst->getOperands().size() > 1) {
                    auto& operand = armInst->getOperands()[1]; // 第二个操作数是跳转目标
                    if (operand.isLabel()) {
                        ARMBasicBlock* target = findBlockByLabel(operand.getLabel());
                        if (target) {
                            successors.push_back(target);
                        }
                    }
                }
                break;
            }



            case ARMInstrType::RET: {
                // 返回指令：没有后继基本块
                hasUnconditionalJump = true;
                break;
            }

            default:
                break;
        }
    }

    // 如果没有无条件跳转，添加fallthrough到下一个基本块
    if (!hasUnconditionalJump) {
        ARMBasicBlock* nextBlock = getNextBlock(block, func);
        if (nextBlock) {
            successors.push_back(nextBlock);
        }
    }

    // 去重（可能有重复的后继）
    std::sort(successors.begin(), successors.end());
    successors.erase(std::unique(successors.begin(), successors.end()), successors.end());

    // 缓存结果
    successorCache_[block] = successors;
    return successors;
}

bool ARMControlFlowAnalysis::isBackEdge(ARMBasicBlock* from, ARMBasicBlock* to,
                                       const std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>>& dominators) {
    // 反向边的定义：to支配from
    auto it = dominators.find(from);
    if (it == dominators.end()) {
        return false;
    }

    return it->second.find(to) != it->second.end();
}

void ARMControlFlowAnalysis::collectLoopBlocks(ARMBasicBlock* header, ARMBasicBlock* latch,
                                              LoopInfo& loop, const ARMControlFlowInfo& info) {
    // 循环包含header和latch
    loop.blocks.insert(header);
    loop.blocks.insert(latch);
    loop.latches.insert(latch);

    // 从latch开始反向搜索到header，收集所有可达的基本块
    std::set<ARMBasicBlock*> visited;
    std::set<ARMBasicBlock*> loopBlocks;
    reverseDFS(latch, header, visited, loopBlocks, info);

    // 将搜索到的基本块加入循环
    for (ARMBasicBlock* block : loopBlocks) {
        loop.blocks.insert(block);
    }
}

void ARMControlFlowAnalysis::computeLoopExits(LoopInfo& loop, const ARMControlFlowInfo& info) {
    // 循环出口：循环内基本块的后继中不在循环内的基本块
    for (ARMBasicBlock* block : loop.blocks) {
        const auto& blockInfo = info.getBlockInfo(block);

        for (ARMBasicBlock* succ : blockInfo.successors) {
            if (loop.blocks.find(succ) == loop.blocks.end()) {
                // succ不在循环内，是循环出口
                loop.exits.insert(succ);
            }
        }
    }
}

std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>> ARMControlFlowAnalysis::computeDominators(ARMFunction* func) {
    std::map<ARMBasicBlock*, std::set<ARMBasicBlock*>> dominators;

    if (func->getBasicBlocks().empty()) {
        return dominators;
    }

    ARMBasicBlock* entry = func->getBasicBlocks().front().get();

    // 初始化：入口基本块只被自己支配，其他基本块被所有基本块支配
    dominators[entry].insert(entry);

    std::set<ARMBasicBlock*> allBlocks;
    for (auto& bb : func->getBasicBlocks()) {
        allBlocks.insert(bb.get());
        if (bb.get() != entry) {
            dominators[bb.get()] = allBlocks;
        }
    }

    // 迭代计算支配关系
    bool changed = true;
    while (changed) {
        changed = false;

        for (auto& bb : func->getBasicBlocks()) {
            ARMBasicBlock* block = bb.get();
            if (block == entry) continue;

            // 计算新的支配集合：所有前驱的支配集合的交集，再加上自己
            std::set<ARMBasicBlock*> newDominators;
            bool hasValidPred = false;

            // 找到block的前驱（使用已构建的CFG信息，避免重复计算）
            std::vector<ARMBasicBlock*> predecessors;
            for (auto& predBB : func->getBasicBlocks()) {
                auto predSuccessors = getSuccessors(predBB.get());
                if (std::find(predSuccessors.begin(), predSuccessors.end(), block) != predSuccessors.end()) {
                    predecessors.push_back(predBB.get());
                }
            }

            if (!predecessors.empty()) {
                hasValidPred = true;
                // 初始化为第一个前驱的支配集合
                newDominators = dominators[predecessors[0]];

                // 与其他前驱的支配集合求交集
                for (size_t i = 1; i < predecessors.size(); ++i) {
                    std::set<ARMBasicBlock*> intersection;
                    std::set_intersection(newDominators.begin(), newDominators.end(),
                                        dominators[predecessors[i]].begin(), dominators[predecessors[i]].end(),
                                        std::inserter(intersection, intersection.begin()));
                    newDominators = intersection;
                }
            }

            if (hasValidPred) {
                // 添加自己到支配集合中
                newDominators.insert(block);

                if (newDominators != dominators[block]) {
                    dominators[block] = newDominators;
                    changed = true;
                }
            }
        }
    }

    return dominators;
}

void ARMControlFlowAnalysis::reverseDFS(ARMBasicBlock* start, ARMBasicBlock* end,
                                       std::set<ARMBasicBlock*>& visited, std::set<ARMBasicBlock*>& result,
                                       const ARMControlFlowInfo& info) {
    if (visited.find(start) != visited.end() || start == end) {
        return;
    }

    visited.insert(start);
    result.insert(start);

    // 反向遍历：访问前驱基本块
    const auto& blockInfo = info.getBlockInfo(start);
    for (ARMBasicBlock* pred : blockInfo.predecessors) {
        reverseDFS(pred, end, visited, result, info);
    }
}

void ARMControlFlowAnalysis::printAnalysisResults(ARMFunction* func, const ARMControlFlowInfo& info) {
    Utils::Debug::info("=== ARM控制流分析详细结果 ===");
    Utils::Debug::info("函数: " + func->getName());
    Utils::Debug::info("基本块总数: " + std::to_string(func->getBasicBlocks().size()));

    // 1. 打印基本块的前驱后继关系
    Utils::Debug::info("--- 基本块前驱后继关系 ---");
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = info.getBlockInfo(block);

        std::string predStr = "";
        for (size_t i = 0; i < blockInfo.predecessors.size(); ++i) {
            if (i > 0) predStr += ", ";
            predStr += blockInfo.predecessors[i]->getName();
        }
        if (predStr.empty()) predStr = "无";

        std::string succStr = "";
        for (size_t i = 0; i < blockInfo.successors.size(); ++i) {
            if (i > 0) succStr += ", ";
            succStr += blockInfo.successors[i]->getName();
        }
        if (succStr.empty()) succStr = "无";

        Utils::Debug::info("  " + block->getName() + ":");
        Utils::Debug::info("    前驱: [" + predStr + "]");
        Utils::Debug::info("    后继: [" + succStr + "]");
        Utils::Debug::info("    执行频率: " + std::to_string(blockInfo.executionFrequency));
        Utils::Debug::info("    循环嵌套层级: " + std::to_string(blockInfo.loopNestingLevel));
        Utils::Debug::info("    是否循环头: " + std::string(blockInfo.isLoopHeader ? "是" : "否"));
    }

    // 2. 打印循环信息
    const auto& loops = info.getLoops();
    Utils::Debug::info("--- 循环结构分析 ---");
    Utils::Debug::info("识别到的循环数量: " + std::to_string(loops.size()));

    for (size_t i = 0; i < loops.size(); ++i) {
        const auto& loop = loops[i];
        Utils::Debug::info("  循环 " + std::to_string(i + 1) + ":");
        Utils::Debug::info("    循环头: " + loop->header->getName());
        Utils::Debug::info("    嵌套层级: " + std::to_string(loop->nestingLevel));

        std::string blocksStr = "";
        for (auto it = loop->blocks.begin(); it != loop->blocks.end(); ++it) {
            if (it != loop->blocks.begin()) blocksStr += ", ";
            blocksStr += (*it)->getName();
        }
        Utils::Debug::info("    包含基本块: [" + blocksStr + "]");

        std::string latchesStr = "";
        for (auto it = loop->latches.begin(); it != loop->latches.end(); ++it) {
            if (it != loop->latches.begin()) latchesStr += ", ";
            latchesStr += (*it)->getName();
        }
        Utils::Debug::info("    回边源: [" + latchesStr + "]");

        std::string exitsStr = "";
        for (auto it = loop->exits.begin(); it != loop->exits.end(); ++it) {
            if (it != loop->exits.begin()) exitsStr += ", ";
            exitsStr += (*it)->getName();
        }
        Utils::Debug::info("    出口基本块: [" + exitsStr + "]");

        if (loop->parentLoop) {
            Utils::Debug::info("    父循环头: " + loop->parentLoop->header->getName());
        } else {
            Utils::Debug::info("    父循环: 无");
        }
    }

    // 3. 打印循环嵌套层级统计
    Utils::Debug::info("--- 循环嵌套层级统计 ---");
    std::map<int, int> nestingLevelCount;
    for (auto& bb : func->getBasicBlocks()) {
        const auto& blockInfo = info.getBlockInfo(bb.get());
        nestingLevelCount[blockInfo.loopNestingLevel]++;
    }

    for (const auto& pair : nestingLevelCount) {
        Utils::Debug::info("  嵌套层级 " + std::to_string(pair.first) + ": " +
                          std::to_string(pair.second) + " 个基本块");
    }

    Utils::Debug::info("=== 控制流分析结果输出完成 ===");
}

void ARMControlFlowAnalysis::buildLabelMap(ARMFunction* func) {
    labelToBlockMap_.clear();
    for (auto& bb : func->getBasicBlocks()) {
        labelToBlockMap_[bb->getName()] = bb.get();
    }
}

ARMBasicBlock* ARMControlFlowAnalysis::findBlockByLabel(const std::string& label) {
    auto it = labelToBlockMap_.find(label);
    return (it != labelToBlockMap_.end()) ? it->second : nullptr;
}

ARMBasicBlock* ARMControlFlowAnalysis::getNextBlock(ARMBasicBlock* block, ARMFunction* func) {
    auto& blocks = func->getBasicBlocks();
    auto it = std::find_if(blocks.begin(), blocks.end(),
                         [block](const std::unique_ptr<ARMBasicBlock>& bb) {
                             return bb.get() == block;
                         });

    if (it != blocks.end() && std::next(it) != blocks.end()) {
        return std::next(it)->get();
    }
    return nullptr;
}

void ARMControlFlowAnalysis::invalidateCache() {
    successorCache_.clear();
    labelToBlockMap_.clear();
    cacheBuilt_ = false;
}

} // namespace Analysis
} // namespace ARM
} // namespace Target
