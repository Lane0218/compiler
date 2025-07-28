/**
 * @file ARMRegisterAllocator.cpp
 * @brief 重构后的ARM寄存器分配器实现
 */

#include "passes/ARMRegisterAllocator.h"
#include "ARM.h"
#include "Debug.h"
#include <algorithm>

namespace Target {
namespace ARM {

ARMRegisterAllocator::ARMRegisterAllocator() 
    : spillSlotOffset(0), totalVirtualRegs(0), successfullyAllocated(0), spilledRegs(0) {
    
    // 初始化分析器
    cfAnalyzer = std::make_unique<Analysis::ARMControlFlowAnalysis>();
    livenessAnalyzer = std::make_unique<Analysis::ARMLivenessAnalysis>();
    
    // 初始化可用寄存器
    initializeAvailableRegisters();
}

bool ARMRegisterAllocator::runOnFunction(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMRegisterAllocator: 空函数指针");
        return false;
    }

    Utils::Debug::debug("开始为函数 " + func->getName() + " 分配寄存器");

    // 设置当前函数
    currentFunc = func;

    // 重置状态
    interferenceGraph.clear();
    colorMapping.clear();
    spilledVRegs.clear();
    crossCallLiveVRegs.clear();
    spillSlotOffset = 0;
    totalVirtualRegs = 0;
    successfullyAllocated = 0;
    spilledRegs = 0;
    
    // 1. 控制流分析
    auto cfInfo = performControlFlowAnalysis(func);
    if (!cfInfo) {
        Utils::Debug::error("控制流分析失败");
        return false;
    }
    
    // 2. 活跃性分析
    auto livenessInfo = performLivenessAnalysis(func, *cfInfo);
    if (!livenessInfo) {
        Utils::Debug::error("活跃性分析失败");
        return false;
    }
    
    // 3. 寄存器分配（支持溢出处理）
    int maxAttempts = 100; // 增加最大尝试次数，支持更多溢出（处理极端复杂函数）
    int attempt = 1;
    bool success = false;

    while (attempt <= maxAttempts && !success) {
        Utils::Debug::debug("寄存器分配尝试 " + std::to_string(attempt));

        success = performRegisterAllocation(func, *livenessInfo, *cfInfo);

        if (!success) {
            // 分配失败，处理溢出
            if (!spilledVRegs.empty()) {
                // 参考旧实现：只处理一个溢出寄存器
                int spilledVReg = *spilledVRegs.begin();
                Utils::Debug::debug("寄存器分配失败：溢出虚拟寄存器 v" + std::to_string(spilledVReg - 100));

                // 处理单个溢出寄存器
                handleSpill(func, spilledVReg);

                // 重新分析活跃性信息（因为插入了新指令）
                Analysis::ARMLivenessAnalysis livenessAnalysis;
                livenessInfo = livenessAnalysis.analyze(func, *cfInfo);

                // 重新分析控制流信息
                Analysis::ARMControlFlowAnalysis cfAnalysis;
                cfInfo = cfAnalysis.analyze(func);

                // 准备下一轮分配
                attempt++;
            } else {
                Utils::Debug::error("寄存器分配失败但没有溢出候选");
                return false;
            }
        }
    }

    if (!success) {
        Utils::Debug::error("寄存器分配达到最大尝试次数 " + std::to_string(maxAttempts) + "，分配失败");
        return false;
    }

    // 分配成功
    rewriteFunction(func);

    // 收集使用的callee-saved寄存器信息
    collectUsedCalleeSavedRegisters(func);

    Utils::Debug::debug("函数 " + func->getName() + " 寄存器分配成功");
    Utils::Debug::debug("统计: 总虚拟寄存器=" + std::to_string(totalVirtualRegs) +
                      ", 成功分配=" + std::to_string(successfullyAllocated) +
                      ", 溢出=" + std::to_string(spilledRegs));
    return true;
}

std::unique_ptr<Analysis::ARMControlFlowInfo> ARMRegisterAllocator::performControlFlowAnalysis(ARMFunction* func) {
    Utils::Debug::debug("执行控制流分析");
    return cfAnalyzer->analyze(func);
}

std::unique_ptr<Analysis::ARMLivenessInfo> ARMRegisterAllocator::performLivenessAnalysis(
    ARMFunction* func, const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("执行活跃性分析");
    return livenessAnalyzer->analyze(func, cfInfo);
}

bool ARMRegisterAllocator::performRegisterAllocation(ARMFunction* func,
                                                    const Analysis::ARMLivenessInfo& livenessInfo,
                                                    const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("执行寄存器分配");

    // 1. 构建干涉图
    buildInterferenceGraph(func, livenessInfo, cfInfo);

    // 2. 获取所有需要分配的虚拟寄存器（包括临时寄存器）
    std::set<int> allVirtualRegs = collectAllVirtualRegisters(func);
    std::set<int> virtualRegs;

    // 排除已经溢出的寄存器
    for (int vreg : allVirtualRegs) {
        if (currentFunc->spilledRegs.count(vreg) == 0) {
            virtualRegs.insert(vreg);
        }
    }

    totalVirtualRegs = allVirtualRegs.size();

    Utils::Debug::debug("总虚拟寄存器: " + std::to_string(allVirtualRegs.size()) +
                       ", 需要分配: " + std::to_string(virtualRegs.size()) +
                       ", 已溢出: " + std::to_string(currentFunc->spilledRegs.size()));
    
    // 3. 图着色
    if (colorGraph(virtualRegs)) {
        successfullyAllocated = colorMapping.size();
        return true;
    }

    return false;
}

std::set<int> ARMRegisterAllocator::collectAllVirtualRegisters(ARMFunction* func) {
    std::set<int> allVirtualRegs;

    Utils::Debug::debug("收集所有虚拟寄存器（包括临时寄存器）");

    // 遍历所有基本块和指令，收集虚拟寄存器
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查所有操作数
            for (const auto& operand : armInst->getOperands()) {
                if (operand.isVirtualRegister()) {
                    int vreg = operand.getValue();
                    if (vreg >= 100) { // 只处理虚拟寄存器
                        allVirtualRegs.insert(vreg);
                    }
                } else if (operand.isMemory()) {
                    int baseReg = operand.getValue();
                    if (baseReg >= 100) { // 虚拟寄存器作为基址寄存器
                        allVirtualRegs.insert(baseReg);
                    }
                }
            }
        }
    }

    Utils::Debug::debug("收集到 " + std::to_string(allVirtualRegs.size()) + " 个虚拟寄存器");

    // 调试：打印所有收集到的虚拟寄存器
    if (Utils::Debug::shouldPrint(Utils::DebugLevel::VERBOSE)) {
        std::string regList = "";
        for (int vreg : allVirtualRegs) {
            regList += "vreg" + std::to_string(vreg) + " ";
        }
        Utils::Debug::verbose("收集到的虚拟寄存器: " + regList);
    }

    return allVirtualRegs;
}

void ARMRegisterAllocator::buildInterferenceGraph(ARMFunction* func,
                                                 const Analysis::ARMLivenessInfo& livenessInfo,
                                                 const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("构建干涉图");

    interferenceGraph.clear();

    // 1. 基于活跃性分析添加标准干涉边
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = livenessInfo.getBlockInfo(block);
        addStandardInterferences(block, blockInfo);
    }

    // 2. 添加临时寄存器的干涉边
    addTemporaryRegisterInterferences(func, livenessInfo);

    // 3. 添加循环相关的干涉边
    addLoopInterferences(cfInfo, livenessInfo);

    // 统计干涉图信息
    int totalEdges = 0;
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        totalEdges += neighbors.size();
    }
    totalEdges /= 2; // 每条边被计算了两次

    Utils::Debug::debug("干涉图构建完成: " + std::to_string(interferenceGraph.size()) +
                      " 个节点, " + std::to_string(totalEdges) + " 条边");

    // 调试：打印干涉图的详细信息
    Utils::Debug::verbose("=== 干涉图详细信息 ===");
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        if (!neighbors.empty()) {
            std::string neighborsStr = "";
            for (int neighbor : neighbors) {
                neighborsStr += "vreg" + std::to_string(neighbor) + " ";
            }
            Utils::Debug::verbose("vreg" + std::to_string(vreg) + " -> [" + neighborsStr + "]");
        }
    }
}

void ARMRegisterAllocator::addStandardInterferences(ARMBasicBlock* block,
                                                   const Analysis::BlockLivenessInfo& blockInfo) {
    // 在基本块出口处同时活跃的变量之间添加干涉边
    const auto& liveOut = blockInfo.liveOut;

    for (auto it1 = liveOut.begin(); it1 != liveOut.end(); ++it1) {
        for (auto it2 = std::next(it1); it2 != liveOut.end(); ++it2) {
            addInterference(*it1, *it2);
        }
    }

    // 增强的指令级干涉边构建：计算每条指令的精确活跃性
    const auto& instructions = block->getInstructions();
    int numInstructions = instructions.size();

    if (numInstructions == 0) return;

    // 计算每条指令的活跃性信息
    std::vector<std::set<int>> instructionLiveIn(numInstructions);
    std::vector<std::set<int>> instructionLiveOut(numInstructions);

    // 从基本块出口开始，反向计算每条指令的活跃性
    std::set<int> currentLive = blockInfo.liveOut;

    for (int i = numInstructions - 1; i >= 0; --i) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

        // 指令执行后的活跃变量
        instructionLiveOut[i] = currentLive;

        std::set<int> defs, uses;
        livenessAnalyzer->computeDefUse(armInst, defs, uses);

        // 计算指令执行前的活跃变量：(liveOut - defs) ∪ uses
        std::set<int> newLive = currentLive;

        // 处理函数调用指令
        if (armInst->getType() == ARMInstrType::BL) {
            // 标记跨函数调用存活的虚拟寄存器
            markCrossCallLiveRegisters(armInst, currentLive);
        }

        // 移除被定义的变量
        for (int def : defs) {
            if (def >= 100) {
                newLive.erase(def);
            }
        }

        // 添加被使用的变量
        for (int use : uses) {
            if (use >= 100) {
                newLive.insert(use);
            }
        }

        instructionLiveIn[i] = newLive;
        currentLive = newLive;
    }

    // 为每条指令添加干涉边
    for (int i = 0; i < numInstructions; ++i) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

        std::set<int> defs, uses;
        livenessAnalyzer->computeDefUse(armInst, defs, uses);

        // 为每个被定义的变量添加干涉边
        for (int def : defs) {
            if (def >= 100) {
                // def与指令执行前活跃的变量冲突（除了它自己）
                for (int liveVar : instructionLiveIn[i]) {
                    if (liveVar != def) {
                        addInterference(def, liveVar);
                    }
                }

                // def与指令执行后活跃的变量冲突（除了它自己）
                for (int liveVar : instructionLiveOut[i]) {
                    if (liveVar != def) {
                        addInterference(def, liveVar);
                    }
                }

                // 同一指令中定义的变量互相冲突
                for (int otherDef : defs) {
                    if (otherDef != def && otherDef >= 100) {
                        addInterference(def, otherDef);
                    }
                }
            }
        }
    }
}

void ARMRegisterAllocator::markCrossCallLiveRegisters(ARMInstruction* callInst,
                                                     const std::set<int>& liveVRegs) {
    if (!callInst || callInst->getType() != ARMInstrType::BL) {
        return;
    }

    Utils::Debug::verbose("标记跨函数调用存活寄存器: " + std::to_string(liveVRegs.size()) + " 个活跃虚拟寄存器");

    // 将所有在函数调用时活跃的虚拟寄存器标记为跨函数调用存活
    for (int vreg : liveVRegs) {
        if (vreg >= 100) { // 只处理正常的虚拟寄存器
            crossCallLiveVRegs.insert(vreg);
            Utils::Debug::verbose("标记跨函数调用存活: vreg" + std::to_string(vreg));
        }
    }
}

bool ARMRegisterAllocator::isCrossCallLive(int vreg) const {
    return crossCallLiveVRegs.find(vreg) != crossCallLiveVRegs.end();
}

void ARMRegisterAllocator::collectUsedCalleeSavedRegisters(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::debug("收集函数 " + func->getName() + " 使用的callee-saved寄存器");

    // 清空之前的记录
    func->usedCalleesaved.clear();

    // 遍历colorMapping，找出使用的callee-saved寄存器
    for (const auto& [vreg, physReg] : colorMapping) {
        int regNum = static_cast<int>(physReg);

        // 检查是否为callee-saved寄存器 (X19-X28对应19-28)
        if (regNum >= 19 && regNum <= 28) {
            func->usedCalleesaved.insert(physReg);
            Utils::Debug::verbose("发现使用的callee-saved寄存器: vreg" + std::to_string(vreg) +
                                " -> x" + std::to_string(regNum));
        }
    }

    Utils::Debug::debug("函数 " + func->getName() + " 使用了 " +
                       std::to_string(func->usedCalleesaved.size()) + " 个callee-saved寄存器");
}

void ARMRegisterAllocator::addTemporaryRegisterInterferences(ARMFunction* func,
                                                           const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("添加临时寄存器干涉边（指令级别分析）");

    // 遍历所有基本块，进行指令级别的生命周期分析
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = livenessInfo.getBlockInfo(block);

        // 计算指令级别的活跃变量
        std::vector<std::set<int>> instructionLiveIn, instructionLiveOut;
        computeInstructionLevelLiveness(block, blockInfo, instructionLiveIn, instructionLiveOut);

        // 遍历基本块中的所有指令
        auto& instructions = block->getInstructions();
        for (size_t i = 0; i < instructions.size(); ++i) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

            std::set<int> defs, uses;
            // 使用活跃性分析器计算def/use
            livenessAnalyzer->computeDefUse(armInst, defs, uses);

            // 为临时寄存器添加精确的干涉边
            for (int def : defs) {
                if (def >= 2000) { // 临时寄存器（从2000开始）
                    Utils::Debug::verbose("处理临时寄存器 vreg" + std::to_string(def) +
                                        " 在指令 " + std::to_string(i) + " 的干涉边");

                    // 临时寄存器与指令执行前活跃的变量冲突
                    for (int liveVar : instructionLiveIn[i]) {
                        if (liveVar != def && liveVar >= 100) {
                            addInterference(def, liveVar);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(liveVar) + " (指令前活跃)");
                        }
                    }

                    // 临时寄存器与指令执行后活跃的变量冲突
                    for (int liveVar : instructionLiveOut[i]) {
                        if (liveVar != def && liveVar >= 100) {
                            addInterference(def, liveVar);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(liveVar) + " (指令后活跃)");
                        }
                    }

                    // 临时寄存器与同一指令中的其他def/use冲突
                    for (int otherReg : defs) {
                        if (otherReg != def && otherReg >= 100) {
                            addInterference(def, otherReg);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(otherReg) + " (同指令def)");
                        }
                    }

                    for (int otherReg : uses) {
                        if (otherReg != def && otherReg >= 100) {
                            addInterference(def, otherReg);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(otherReg) + " (同指令use)");
                        }
                    }
                }
            }
        }
    }
}

void ARMRegisterAllocator::computeInstructionLevelLiveness(ARMBasicBlock* block,
                                                         const Analysis::BlockLivenessInfo& blockInfo,
                                                         std::vector<std::set<int>>& instructionLiveIn,
                                                         std::vector<std::set<int>>& instructionLiveOut) {
    auto& instructions = block->getInstructions();
    size_t numInstructions = instructions.size();

    instructionLiveIn.resize(numInstructions);
    instructionLiveOut.resize(numInstructions);

    // 从后往前计算每条指令的活跃变量
    std::set<int> currentLive = blockInfo.liveOut;

    for (int i = numInstructions - 1; i >= 0; --i) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

        // 指令执行后的活跃变量
        instructionLiveOut[i] = currentLive;

        std::set<int> defs, uses;
        livenessAnalyzer->computeDefUse(armInst, defs, uses);

        // 计算指令执行前的活跃变量：(liveOut - defs) ∪ uses
        std::set<int> newLive = currentLive;

        // 移除被定义的变量
        for (int def : defs) {
            if (def >= 100) {
                newLive.erase(def);
            }
        }

        // 添加被使用的变量
        for (int use : uses) {
            if (use >= 100) {
                newLive.insert(use);
            }
        }

        instructionLiveIn[i] = newLive;
        currentLive = newLive;

        Utils::Debug::verbose("指令 " + std::to_string(i) + " liveIn: " +
                            setToString(instructionLiveIn[i]) +
                            ", liveOut: " + setToString(instructionLiveOut[i]));
    }
}

std::string ARMRegisterAllocator::setToString(const std::set<int>& regSet) {
    std::string result = "";
    for (int reg : regSet) {
        if (!result.empty()) result += " ";
        result += "vreg" + std::to_string(reg);
    }
    return result;
}

void ARMRegisterAllocator::addLoopInterferences(const Analysis::ARMControlFlowInfo& cfInfo,
                                               const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("添加循环相关干涉边");
    
    // 对每个循环进行处理
    for (const auto& loop : cfInfo.getLoops()) {
        // 收集循环中定义和使用的变量
        std::set<int> loopVars;
        
        for (ARMBasicBlock* block : loop->blocks) {
            const auto& blockInfo = livenessInfo.getBlockInfo(block);
            loopVars.insert(blockInfo.defs.begin(), blockInfo.defs.end());
            loopVars.insert(blockInfo.uses.begin(), blockInfo.uses.end());
        }
        
        // 循环变量之间可能需要额外的干涉边
        // 这里采用保守策略：如果两个变量都在循环中活跃，且一个在循环头定义，另一个在循环体中使用
        ARMBasicBlock* header = loop->header;
        const auto& headerInfo = livenessInfo.getBlockInfo(header);
        
        for (int headerDef : headerInfo.defs) {
            for (ARMBasicBlock* block : loop->blocks) {
                if (block == header) continue;
                
                const auto& blockInfo = livenessInfo.getBlockInfo(block);
                for (int blockUse : blockInfo.uses) {
                    if (headerDef != blockUse) {
                        addInterference(headerDef, blockUse);
                    }
                }
            }
        }
    }
}

void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    if (vreg1 == vreg2 || vreg1 < 100 || vreg2 < 100) {
        return; // 忽略物理寄存器和自干涉
    }

    // 跳过已溢出的寄存器
    if (currentFunc->spilledRegs.count(vreg1) > 0 || currentFunc->spilledRegs.count(vreg2) > 0) {
        return; // 已溢出的寄存器不参与干涉图构建
    }

    interferenceGraph[vreg1].insert(vreg2);
    interferenceGraph[vreg2].insert(vreg1);

    // 调试：验证干涉边是否真的被添加
    Utils::Debug::verbose("干涉边已添加到图中: vreg" + std::to_string(vreg1) +
                         " <-> vreg" + std::to_string(vreg2) +
                         " (图中度数: " + std::to_string(interferenceGraph[vreg1].size()) +
                         ", " + std::to_string(interferenceGraph[vreg2].size()) + ")");
}

void ARMRegisterAllocator::initializeAvailableRegisters() {
    // 初始化可用的通用寄存器，遵循ARM64调用约定
    availableGPRegisters = {
        // 临时寄存器 (X9-X15) - 调用者保存，适合短期使用
        ::ARM::Register::X9, ::ARM::Register::X10, ::ARM::Register::X11, ::ARM::Register::X12,
        ::ARM::Register::X13, ::ARM::Register::X14, ::ARM::Register::X15,
        // 被调用者保存寄存器 (X19-X28) - 适合局部变量，跨函数调用保持
        ::ARM::Register::X19, ::ARM::Register::X20, ::ARM::Register::X21, ::ARM::Register::X22,
        ::ARM::Register::X23, ::ARM::Register::X24, ::ARM::Register::X25, ::ARM::Register::X26,
        ::ARM::Register::X27, ::ARM::Register::X28
    };

    // 注意：遵循ARM64调用约定，避开以下寄存器：
    // - X0-X7: 参数传递和返回值寄存器
    // - X8: 间接结果寄存器
    // - X16-X18: 平台专用寄存器，不应在编译器中使用
    // - X29(FP): 帧指针
    // - X30(LR): 链接寄存器
    // - X31(SP): 栈指针

    Utils::Debug::debug("初始化了 " + std::to_string(availableGPRegisters.size()) +
                       " 个可用寄存器，遵循ARM64调用约定");
}

int ARMRegisterAllocator::getNumColors() const {
    return availableGPRegisters.size();
}

bool ARMRegisterAllocator::colorGraph(const std::set<int>& virtualRegs) {
    Utils::Debug::debug("开始图着色");

    // 注意：不要清空colorMapping，因为溢出候选的颜色映射需要保留
    spilledVRegs.clear();

    // 1. 简化阶段
    std::stack<int> simplifyStack;
    std::set<int> spillCandidates = simplify(virtualRegs, simplifyStack);

    // 2. 选择阶段
    if (!select(simplifyStack, spillCandidates)) {
        return false; // 需要溢出
    }

    Utils::Debug::debug("图着色成功，分配了 " + std::to_string(colorMapping.size()) + " 个寄存器");
    return true;
}

std::set<int> ARMRegisterAllocator::simplify(const std::set<int>& virtualRegs, std::stack<int>& simplifyStack) {
    std::set<int> remaining = virtualRegs;
    std::set<int> spillCandidates;

    bool changed = true;
    while (changed) {
        changed = false;

        // 查找度数 < K 的节点
        for (auto it = remaining.begin(); it != remaining.end(); ) {
            int vreg = *it;

            // 计算当前度数（只考虑剩余节点中的邻居）
            int currentDegree = 0;
            auto graphIt = interferenceGraph.find(vreg);
            if (graphIt != interferenceGraph.end()) {
                const auto& neighbors = graphIt->second;
                for (int neighbor : neighbors) {
                    if (remaining.find(neighbor) != remaining.end()) {
                        currentDegree++;
                    }
                }
            }
            // 如果寄存器不在干涉图中，度数为0，可以直接分配

            if (currentDegree < getNumColors()) {
                // 度数小于K，可以安全移除
                simplifyStack.push(vreg);
                it = remaining.erase(it);
                changed = true;

                Utils::Debug::verbose("移除低度数节点 v" + std::to_string(vreg - 100) +
                                    " (度数=" + std::to_string(currentDegree) + ")");
            } else {
                ++it;
            }
        }
    }

    // 剩余的节点是潜在的溢出候选
    spillCandidates = remaining;

    if (!spillCandidates.empty()) {
        Utils::Debug::debug("发现 " + std::to_string(spillCandidates.size()) + " 个高度数节点");
    }

    return spillCandidates;
}

bool ARMRegisterAllocator::select(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates) {
    // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
    while (!simplifyStack.empty()) {
        int vreg = simplifyStack.top();
        simplifyStack.pop();

        std::set<int> usedColors = getUsedColorIndices(vreg);

        // 调试：打印已使用的颜色索引
        std::string usedColorsStr = "";
        for (int color : usedColors) {
            usedColorsStr += std::to_string(color) + " ";
        }
        Utils::Debug::verbose("寄存器 v" + std::to_string(vreg - 100) +
                             " 的冲突颜色索引: [" + usedColorsStr + "]");

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
            for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的寄存器 v" + std::to_string(vreg - 100) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 7; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的寄存器 v" + std::to_string(vreg - 100) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        if (assignedColorIndex == -1) {
            // 这不应该发生，因为这些节点的度数 < K
            Utils::Debug::error("无法为低度数节点 v" + std::to_string(vreg - 100) + " 分配颜色");
            return false;
        }

        // 将颜色索引映射到物理寄存器
        ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
        colorMapping[vreg] = physReg;
        Utils::Debug::verbose("为寄存器 v" + std::to_string(vreg - 100) +
                            " 分配颜色 " + std::to_string(assignedColorIndex));
    }

    // 然后尝试为溢出候选分配颜色
    for (int vreg : spillCandidates) {
        // 跳过已经溢出的寄存器
        if (currentFunc->spilledRegs.count(vreg) > 0) {
            Utils::Debug::debug("跳过已溢出的寄存器 v" + std::to_string(vreg - 100));
            continue;
        }

        std::set<int> usedColors = getUsedColorIndices(vreg);

        // 调试：打印已使用的颜色索引
        std::string usedColorsStr = "";
        for (int color : usedColors) {
            usedColorsStr += std::to_string(color) + " ";
        }
        Utils::Debug::verbose("溢出候选 v" + std::to_string(vreg - 100) +
                             " 的冲突颜色索引: [" + usedColorsStr + "]");

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
            for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的溢出候选 v" + std::to_string(vreg - 100) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 7; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的溢出候选 v" + std::to_string(vreg - 100) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        if (assignedColorIndex == -1) {
            // 无法分配颜色，需要溢出
            spilledVRegs.insert(vreg);
            Utils::Debug::debug("选择虚拟寄存器 v" + std::to_string(vreg - 100) + " 进行溢出");
            Utils::Debug::debug("寄存器 v" + std::to_string(vreg - 100) + " 需要溢出");
        } else {
            // 将颜色索引映射到物理寄存器
            ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
            colorMapping[vreg] = physReg;
            Utils::Debug::verbose("为寄存器 v" + std::to_string(vreg - 100) +
                                " 分配颜色 " + std::to_string(assignedColorIndex));
        }
    }

    // 如果有溢出，返回失败
    if (!spilledVRegs.empty()) {
        return false;
    }

    return true;
}

int ARMRegisterAllocator::getDegree(int vreg) const {
    auto it = interferenceGraph.find(vreg);
    return (it != interferenceGraph.end()) ? it->second.size() : 0;
}

std::set<::ARM::Register> ARMRegisterAllocator::getUsedColors(int vreg) const {
    std::set<::ARM::Register> usedColors;

    auto it = interferenceGraph.find(vreg);
    if (it != interferenceGraph.end()) {
        for (int neighbor : it->second) {
            auto colorIt = colorMapping.find(neighbor);
            if (colorIt != colorMapping.end()) {
                usedColors.insert(colorIt->second);
            }
        }
    }

    return usedColors;
}

std::set<int> ARMRegisterAllocator::getUsedColorIndices(int vreg) const {
    std::set<int> usedColorIndices;

    auto it = interferenceGraph.find(vreg);
    if (it != interferenceGraph.end()) {
        for (int neighbor : it->second) {
            auto colorIt = colorMapping.find(neighbor);
            if (colorIt != colorMapping.end()) {
                // 找到物理寄存器对应的颜色索引
                ::ARM::Register physReg = colorIt->second;
                for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i) {
                    if (availableGPRegisters[i] == physReg) {
                        usedColorIndices.insert(i);
                        break;
                    }
                }
            }
        }
    }

    return usedColorIndices;
}

void ARMRegisterAllocator::handleSpill(ARMFunction* func, int spilledVReg) {
    Utils::Debug::debug("处理溢出寄存器 v" + std::to_string(spilledVReg - 100));

    // 参考旧实现的正确溢出处理逻辑
    // 1. 为溢出寄存器分配栈空间
    int size = 8; // 假设所有寄存器溢出使用8字节
    int alignedSize = (size + 7) & ~7;
    spillSlotOffset += alignedSize;
    int offset = -spillSlotOffset;

    // 2. 记录溢出寄存器
    func->spilledRegs.insert(spilledVReg);

    // 3. 插入load/store指令（参考旧实现的正确逻辑）
    insertSpillInstructions(func, spilledVReg, offset);

    this->spilledRegs++;

    Utils::Debug::debug("溢出寄存器 v" + std::to_string(spilledVReg - 100) +
                       " 分配栈偏移 " + std::to_string(offset));

    // 标记此虚拟寄存器已处理，从溢出集合中移除
    spilledVRegs.erase(spilledVReg);
}

void ARMRegisterAllocator::analyzeDefUse(ARMInstruction* inst, std::map<int,int>& defs, std::map<int,int>& uses) {
    defs.clear();
    uses.clear();

    if (!inst) return;

    // 参考旧实现的cmpdefUse逻辑
    std::set<int> specialPhysicalRegs = {19, 20, 29};

    ::ARM::Opcode type = inst->getType();

    switch (type) {
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCVT:
        case ::ARM::Opcode::FCVTZS:
            // 第一个操作数是定义
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum] = 0;
                    }
                }
            }

            // 其余操作数是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            // 所有操作数都是使用
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        default:
            // 对于其他指令，保守处理：假设第一个操作数是定义，其余是使用
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum] = 0;
                    }
                }
            }

            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;
    }
}

void ARMRegisterAllocator::insertSpillInstructions(ARMFunction* func, int vreg, int stackOffset) {
    Utils::Debug::debug("为虚拟寄存器 vreg" + std::to_string(vreg) +
                       " 插入溢出指令，栈偏移: " + std::to_string(stackOffset));

    // 选择临时寄存器用于溢出操作
    // 使用w14/x14作为临时寄存器（通常不会与其他寄存器冲突）
    const int TEMP_REG = 14;

    // 遍历所有基本块
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

        // 遍历基本块中的所有指令
        for (auto& inst : bb->getInstructions()) {
            if (!inst) continue;

            std::map<int,int> defs, uses;
            analyzeDefUse(inst.get(), defs, uses);

            // 如果指令使用了溢出寄存器，在指令前插入LDR
            if (uses.count(vreg) > 0) {
                // 获取原始操作数的类型信息
                ARMOperand originalOp = inst->getOperand(uses[vreg]);
                ARMRegType regType = originalOp.getRegType();

                // 创建临时寄存器操作数（使用物理寄存器）
                ARMOperand tempRegOp = ARMOperand::createRegister(TEMP_REG, false, regType);

                // 检查栈偏移是否超出立即数范围（ARM64 LDR/STR立即数范围：-256到+255）
                if (stackOffset < -255 || stackOffset > 255) {
                    // 使用寄存器间接寻址：直接计算最终地址
                    // add x16, x29, #stackOffset (如果stackOffset在ADD立即数范围内)
                    // 或者使用SUB指令处理负偏移
                    // ldr w14, [x16]

                    ARMOperand addrRegOp = ARMOperand::createRegister(16, false, ARMRegType::ADDR); // x16作为地址寄存器
                    ARMOperand frameRegOp = ARMOperand::createRegister(29, false, ARMRegType::ADDR); // x29帧指针

                    if (stackOffset < 0 && stackOffset >= -4095) {
                        // 使用SUB指令处理负偏移（ARM64 SUB立即数范围：0到4095）
                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                        subInst->addOperand(addrRegOp);  // 目标：x16
                        subInst->addOperand(frameRegOp); // x29帧指针
                        ARMOperand absOffsetOp = ARMOperand::createImmediate(-stackOffset); // 转为正数
                        subInst->addOperand(absOffsetOp);
                        newInstructions.push_back(std::move(subInst));
                    } else if (stackOffset > 0 && stackOffset <= 4095) {
                        // 使用ADD指令处理正偏移
                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                        addInst->addOperand(addrRegOp);  // 目标：x16
                        addInst->addOperand(frameRegOp); // x29帧指针
                        ARMOperand offsetOp = ARMOperand::createImmediate(stackOffset);
                        addInst->addOperand(offsetOp);
                        newInstructions.push_back(std::move(addInst));
                    } else {
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        if(stackOffset>0&&stackOffset<=0x0FFFF)
                        {
                            auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                            auto immOprd=ARMOperand::createImmediate(stackOffset);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertMovInst->addOperand(tempReg2);
                            insertMovInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertMovInst));
                            addInst->addOperand(tempReg2);
                        }
                        else
                        {
                            auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                            auto immOprd=ARMOperand::createLargeImmediate(stackOffset);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertLdrInst->addOperand(tempReg2);
                            insertLdrInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertLdrInst));
                            addInst->addOperand(tempReg2);
                        }
                        newInstructions.push_back(std::move(addInst));
                    }

                    auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                    ldrInst->addOperand(tempRegOp);  // 使用临时物理寄存器
                    ARMOperand indirectMemOp = ARMOperand::createMemory(16, 0); // [x16, #0]
                    ldrInst->addOperand(indirectMemOp);
                    newInstructions.push_back(std::move(ldrInst));
                } else {
                    // 栈偏移在立即数范围内，使用直接寻址
                    ARMOperand memOp = ARMOperand::createMemory(29, stackOffset); // X29是帧指针
                    auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                    ldrInst->addOperand(tempRegOp);  // 使用临时物理寄存器
                    ldrInst->addOperand(memOp);
                    newInstructions.push_back(std::move(ldrInst));
                }

                Utils::Debug::verbose("插入LDR指令：从栈偏移 " + std::to_string(stackOffset) +
                                    " 加载到临时寄存器 " + std::string(regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(TEMP_REG));

                Utils::Debug::verbose("修改原始指令操作数：vreg" + std::to_string(vreg - 100) +
                                    " -> " + std::string(regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(TEMP_REG));
            }

            // 在复制指令之前，先修改所有相关的操作数
            if (uses.count(vreg) > 0) {
                // 获取原始操作数的类型信息
                ARMOperand originalOp = inst->getOperand(uses[vreg]);
                ARMRegType regType = originalOp.getRegType();

                // 创建临时寄存器操作数（使用物理寄存器）
                ARMOperand tempRegOp = ARMOperand::createRegister(TEMP_REG, false, regType);

                // 修改原始指令中的操作数，使用临时寄存器
                inst->getOperand(uses[vreg]) = tempRegOp;

                Utils::Debug::verbose("修改原始指令中的使用操作数：vreg" + std::to_string(vreg) +
                                    " -> " + std::string(regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(TEMP_REG));
            }

            if (defs.count(vreg) > 0) {
                // 获取原始操作数的类型信息
                ARMOperand originalOp = inst->getOperand(defs[vreg]);
                ARMRegType regType = originalOp.getRegType();

                // 创建临时寄存器操作数（使用物理寄存器）
                ARMOperand tempRegOp = ARMOperand::createRegister(TEMP_REG, false, regType);

                // 修改原始指令中的操作数，使用临时寄存器
                inst->getOperand(defs[vreg]) = tempRegOp;

                Utils::Debug::verbose("修改原始指令中的定义操作数：vreg" + std::to_string(vreg) +
                                    " -> " + std::string(regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(TEMP_REG));
            }

            // 复制原始指令（现在使用修改后的操作数）
            auto insertInst = std::make_unique<ARMInstruction>(inst->getType());
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto op = inst->getOperand(i);
                insertInst->addOperand(op);
            }
            insertInst->setCondition(inst->getCondition());
            newInstructions.push_back(std::move(insertInst));

            // 如果指令定义了溢出寄存器，在指令后插入STR
            if (defs.count(vreg) > 0) {
                // 获取原始操作数的类型信息（注意：这里需要使用临时寄存器的类型）
                ARMOperand originalOp = inst->getOperand(defs[vreg]);
                ARMRegType regType = originalOp.getRegType();

                // 创建临时寄存器操作数（使用物理寄存器）
                ARMOperand tempRegOp = ARMOperand::createRegister(TEMP_REG, false, regType);

                // 检查栈偏移是否超出立即数范围（ARM64 LDR/STR立即数范围：-256到+255）
                if (stackOffset < -255 || stackOffset > 255) {
                    // 使用寄存器间接寻址：直接计算最终地址
                    // add x16, x29, #stackOffset (如果stackOffset在ADD立即数范围内)
                    // 或者使用SUB指令处理负偏移
                    // str w14, [x16]

                    ARMOperand addrRegOp = ARMOperand::createRegister(16, false, ARMRegType::ADDR); // x16作为地址寄存器
                    ARMOperand frameRegOp = ARMOperand::createRegister(29, false, ARMRegType::ADDR); // x29帧指针

                    if (stackOffset < 0 && stackOffset >= -4095) {
                        // 使用SUB指令处理负偏移（ARM64 SUB立即数范围：0到4095）
                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                        subInst->addOperand(addrRegOp);  // 目标：x16
                        subInst->addOperand(frameRegOp); // x29帧指针
                        ARMOperand absOffsetOp = ARMOperand::createImmediate(-stackOffset); // 转为正数
                        subInst->addOperand(absOffsetOp);
                        newInstructions.push_back(std::move(subInst));
                    } else if (stackOffset > 0 && stackOffset <= 4095) {
                        // 使用ADD指令处理正偏移
                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                        addInst->addOperand(addrRegOp);  // 目标：x16
                        addInst->addOperand(frameRegOp); // x29帧指针
                        ARMOperand offsetOp = ARMOperand::createImmediate(stackOffset);
                        addInst->addOperand(offsetOp);
                        newInstructions.push_back(std::move(addInst));
                    } else {
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        if(stackOffset>0&&stackOffset<=0x0FFFF)
                        {
                            auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                            auto immOprd=ARMOperand::createImmediate(stackOffset);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertMovInst->addOperand(tempReg2);
                            insertMovInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertMovInst));
                            addInst->addOperand(tempReg2);
                        }
                        else
                        {
                            auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                            auto immOprd=ARMOperand::createLargeImmediate(stackOffset);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertLdrInst->addOperand(tempReg2);
                            insertLdrInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertLdrInst));
                            addInst->addOperand(tempReg2);
                        }
                        newInstructions.push_back(std::move(addInst));
                    }

                    auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                    strInst->addOperand(tempRegOp);  // 使用临时物理寄存器
                    ARMOperand indirectMemOp = ARMOperand::createMemory(16, 0); // [x16, #0]
                    strInst->addOperand(indirectMemOp);
                    newInstructions.push_back(std::move(strInst));
                } else {
                    // 栈偏移在立即数范围内，使用直接寻址
                    ARMOperand memOp = ARMOperand::createMemory(29, stackOffset); // X29是帧指针
                    auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                    strInst->addOperand(tempRegOp);  // 使用临时物理寄存器
                    strInst->addOperand(memOp);
                    newInstructions.push_back(std::move(strInst));
                }

                Utils::Debug::verbose("插入STR指令：从临时寄存器 " + std::string(regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(TEMP_REG) + " 存储到栈偏移 " + std::to_string(stackOffset));
            }
        }

        // 替换基本块中的指令
        bb->instructions.swap(newInstructions);
    }
}

void ARMRegisterAllocator::rewriteFunction(ARMFunction* func) {
    Utils::Debug::debug("重写函数中的虚拟寄存器，映射表大小: " + std::to_string(colorMapping.size()));

    // 调试：打印可用寄存器列表
    Utils::Debug::debug("可用寄存器列表大小: " + std::to_string(availableGPRegisters.size()));
    for (size_t i = 0; i < availableGPRegisters.size() && i < 10; ++i) {
        Utils::Debug::debug("availableGPRegisters[" + std::to_string(i) + "] = " +
                           std::to_string(static_cast<int>(availableGPRegisters[i])));
    }

    // 调试：打印映射表内容
    for (const auto& mapping : colorMapping) {
        int vreg = mapping.first;
        ::ARM::Register physReg = mapping.second;
        Utils::Debug::debug("映射: vreg" + std::to_string(vreg) + " -> " +
                           std::to_string(static_cast<int>(physReg)) + " (枚举值)");
    }

    int totalInstructions = 0;
    int rewrittenInstructions = 0;

    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            totalInstructions++;
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查指令是否包含虚拟寄存器
            bool hasVirtualReg = false;
            for (const auto& op : armInst->getOperands()) {
                if (op.isVirtualRegister()) {
                    hasVirtualReg = true;
                    break;
                }
            }

            if (hasVirtualReg) {
                rewriteInstruction(armInst);
                rewrittenInstructions++;
            }
        }
    }

    Utils::Debug::debug("重写完成: 总指令数=" + std::to_string(totalInstructions) +
                       ", 重写指令数=" + std::to_string(rewrittenInstructions));
}

void ARMRegisterAllocator::rewriteInstruction(ARMInstruction* inst) {
    if (!inst) return;

    // 重写指令中的虚拟寄存器操作数
    auto& operands = inst->getOperands();
    bool hasRewrite = false;

    for (auto& operand : operands) {
        // 处理寄存器操作数中的虚拟寄存器
        if (operand.isVirtualRegister()) {
            int vreg = operand.getValue();

            auto it = colorMapping.find(vreg);
            if (it != colorMapping.end()) {
                // 找到了分配的物理寄存器，进行替换
                ARMRegType regType = operand.getRegType();
                int physReg = static_cast<int>(it->second);

                if (regType == ARMRegType::INT) {
                    // 如果原来是32位整数类型，保持不变
                    operand = ARMOperand::createRegister(physReg, false, ARMRegType::INT);
                } else {
                    // 默认使用64位地址类型（适用于大多数情况）
                    operand = ARMOperand::createRegister(physReg, false, ARMRegType::ADDR);
                }

                Utils::Debug::verbose("重写: vreg" + std::to_string(vreg) +
                                    " -> " + (regType == ARMRegType::INT ? "w" : "x") +
                                    std::to_string(physReg));
                hasRewrite = true;
            } else if (currentFunc->spilledRegs.count(vreg) > 0) {
                // 已溢出的寄存器：这种情况不应该出现，因为溢出指令应该使用物理寄存器
                Utils::Debug::error("发现未处理的溢出寄存器 vreg" + std::to_string(vreg) +
                                   " 在指令中，这表明溢出处理有问题");
            } else {
                // 既未分配也未溢出的寄存器：这是一个严重错误
                Utils::Debug::error("虚拟寄存器 vreg" + std::to_string(vreg) +
                                   " 既未分配也未溢出，这是一个严重的寄存器分配错误");
            }
        }
        // 处理内存操作数中的虚拟寄存器基址
        else if (operand.isMemory()) {
            int baseReg = operand.getValue();
            if (baseReg >= 100) { // 虚拟寄存器作为基址寄存器
                auto it = colorMapping.find(baseReg);
                if (it != colorMapping.end()) {
                    int physReg = static_cast<int>(it->second);
                    // 创建新的内存操作数，使用物理寄存器作为基址
                    operand = ARMOperand::createMemory(physReg, operand.getOffset());

                    Utils::Debug::verbose("重写内存基址: vreg" + std::to_string(baseReg - 100) +
                                        " -> x" + std::to_string(physReg) + " (内存操作数基址)");
                    hasRewrite = true;
                } else if (currentFunc->spilledRegs.count(baseReg) > 0) {
                    // 已溢出的寄存器：这种情况不应该出现
                    Utils::Debug::error("内存操作数中发现未处理的溢出寄存器 vreg" + std::to_string(baseReg - 100));
                } else {
                    // 既未分配也未溢出的寄存器：这是一个严重错误
                    Utils::Debug::error("内存操作数中的虚拟寄存器 vreg" + std::to_string(baseReg - 100) +
                                       " 既未分配也未溢出");
                }
            }
        }
    }

    if (!hasRewrite) {
        Utils::Debug::verbose("指令无需重写（无虚拟寄存器）");
    }
}

} // namespace ARM
} // namespace Target
