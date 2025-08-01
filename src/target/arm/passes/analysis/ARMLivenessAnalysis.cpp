/**
 * @file ARMLivenessAnalysis.cpp
 * @brief ARM活跃性分析实现
 */

#include "passes/analysis/ARMLivenessAnalysis.h"
#include "ARM.h"
#include "Debug.h"
#include "VirtualRegister.h"
#include <algorithm>

namespace Target {
namespace ARM {
namespace Analysis {

std::unique_ptr<ARMLivenessInfo> ARMLivenessAnalysis::analyze(ARMFunction* func, 
                                                            const ARMControlFlowInfo& cfInfo) {
    if (!func) {
        Utils::Debug::error("ARMLivenessAnalysis: 空函数指针");
        return nullptr;
    }
    
    Utils::Debug::debug("开始对函数 " + func->getName() + " 进行活跃性分析");
    
    auto info = std::make_unique<ARMLivenessInfo>();
    
    // 1. 收集每个基本块的def/use集合
    collectDefUse(func, *info);
    
    // 2. 标准的基本块级活跃性分析
    computeBlockLiveness(func, cfInfo, *info);
    
    // 3. 循环感知的活跃性增强
    enhanceLoopLiveness(cfInfo, *info);
    
    // 4. 验证结果正确性
    if (!verifyLivenessResult(func, cfInfo, *info)) {
        Utils::Debug::warn("活跃性分析结果验证失败");
    }
    
    Utils::Debug::debug("函数 " + func->getName() + " 活跃性分析完成");
    
    if (Utils::Debug::shouldPrint(Utils::DebugLevel::VERBOSE)) {
        info->dump();
    }
    
    return info;
}

void ARMLivenessAnalysis::collectDefUse(ARMFunction* func, ARMLivenessInfo& info) {
    Utils::Debug::verbose("收集def/use信息");
    
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        auto& blockInfo = info.getBlockInfoMutable(block);
        
        // 遍历基本块中的所有指令
        for (auto& inst : block->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());
            
            std::set<int> instDefs, instUses;
            computeDefUse(armInst, instDefs, instUses);
            
            // 处理uses：如果变量在此基本块中还未被定义，则加入uses集合
            for (int use : instUses) {
                if (VirtualRegisterManager::isVirtualRegister(use) && blockInfo.defs.find(use) == blockInfo.defs.end()) {
                    blockInfo.uses.insert(use);
                }
            }

            // 处理defs：直接加入defs集合
            for (int def : instDefs) {
                if (VirtualRegisterManager::isVirtualRegister(def)) {
                    blockInfo.defs.insert(def);
                }
            }
        }
        
        Utils::Debug::verbose("基本块 " + block->getName() + 
                            ": defs=" + std::to_string(blockInfo.defs.size()) +
                            ", uses=" + std::to_string(blockInfo.uses.size()));
    }
}

void ARMLivenessAnalysis::computeBlockLiveness(ARMFunction* func, 
                                             const ARMControlFlowInfo& cfInfo,
                                             ARMLivenessInfo& info) {
    Utils::Debug::verbose("计算基本块活跃性");
    
    // 标准的活跃性分析算法：反向数据流分析
    bool changed = true;
    int iteration = 0;
    const int MAX_ITERATIONS = 1000; // 防止无限循环

    while (changed && iteration < MAX_ITERATIONS) {
        changed = false;
        iteration++;
        
        Utils::Debug::verbose("活跃性分析迭代 " + std::to_string(iteration));
        
        // 反向遍历基本块（后序遍历的逆序）
        auto& blocks = func->getBasicBlocks();
        for (auto it = blocks.rbegin(); it != blocks.rend(); ++it) {
            ARMBasicBlock* block = it->get();
            auto& blockInfo = info.getBlockInfoMutable(block);
            
            // 保存旧的liveIn用于检测变化
            std::set<int> oldLiveIn = blockInfo.liveIn;
            
            // 计算liveOut：所有后继基本块的liveIn的并集
            std::set<int> newLiveOut;
            const auto& cfgInfo = cfInfo.getBlockInfo(block);
            
            for (ARMBasicBlock* succ : cfgInfo.successors) {
                const auto& succInfo = info.getBlockInfo(succ);
                unionSets(newLiveOut, succInfo.liveIn);
            }
            
            // 更新liveOut
            if (!setsEqual(blockInfo.liveOut, newLiveOut)) {
                blockInfo.liveOut = newLiveOut;
                changed = true;
            }
            
            // 计算liveIn：uses ∪ (liveOut - defs)
            std::set<int> newLiveIn = blockInfo.uses;
            std::set<int> liveOutMinusDefs = blockInfo.liveOut;
            subtractSets(liveOutMinusDefs, blockInfo.defs);
            unionSets(newLiveIn, liveOutMinusDefs);
            
            // 更新liveIn
            if (!setsEqual(blockInfo.liveIn, newLiveIn)) {
                blockInfo.liveIn = newLiveIn;
                changed = true;
            }
        }
    }

    if (iteration >= MAX_ITERATIONS) {
        Utils::Debug::warn("活跃性分析达到最大迭代次数 " + std::to_string(MAX_ITERATIONS) + "，可能存在问题");
    } else {
        Utils::Debug::verbose("活跃性分析收敛，共迭代 " + std::to_string(iteration) + " 次");
    }
}

void ARMLivenessAnalysis::enhanceLoopLiveness(const ARMControlFlowInfo& cfInfo, 
                                            ARMLivenessInfo& info) {
    Utils::Debug::verbose("循环感知的活跃性增强");
    
    // 处理每个循环
    for (const auto& loop : cfInfo.getLoops()) {
        processLoopHeader(*loop, info);
        propagateLoopLiveness(*loop, info);
    }
}

void ARMLivenessAnalysis::computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses) {
    if (!inst) return;

    const auto& operands = inst->getOperands();

    // 根据指令类型进行精确的def/use分析
    switch (inst->getType()) {
        case ARMInstrType::NEG:
        case ARMInstrType::FNEG: 
        case ARMInstrType::MOV: {
            // MOV rd, rm: rd是def，rm是use
            if (operands.size() >= 2) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV: {
            // ADD rd, rn, rm: rd是def，rn和rm是use
            if (operands.size() >= 3) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
            }
            break;
        }

        case ARMInstrType::LDR: {
            // LDR rd, [rn]: rd是def，rn是use
            if (operands.size() >= 2) {
                // 第一个操作数是目标寄存器（def）
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }

                // 第二个操作数是内存操作数，需要提取基址寄存器
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue();
                    if (VirtualRegisterManager::isVirtualRegister(baseReg)) { // 虚拟寄存器
                        uses.insert(baseReg);
                    }
                } else if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    // 兼容性处理：如果第二个操作数直接是寄存器
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::STR: {
            // STR rd, [rn, #offset]: rd和rn都是use
            if (operands.size() >= 2) {
                // 源寄存器是use
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                // 内存操作数中的基址寄存器也是use
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue(); // 基址寄存器
                    if (VirtualRegisterManager::isVirtualRegister(baseReg)) { // 虚拟寄存器
                        uses.insert(baseReg);
                    }
                } else if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    // 兼容旧的处理方式
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::CMP: {
            // CMP rn, rm: rn和rm都是use
            if (operands.size() >= 2) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV: {
            // 浮点算术指令：第一个是def，其他是use
            if (operands.size() >= 3) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
            }
            break;
        }

        case ARMInstrType::FCMP: {
            // 浮点比较：两个操作数都是use
            if (operands.size() >= 2) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::FCVT:
        case ARMInstrType::FCVTZS:
        case ARMInstrType::FABS:
        case ARMInstrType::FMOV: {
            // 类型转换和浮点单操作数指令：第一个是def，第二个是use
            if (operands.size() >= 2) {
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::ADRP: {
            // ADRP rd, symbol: rd是def，没有use
            if (operands.size() >= 1 && VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                defs.insert(operands[0].getValue());
            }
            break;
        }

        case ARMInstrType::LDP: {
            // LDP rd1, rd2, [rn, #offset]: rd1和rd2是def，rn是use
            if (operands.size() >= 3) {
                // 前两个操作数是def
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    defs.insert(operands[1].getValue());
                }
                // 第三个操作数是内存操作数，提取基址寄存器
                if (operands[2].isMemory()) {
                    int baseReg = operands[2].getValue();
                    if (VirtualRegisterManager::isVirtualRegister(baseReg)) {
                        uses.insert(baseReg);
                    }
                }
            }
            break;
        }

        case ARMInstrType::STP: {
            // STP rd1, rd2, [rn, #offset]: rd1和rd2是use，rn是use
            if (operands.size() >= 3) {
                // 前两个操作数是use
                if (VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (VirtualRegisterManager::isVirtualRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                // 第三个操作数是内存操作数，提取基址寄存器
                if (operands[2].isMemory()) {
                    int baseReg = operands[2].getValue();
                    if (VirtualRegisterManager::isVirtualRegister(baseReg)) {
                        uses.insert(baseReg);
                    }
                }
            }
            break;
        }

        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN: {
            // MOVZ/MOVK/MOVN rd, #imm: rd是def，没有use
            if (operands.size() >= 1 && VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                defs.insert(operands[0].getValue());
            }
            break;
        }

        case ARMInstrType::BL: {
            // BL指令会破坏所有caller-saved寄存器
            // 跨函数调用存活的虚拟寄存器的处理将在寄存器分配阶段进行

            // 处理显式的参数传递（如果有虚拟寄存器作为参数）
            for (const auto& operand : operands) {
                if (VirtualRegisterManager::isVirtualRegister(operand.getValue()) && operand.isRegister()) {
                    uses.insert(operand.getValue());
                }
            }

            Utils::Debug::verbose("BL指令: 处理函数调用，参数数量=" + std::to_string(operands.size()));
            break;
        }

        case ARMInstrType::RET: {
            // RET指令：
            // - 隐式使用返回值寄存器（但这些是物理寄存器，不处理）
            // 对于虚拟寄存器，RET指令通常没有直接的def/use
            break;
        }

        case ARMInstrType::B:
        case ARMInstrType::BCOND: {
            // 无条件和条件跳转：通常没有虚拟寄存器操作数
            // 但如果有，都是use（比如间接跳转）
            for (const auto& operand : operands) {
                if (VirtualRegisterManager::isVirtualRegister(operand.getValue()) && operand.isRegister()) {
                    uses.insert(operand.getValue());
                }
            }
            break;
        }

        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ: {
            // 比较并跳转：第一个操作数是use
            if (operands.size() >= 1 && VirtualRegisterManager::isVirtualRegister(operands[0].getValue()) && operands[0].isRegister()) {
                uses.insert(operands[0].getValue());
            }
            break;
        }

        default: {
            // 对于其他指令，采用保守但准确的策略
            // 第一个虚拟寄存器操作数通常是def，其他的是use
            Utils::Debug::error("活跃性分析中未处理的指令类型: " +
                               std::to_string(static_cast<int>(inst->getType())) +
                               " (需要在ARMLivenessAnalysis::computeDefUse中添加具体的处理逻辑)");

            for (size_t i = 0; i < operands.size(); ++i) {
                if (VirtualRegisterManager::isVirtualRegister(operands[i].getValue()) && operands[i].isRegister()) {
                    int vreg = operands[i].getValue();
                    if (i == 0) {
                        defs.insert(vreg);
                    } else {
                        uses.insert(vreg);
                    }
                }
            }
            break;
        }
    }
}

bool ARMLivenessAnalysis::setsEqual(const std::set<int>& set1, const std::set<int>& set2) {
    return set1 == set2;
}

bool ARMLivenessAnalysis::unionSets(std::set<int>& result, const std::set<int>& other) {
    size_t oldSize = result.size();
    result.insert(other.begin(), other.end());
    return result.size() != oldSize;
}

bool ARMLivenessAnalysis::subtractSets(std::set<int>& result, const std::set<int>& other) {
    size_t oldSize = result.size();
    for (int elem : other) {
        result.erase(elem);
    }
    return result.size() != oldSize;
}

void ARMLivenessAnalysis::processLoopHeader(const LoopInfo& loop, ARMLivenessInfo& info) {
    // 循环头需要特殊处理：循环体内定义的变量可能在循环头中活跃
    ARMBasicBlock* header = loop.header;
    auto& headerInfo = info.getBlockInfoMutable(header);

    // 收集循环体内所有的defs
    std::set<int> loopDefs;
    for (ARMBasicBlock* block : loop.blocks) {
        if (block != header) {
            const auto& blockInfo = info.getBlockInfo(block);
            loopDefs.insert(blockInfo.defs.begin(), blockInfo.defs.end());
        }
    }

    // 如果循环体内定义的变量在循环头中被使用，需要特殊处理
    for (int def : loopDefs) {
        if (headerInfo.uses.find(def) != headerInfo.uses.end()) {
            // 这个变量在循环头中被使用，需要确保它在循环头的liveIn中
            headerInfo.liveIn.insert(def);
        }
    }
}

void ARMLivenessAnalysis::propagateLoopLiveness(const LoopInfo& loop, ARMLivenessInfo& info) {
    // 在循环内部进行额外的活跃性传播迭代
    bool changed = true;
    int iteration = 0;

    while (changed && iteration < 10) { // 限制迭代次数防止无限循环
        changed = false;
        iteration++;

        for (ARMBasicBlock* block : loop.blocks) {
            auto& blockInfo = info.getBlockInfoMutable(block);
            std::set<int> oldLiveIn = blockInfo.liveIn;

            // 重新计算liveOut（只考虑循环内的后继）
            std::set<int> newLiveOut;
            for (ARMBasicBlock* succ : loop.blocks) {
                // 检查block是否有到succ的边
                // 这里简化处理，实际应该检查CFG
                const auto& succInfo = info.getBlockInfo(succ);
                unionSets(newLiveOut, succInfo.liveIn);
            }

            blockInfo.liveOut = newLiveOut;

            // 重新计算liveIn
            std::set<int> newLiveIn = blockInfo.uses;
            std::set<int> liveOutMinusDefs = blockInfo.liveOut;
            subtractSets(liveOutMinusDefs, blockInfo.defs);
            unionSets(newLiveIn, liveOutMinusDefs);

            if (!setsEqual(blockInfo.liveIn, newLiveIn)) {
                blockInfo.liveIn = newLiveIn;
                changed = true;
            }
        }
    }
}

bool ARMLivenessAnalysis::isLoopVariable(int vreg, const LoopInfo& loop, const ARMLivenessInfo& info) {
    bool definedInLoop = false;
    bool usedInLoop = false;

    for (ARMBasicBlock* block : loop.blocks) {
        const auto& blockInfo = info.getBlockInfo(block);

        if (blockInfo.defs.find(vreg) != blockInfo.defs.end()) {
            definedInLoop = true;
        }
        if (blockInfo.uses.find(vreg) != blockInfo.uses.end()) {
            usedInLoop = true;
        }
    }

    return definedInLoop && usedInLoop;
}

bool ARMLivenessAnalysis::verifyLivenessResult(ARMFunction* func,
                                             const ARMControlFlowInfo& /* cfInfo */,
                                             const ARMLivenessInfo& info) {
    // 简单的验证：检查基本的不变式
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = info.getBlockInfo(block);

        // 验证：defs ∩ uses = ∅ (在标准分析中)
        std::set<int> intersection;
        std::set_intersection(blockInfo.defs.begin(), blockInfo.defs.end(),
                            blockInfo.uses.begin(), blockInfo.uses.end(),
                            std::inserter(intersection, intersection.begin()));

        if (!intersection.empty()) {
            Utils::Debug::verbose("基本块 " + block->getName() + " 的defs和uses有交集，这在某些情况下是正常的");
        }

        // 验证：uses ⊆ liveIn
        for (int use : blockInfo.uses) {
            if (blockInfo.liveIn.find(use) == blockInfo.liveIn.end()) {
                Utils::Debug::warn("基本块 " + block->getName() + " 的use变量 " +
                                    VRegPrinter::formatVReg(use) + " 不在liveIn中");
                return false;
            }
        }
    }

    return true;
}

void ARMLivenessAnalysis::dumpAnalysisProcess(ARMFunction* func, const ARMLivenessInfo& info) {
    (void)func; // 抑制未使用参数警告
    (void)info; // 抑制未使用参数警告
    Utils::Debug::debug("=== 活跃性分析详细过程 ===");

    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = info.getBlockInfo(block);

        Utils::Debug::debug("基本块: " + block->getName());
        Utils::Debug::debug("  指令数量: " + std::to_string(block->getInstructions().size()));
        Utils::Debug::debug("  Defs: " + std::to_string(blockInfo.defs.size()) + " 个变量");
        Utils::Debug::debug("  Uses: " + std::to_string(blockInfo.uses.size()) + " 个变量");
        Utils::Debug::debug("  LiveIn: " + std::to_string(blockInfo.liveIn.size()) + " 个变量");
        Utils::Debug::debug("  LiveOut: " + std::to_string(blockInfo.liveOut.size()) + " 个变量");
    }
}

void ARMLivenessAnalysis::computeInstructionLevelLiveness(ARMBasicBlock* block,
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
        computeDefUse(armInst, defs, uses);

        // 计算指令执行前的活跃变量：(liveOut - defs) ∪ uses
        std::set<int> newLive = currentLive;

        // 移除被定义的变量
        for (int def : defs) {
            if (VirtualRegisterManager::isVirtualRegister(def)) {
                newLive.erase(def);
            }
        }

        // 添加被使用的变量
        for (int use : uses) {
            if (VirtualRegisterManager::isVirtualRegister(use)) {
                newLive.insert(use);
            }
        }

        instructionLiveIn[i] = newLive;
        currentLive = newLive;

        // 调试输出
        std::string liveInStr = "{";
        for (auto it = instructionLiveIn[i].begin(); it != instructionLiveIn[i].end(); ++it) {
            if (it != instructionLiveIn[i].begin()) liveInStr += " ";
            liveInStr += "vreg" + std::to_string(*it);
        }
        liveInStr += "}";

        std::string liveOutStr = "{";
        for (auto it = instructionLiveOut[i].begin(); it != instructionLiveOut[i].end(); ++it) {
            if (it != instructionLiveOut[i].begin()) liveOutStr += " ";
            liveOutStr += "vreg" + std::to_string(*it);
        }
        liveOutStr += "}";

        Utils::Debug::verbose("指令 " + std::to_string(i) + " liveIn: " + liveInStr + ", liveOut: " + liveOutStr);
    }
}

} // namespace Analysis
} // namespace ARM
} // namespace Target
