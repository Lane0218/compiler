/**
 * @file ARMLivenessAnalysis.cpp
 * @brief ARM活跃性分析实现
 */

#include "passes/analysis/ARMLivenessAnalysis.h"
#include "ARM.h"
#include "Debug.h"
#include "Register.h"
#include <algorithm>

namespace Target {
namespace ARM {
namespace Analysis {

// ===== 主要分析接口 =====

std::unique_ptr<ARMLivenessInfo> ARMLivenessAnalysis::analyze(ARMFunction* func,
                                                            const ARMControlFlowInfo& cfInfo) {
    // 检查函数指针是否为空
    if (!func) {
        Utils::Debug::error("ARMLivenessAnalysis: 空函数指针");
        return nullptr;
    }

    auto info = std::make_unique<ARMLivenessInfo>();

    // 1. 收集每个基本块的def/use集合
    collectDefUse(func, *info);

    // 2. 使用工作列表算法计算基本块活跃性（自动处理循环）
    computeBlockLivenessWithWorklist(func, cfInfo, *info);

    // 3. 基于稳定的基本块活跃性计算指令级活跃性（只计算一次）
    computeAllInstructionLevelLiveness(func, *info);

    return info;
}

// ===== 基本块级分析 =====

void ARMLivenessAnalysis::collectDefUse(ARMFunction* func, ARMLivenessInfo& info) {
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        auto& blockInfo = info.getBlockInfoMutable(block);

        // 遍历基本块中的所有指令
        int instIndex = 0;
        for (auto& inst : block->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            std::set<int> instDefs, instUses;
            computeDefUse(armInst, instDefs, instUses);

            // 处理uses：如果变量在此基本块中还未被定义，则加入uses集合
            for (int use : instUses) {
                if (RegisterManager::isAllocatedRegister(use) && blockInfo.defs.find(use) == blockInfo.defs.end()) {
                    blockInfo.uses.insert(use);
                } else if (use >= 100) {
                }
            }

            // 处理defs：直接加入defs集合
            for (int def : instDefs) {
                if (RegisterManager::isAllocatedRegister(def)) {
                    blockInfo.defs.insert(def);
                }
            }

            instIndex++;
        }
    }
}

void ARMLivenessAnalysis::computeBlockLivenessWithWorklist(ARMFunction* func,
                                                         const ARMControlFlowInfo& cfInfo,
                                                         ARMLivenessInfo& info) {
    std::queue<ARMBasicBlock*> worklist;
    std::set<ARMBasicBlock*> inWorklist;

    // 初始化工作列表
    initializeWorklist(func, worklist, inWorklist);

    int iterations = 0;
    const int MAX_ITERATIONS = 1000000; // 防止无限循环

    while (!worklist.empty() && iterations < MAX_ITERATIONS) {
        ARMBasicBlock* block = worklist.front();
        worklist.pop();
        inWorklist.erase(block);
        iterations++;

        // 更新当前基本块的活跃性
        if (updateBlockLiveness(block, cfInfo, info)) {
            // 活跃性发生变化，将前驱加入工作列表
            addPredecessorsToWorklist(block, cfInfo, worklist, inWorklist);
        }
    }

    if (iterations >= MAX_ITERATIONS) {
        Utils::Debug::warn("工作列表算法达到最大迭代次数，可能存在问题");
    }
}

// ===== 指令级def/use分析 =====

void ARMLivenessAnalysis::computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses) {
    if (!inst) return;

    const auto& operands = inst->getOperands();

    // 调试：输出指令信息

    // 根据指令类型进行精确的def/use分析
    switch (inst->getType()) {
        case ARMInstrType::NEG:
        case ARMInstrType::FNEG:
        case ARMInstrType::MOV: {
            // MOV rd, rm: rd是def，rm是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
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
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
            }
            break;
        }

        case ARMInstrType::MADD: {
            // MADD rd, rn, rm, ra: rd是def，rn、rm、ra是use
            if (operands.size() >= 4) {
                // Rd是定义
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                // Rn是使用
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                // Rm是使用
                if (RegisterManager::isAllocatedRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
                // Ra是使用
                if (RegisterManager::isAllocatedRegister(operands[3].getValue()) && operands[3].isRegister()) {
                    uses.insert(operands[3].getValue());
                }
            }
            break;
        }

        case ARMInstrType::LDR: {
            // LDR rd, [rn]: rd是def，rn是use
            if (operands.size() >= 2) {
                // 第一个操作数是目标寄存器（def）
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }

                // 第二个操作数是内存操作数，需要提取基址寄存器
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue();
                    if (RegisterManager::isAllocatedRegister(baseReg)) { // 虚拟寄存器
                        uses.insert(baseReg);
                    }
                } else if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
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
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                // 内存操作数中的基址寄存器也是use
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue(); // 基址寄存器
                    if (RegisterManager::isAllocatedRegister(baseReg)) { // 虚拟寄存器
                        uses.insert(baseReg);
                    }
                } else if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    // 兼容旧的处理方式
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::CMP: {
            // CMP rn, rm: rn和rm都是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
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
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
            }
            break;
        }

        case ARMInstrType::FCMP: {
            // 浮点比较：两个操作数都是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::FCVT:
        case ARMInstrType::FCVTZS:
        case ARMInstrType::SCVTF:  // 添加遗漏的SCVTF指令
        case ARMInstrType::FABS:
        case ARMInstrType::FMOV: {
            // 类型转换和浮点单操作数指令：第一个是def，第二个是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::ADRP: {
            // ADRP rd, symbol: rd是def，没有use
            if (operands.size() >= 1 && RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                defs.insert(operands[0].getValue());
            }
            break;
        }

        case ARMInstrType::CSET: {
            // CSET rd, condition: rd是def，没有use（条件码不是虚拟寄存器）
            if (operands.size() >= 1 && RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                defs.insert(operands[0].getValue());
            }
            break;
        }

        case ARMInstrType::LDP: {
            // LDP rd1, rd2, [rn, #offset]: rd1和rd2是def，rn是use
            if (operands.size() >= 3) {
                // 前两个操作数是def
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    defs.insert(operands[1].getValue());
                }
                // 第三个操作数是内存操作数，提取基址寄存器
                if (operands[2].isMemory()) {
                    int baseReg = operands[2].getValue();
                    if (RegisterManager::isAllocatedRegister(baseReg)) {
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
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                // 第三个操作数是内存操作数，提取基址寄存器
                if (operands[2].isMemory()) {
                    int baseReg = operands[2].getValue();
                    if (RegisterManager::isAllocatedRegister(baseReg)) {
                        uses.insert(baseReg);
                    }
                }
            }
            break;
        }

        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVN: {
            // MOVZ/MOVN rd, #imm: rd是def，没有use
            if (operands.size() >= 1 && RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                defs.insert(operands[0].getValue());
            }
            break;
        }

        case ARMInstrType::MOVK: {
            // MOVK rd, #imm: rd既是use又是def（读-修改-写操作）
            if (operands.size() >= 1 && RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                uses.insert(operands[0].getValue());  // 读取当前值
                defs.insert(operands[0].getValue());  // 写入新值
            }
            break;
        }

        case ARMInstrType::BL: {
            // BL指令会破坏所有caller-saved寄存器
            // 需要在活跃性分析中考虑预着色约束

            // 处理显式的参数传递（如果有虚拟寄存器作为参数）
            for (const auto& operand : operands) {
                if (RegisterManager::isAllocatedRegister(operand.getValue()) && operand.isRegister()) {
                    uses.insert(operand.getValue());
                }
            }

            // 注意：caller-saved寄存器的预着色处理在干扰图构建阶段进行
            // 这里只处理虚拟寄存器的def/use关系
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
                if (RegisterManager::isAllocatedRegister(operand.getValue()) && operand.isRegister()) {
                    uses.insert(operand.getValue());
                }
            }
            break;
        }

        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ: {
            // 比较并跳转：第一个操作数是use
            if (operands.size() >= 1 && RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                uses.insert(operands[0].getValue());
            }
            break;
        }

        // NEON向量指令
        case ARMInstrType::VFADD:
        case ARMInstrType::VFSUB:
        case ARMInstrType::VFMUL:
        case ARMInstrType::VFDIV: {
            // 向量浮点算术指令：第一个是def，其他是use
            if (operands.size() >= 3) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
                if (RegisterManager::isAllocatedRegister(operands[2].getValue()) && operands[2].isRegister()) {
                    uses.insert(operands[2].getValue());
                }
            }
            break;
        }

        case ARMInstrType::LD1: {
            // LD1 {vd}, [rn]: vd是def，rn是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    defs.insert(operands[0].getValue());
                }
                // 处理内存操作数
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue();
                    if (RegisterManager::isAllocatedRegister(baseReg)) {
                        uses.insert(baseReg);
                    }
                } else if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
            }
            break;
        }

        case ARMInstrType::ST1: {
            // ST1 {vs}, [rn]: vs和rn都是use
            if (operands.size() >= 2) {
                if (RegisterManager::isAllocatedRegister(operands[0].getValue()) && operands[0].isRegister()) {
                    uses.insert(operands[0].getValue());
                }
                // 处理内存操作数
                if (operands[1].isMemory()) {
                    int baseReg = operands[1].getValue();
                    if (RegisterManager::isAllocatedRegister(baseReg)) {
                        uses.insert(baseReg);
                    }
                } else if (RegisterManager::isAllocatedRegister(operands[1].getValue()) && operands[1].isRegister()) {
                    uses.insert(operands[1].getValue());
                }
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
                if (RegisterManager::isAllocatedRegister(operands[i].getValue()) && operands[i].isRegister()) {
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

// ===== 辅助函数 =====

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

void ARMLivenessAnalysis::computeInstructionLevelLiveness(ARMBasicBlock* block,
                                                        const Analysis::BlockLivenessInfo& blockInfo,
                                                        std::vector<std::set<int>>& instructionLiveIn,
                                                        std::vector<std::set<int>>& instructionLiveOut) {
    auto& instructions = block->getInstructions();
    size_t numInstructions = instructions.size();

    instructionLiveIn.resize(numInstructions);
    instructionLiveOut.resize(numInstructions);

    // 边界情况：空基本块
    if (numInstructions == 0) {
        return;
    }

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
            if (RegisterManager::isAllocatedRegister(def)) {
                newLive.erase(def);
            }
        }

        // 添加被使用的变量
        for (int use : uses) {
            if (RegisterManager::isAllocatedRegister(use)) {
                newLive.insert(use);
            }
        }

        instructionLiveIn[i] = newLive;
        currentLive = newLive;

        // DEBUG: 记录溢出临时虚拟寄存器的活跃区间
        for (int vreg : instructionLiveIn[i]) {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                Utils::Debug::debug("溢出临时虚拟寄存器活跃(LiveIn): 指令" + std::to_string(i) + " 寄存器" + std::to_string(vreg));
            }
        }
        for (int vreg : instructionLiveOut[i]) {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                Utils::Debug::debug("溢出临时虚拟寄存器活跃(LiveOut): 指令" + std::to_string(i) + " 寄存器" + std::to_string(vreg));
            }
        }
    }
}

// ===== 指令级分析 =====

void ARMLivenessAnalysis::computeAllInstructionLevelLiveness(ARMFunction* func, ARMLivenessInfo& info) {
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        auto& blockInfo = info.getBlockInfoMutable(block);

        // 计算该基本块的指令级活跃性
        computeInstructionLevelLiveness(block, blockInfo,
                                      blockInfo.instructionLiveIn,
                                      blockInfo.instructionLiveOut);

        // 分析跨函数调用的活跃变量
        analyzeCallLiveness(block, blockInfo);
    }
}

void ARMLivenessAnalysis::analyzeCallLiveness(ARMBasicBlock* block, BlockLivenessInfo& blockInfo) {
    const auto& instructions = block->getInstructions();

    for (size_t i = 0; i < instructions.size(); ++i) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

        if (armInst->getType() == ARMInstrType::BL) {
            // 收集函数调用时活跃的虚拟寄存器
            if (i < blockInfo.instructionLiveOut.size()) {
                const auto& liveAtCall = blockInfo.instructionLiveOut[i];
                blockInfo.crossCallLiveVRegs.insert(liveAtCall.begin(), liveAtCall.end());
            }
        }
    }
}

// ===== 工作列表算法辅助函数 =====

void ARMLivenessAnalysis::initializeWorklist(ARMFunction* func,
                                            std::queue<ARMBasicBlock*>& worklist,
                                            std::set<ARMBasicBlock*>& inWorklist) {
    // 反向数据流分析：从所有基本块开始
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        worklist.push(block);
        inWorklist.insert(block);
    }
}

bool ARMLivenessAnalysis::updateBlockLiveness(ARMBasicBlock* block,
                                             const ARMControlFlowInfo& cfInfo,
                                             ARMLivenessInfo& info) {
    auto& blockInfo = info.getBlockInfoMutable(block);

    // 计算liveOut：所有后继基本块的liveIn的并集
    std::set<int> newLiveOut;
    const auto& cfgInfo = cfInfo.getBlockInfo(block);

    for (ARMBasicBlock* succ : cfgInfo.successors) {
        const auto& succInfo = info.getBlockInfo(succ);
        unionSets(newLiveOut, succInfo.liveIn);
    }

    // 更新liveOut
    blockInfo.liveOut = newLiveOut;

    // 计算liveIn：uses ∪ (liveOut - defs)
    std::set<int> newLiveIn = blockInfo.uses;
    std::set<int> liveOutMinusDefs = blockInfo.liveOut;
    subtractSets(liveOutMinusDefs, blockInfo.defs);
    unionSets(newLiveIn, liveOutMinusDefs);

    // 更新liveIn并检查是否发生变化
    bool changed = !setsEqual(blockInfo.liveIn, newLiveIn);
    blockInfo.liveIn = newLiveIn;

    return changed;
}

void ARMLivenessAnalysis::addPredecessorsToWorklist(ARMBasicBlock* block,
                                                   const ARMControlFlowInfo& cfInfo,
                                                   std::queue<ARMBasicBlock*>& worklist,
                                                   std::set<ARMBasicBlock*>& inWorklist) {
    const auto& cfgInfo = cfInfo.getBlockInfo(block);

    for (ARMBasicBlock* pred : cfgInfo.predecessors) {
        // 只有当前驱不在工作列表中时才添加
        if (inWorklist.find(pred) == inWorklist.end()) {
            worklist.push(pred);
            inWorklist.insert(pred);
        }
    }
}

} // namespace Analysis
} // namespace ARM
} // namespace Target
