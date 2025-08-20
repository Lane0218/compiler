/**
 * @file ARMLoopPrefetchOptimization.cpp
 * @brief ARM循环预取优化Pass实现
 * 
 * 本文件实现了ARM循环预取优化Pass，在寄存器分配后分析循环中的内存访问模式，
 * 并插入适当的预取指令来提高缓存命中率和内存访问性能。
 */

#include "passes/postOpt/ARMLoopPrefetchOptimization.h"
#include "ARMInstructionSet.h"
#include "Debug.h"
#include <algorithm>
#include <cmath>
#include <set>
#include <map>

namespace Target {
namespace ARM {

ARMLoopPrefetchOptimization::ARMLoopPrefetchOptimization() {
    Utils::Debug::debug("ARMLoopPrefetchOptimization: Pass构造函数被调用");
    resetStatistics();
}

bool ARMLoopPrefetchOptimization::runOnFunction(ARMFunction* func) {
    Utils::Debug::debug("=== ARMLoopPrefetchOptimization Pass 开始执行 ===");

    if (!func) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 函数指针为空，跳过");
        return false;
    }

    if (func->getExternal()) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 外部函数 " + func->getName() + "，跳过");
        return false;
    }

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 开始分析函数 " + func->getName());
    stats.functionsAnalyzed++;
    
    // 1. 复用现有的控制流分析
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 开始控制流分析");
    controlFlowInfo = controlFlowAnalyzer.analyze(func);
    if (!controlFlowInfo) {
        Utils::Debug::warn("ARMLoopPrefetchOptimization: 控制流分析失败，返回nullptr");
        return false;
    }
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 控制流分析成功");
    
    bool changed = false;
    
    // 2. 遍历所有检测到的循环
    const auto& loops = controlFlowInfo->getLoops();
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 发现 " + std::to_string(loops.size()) + " 个循环");
    
    for (const auto& loop : loops) {
        stats.loopsAnalyzed++;
        
        // 3. 分析并优化每个循环
        if (analyzeAndOptimizeLoop(loop.get())) {
            changed = true;
        }
    }
    
    // 4. 输出统计信息
    if (Utils::Debug::shouldPrint(Utils::DebugLevel::DEBUG)) {
        printStatistics();
    }
    
    return changed;
}

bool ARMLoopPrefetchOptimization::analyzeAndOptimizeLoop(Analysis::LoopInfo* loop) {
    if (!loop || loop->blocks.empty()) {
        return false;
    }

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 分析循环，头基本块: " +
                       loop->header->getName() + ", 嵌套层级: " +
                       std::to_string(loop->nestingLevel));

    // 更新嵌套循环统计
    if (loop->nestingLevel >= 2) {
        stats.nestedLoopsAnalyzed++;
    }

    // 检查是否为高频循环
    double avgFrequency = 0.0;
    for (ARMBasicBlock* block : loop->blocks) {
        const auto& blockInfo = controlFlowInfo->getBlockInfo(block);
        avgFrequency += blockInfo.executionFrequency;
    }
    avgFrequency /= loop->blocks.size();
    if (avgFrequency >= MIN_EXECUTION_FREQUENCY * 2) {
        stats.highFrequencyLoops++;
    }

    // 详细分析（如果启用）
    if (detailedAnalysis) {
        printDetailedAnalysis(loop);
    }

    // 1. 分析循环中的内存访问模式
    auto memoryAccesses = analyzeMemoryAccesses(loop);
    stats.memoryInstructionsFound += memoryAccesses.size();

    if (memoryAccesses.empty()) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 循环中未发现内存访问");
        return false;
    }

    // 2. 过滤出适合预取的模式
    std::vector<MemoryAccessPattern> prefetchCandidates;
    for (const auto& pattern : memoryAccesses) {
        // 打印详细的访问模式信息
        if (verboseLogging) {
            printMemoryAccessPattern(pattern);
        }

        // 统计循环变量使用
        if (pattern.usesLoopVariable) {
            stats.loopVariablesFound++;
        }

        if (pattern.isRegularAccess) {
            stats.regularAccessPatternsFound++;

            if (shouldInsertPrefetch(pattern)) {
                prefetchCandidates.push_back(pattern);

                // 累计预期收益和成本
                stats.estimatedBenefitTotal += estimatePrefetchBenefit(pattern);
                stats.estimatedCostTotal += estimatePrefetchCost(pattern);
            }
        }
    }

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 发现 " +
                       std::to_string(prefetchCandidates.size()) + " 个预取候选");

    // 3. 插入预取指令
    if (!prefetchCandidates.empty()) {
        return insertPrefetchInstructions(prefetchCandidates);
    }

    return false;
}

std::vector<MemoryAccessPattern> ARMLoopPrefetchOptimization::analyzeMemoryAccesses(Analysis::LoopInfo* loop) {
    std::vector<MemoryAccessPattern> patterns;

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 开始分析循环中的内存访问模式");

    // 遍历循环中的所有基本块
    for (ARMBasicBlock* block : loop->blocks) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 分析基本块 " + block->getName());

        int instrCount = 0;
        int memoryInstrCount = 0;

        // 遍历基本块中的所有指令
        for (auto& instr : block->getInstructions()) {
            ARMInstruction* armInstr = static_cast<ARMInstruction*>(instr.get());
            instrCount++;

            // 检查是否为内存访问指令
            if (armInstr->getType() == ARMInstrType::LDR ||
                armInstr->getType() == ARMInstrType::STR ||
                armInstr->getType() == ARMInstrType::LDP ||
                armInstr->getType() == ARMInstrType::STP) {

                memoryInstrCount++;
                Utils::Debug::debug("ARMLoopPrefetchOptimization: 发现内存指令 #" + std::to_string(memoryInstrCount) +
                                   ": " + armInstr->toString());

                MemoryAccessPattern pattern;
                if (analyzeMemoryInstruction(armInstr, block, loop, pattern)) {
                    // 详细输出分析结果
                    Utils::Debug::debug("ARMLoopPrefetchOptimization: ✅ 内存访问分析成功:");
                    Utils::Debug::debug("  - 基址寄存器: " + (pattern.baseRegister != -1 ?
                                       ("r" + std::to_string(pattern.baseRegister)) : "无"));
                    Utils::Debug::debug("  - 索引寄存器: " + (pattern.indexRegister != -1 ?
                                       ("r" + std::to_string(pattern.indexRegister)) : "无"));
                    Utils::Debug::debug("  - 精确偏移: " + std::to_string(pattern.exactOffset));
                    Utils::Debug::debug("  - 访问步长: " + std::to_string(pattern.stride));
                    Utils::Debug::debug("  - 是否规律访问: " + std::string(pattern.isRegularAccess ? "是" : "否"));
                    Utils::Debug::debug("  - 是否写访问: " + std::string(pattern.isWriteAccess ? "是" : "否"));

                    std::string accessTypeStr;
                    switch (pattern.accessType) {
                        case MemoryAccessPattern::STACK_ACCESS: accessTypeStr = "栈访问"; break;
                        case MemoryAccessPattern::GLOBAL_ACCESS: accessTypeStr = "全局访问"; break;
                        case MemoryAccessPattern::ARRAY_ACCESS: accessTypeStr = "数组访问"; break;
                        case MemoryAccessPattern::POINTER_ACCESS: accessTypeStr = "指针访问"; break;
                        default: accessTypeStr = "未知访问"; break;
                    }
                    Utils::Debug::debug("  - 访问类型: " + accessTypeStr);

                    patterns.push_back(pattern);
                } else {
                    Utils::Debug::debug("ARMLoopPrefetchOptimization: ❌ 内存访问分析失败，跳过");
                }
            }
        }

        Utils::Debug::debug("ARMLoopPrefetchOptimization: 基本块 " + block->getName() +
                           " 总指令数: " + std::to_string(instrCount) +
                           ", 内存指令数: " + std::to_string(memoryInstrCount));
    }

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 总共发现 " +
                       std::to_string(patterns.size()) + " 个内存访问模式");

    return patterns;
}

void ARMLoopPrefetchOptimization::printStatistics() const {
    Utils::Debug::debug("=== ARM循环预取优化统计信息 ===");
    Utils::Debug::debug("  分析的函数数: " + std::to_string(stats.functionsAnalyzed));
    Utils::Debug::debug("  分析的循环数: " + std::to_string(stats.loopsAnalyzed));
    Utils::Debug::debug("  发现的内存指令数: " + std::to_string(stats.memoryInstructionsFound));
    Utils::Debug::debug("  规律访问模式数: " + std::to_string(stats.regularAccessPatternsFound));
    Utils::Debug::debug("  插入的预取指令数: " + std::to_string(stats.prefetchInstructionsInserted));

    // 预取指令类型统计
    Utils::Debug::debug("  预取指令类型分布:");
    Utils::Debug::debug("    PLD指令 (读预取): " + std::to_string(stats.pldInstructions));
    Utils::Debug::debug("    PLDW指令 (写预取): " + std::to_string(stats.pldwInstructions));

    // 访问类型统计
    Utils::Debug::debug("  按访问类型分类:");
    Utils::Debug::debug("    栈预取: " + std::to_string(stats.stackPrefetches));
    Utils::Debug::debug("    全局预取: " + std::to_string(stats.globalPrefetches));
    Utils::Debug::debug("    数组预取: " + std::to_string(stats.arrayPrefetches));

    // 循环特征统计
    Utils::Debug::debug("  循环特征:");
    Utils::Debug::debug("    嵌套循环数: " + std::to_string(stats.nestedLoopsAnalyzed));
    Utils::Debug::debug("    高频循环数: " + std::to_string(stats.highFrequencyLoops));
    Utils::Debug::debug("    发现的循环变量数: " + std::to_string(stats.loopVariablesFound));

    // 决策统计
    Utils::Debug::debug("  拒绝原因统计:");
    Utils::Debug::debug("    步长不合理: " + std::to_string(stats.rejectedByStride));
    Utils::Debug::debug("    频率过低: " + std::to_string(stats.rejectedByFrequency));
    Utils::Debug::debug("    迭代次数不足: " + std::to_string(stats.rejectedByTripCount));
    Utils::Debug::debug("    成本效益不佳: " + std::to_string(stats.rejectedByCostBenefit));

    // 效率统计
    if (stats.loopsAnalyzed > 0) {
        double prefetchRate = static_cast<double>(stats.prefetchInstructionsInserted) / stats.loopsAnalyzed;
        Utils::Debug::debug("  优化效率:");
        Utils::Debug::debug("    平均每循环预取指令数: " + std::to_string(prefetchRate));
    }

    if (stats.memoryInstructionsFound > 0) {
        double regularRate = static_cast<double>(stats.regularAccessPatternsFound) / stats.memoryInstructionsFound * 100.0;
        Utils::Debug::debug("    规律访问识别率: " + std::to_string(regularRate) + "%");
        if (stats.regularAccessPatternsFound > 0) {
            double prefetchSuccessRate = static_cast<double>(stats.prefetchInstructionsInserted) / stats.regularAccessPatternsFound * 100.0;
            Utils::Debug::debug("    预取插入成功率: " + std::to_string(prefetchSuccessRate) + "%");
        }
    }

    // 性能预期
    if (stats.prefetchInstructionsInserted > 0) {
        Utils::Debug::debug("  性能预期:");
        Utils::Debug::debug("    总预期收益: " + std::to_string(stats.estimatedBenefitTotal));
        Utils::Debug::debug("    总预期成本: " + std::to_string(stats.estimatedCostTotal));
        double benefitCostRatio = stats.estimatedBenefitTotal / stats.estimatedCostTotal;
        Utils::Debug::debug("    收益成本比: " + std::to_string(benefitCostRatio));
    }

    // 总结
    Utils::Debug::debug("=== 优化总结 ===");
    if (stats.prefetchInstructionsInserted > 0) {
        Utils::Debug::debug("  成功插入 " + std::to_string(stats.prefetchInstructionsInserted) +
                           " 条预取指令，预期可提升内存访问性能");
    } else {
        Utils::Debug::debug("  未发现适合预取优化的内存访问模式");
    }
}

void ARMLoopPrefetchOptimization::resetStatistics() {
    stats = PrefetchStats{};
}

void ARMLoopPrefetchOptimization::printDetailedAnalysis(Analysis::LoopInfo* loop) const {
    if (!detailedAnalysis || !loop) return;

    Utils::Debug::debug("=== 详细循环分析 ===");
    Utils::Debug::debug("  循环头: " + (loop->header ? loop->header->getName() : "未知"));
    Utils::Debug::debug("  嵌套层级: " + std::to_string(loop->nestingLevel));
    Utils::Debug::debug("  基本块数量: " + std::to_string(loop->blocks.size()));

    // 分析循环中的基本块执行频率
    double totalFrequency = 0.0;
    double maxFrequency = 0.0;
    for (ARMBasicBlock* block : loop->blocks) {
        const auto& blockInfo = controlFlowInfo->getBlockInfo(block);
        totalFrequency += blockInfo.executionFrequency;
        maxFrequency = std::max(maxFrequency, blockInfo.executionFrequency);
    }

    Utils::Debug::debug("  总执行频率: " + std::to_string(totalFrequency));
    Utils::Debug::debug("  最高基本块频率: " + std::to_string(maxFrequency));
    Utils::Debug::debug("  估计循环迭代次数: " + std::to_string(estimateLoopTripCount(loop)));

    // 分析循环中的指令类型分布
    int totalInstructions = 0;
    int memoryInstructions = 0;
    int arithmeticInstructions = 0;
    int branchInstructions = 0;

    for (ARMBasicBlock* block : loop->blocks) {
        for (auto& instr : block->getInstructions()) {
            ARMInstruction* armInstr = static_cast<ARMInstruction*>(instr.get());
            totalInstructions++;

            if (armInstr->getType() == ARMInstrType::LDR ||
                armInstr->getType() == ARMInstrType::STR ||
                armInstr->getType() == ARMInstrType::LDP ||
                armInstr->getType() == ARMInstrType::STP) {
                memoryInstructions++;
            } else if (armInstr->getType() == ARMInstrType::ADD ||
                      armInstr->getType() == ARMInstrType::SUB ||
                      armInstr->getType() == ARMInstrType::MUL) {
                arithmeticInstructions++;
            } else if (armInstr->getType() == ARMInstrType::B) {
                branchInstructions++;
            }
        }
    }

    Utils::Debug::debug("  指令分布:");
    Utils::Debug::debug("    总指令数: " + std::to_string(totalInstructions));
    Utils::Debug::debug("    内存指令: " + std::to_string(memoryInstructions) +
                       " (" + std::to_string(memoryInstructions * 100.0 / totalInstructions) + "%)");
    Utils::Debug::debug("    算术指令: " + std::to_string(arithmeticInstructions) +
                       " (" + std::to_string(arithmeticInstructions * 100.0 / totalInstructions) + "%)");
    Utils::Debug::debug("    分支指令: " + std::to_string(branchInstructions) +
                       " (" + std::to_string(branchInstructions * 100.0 / totalInstructions) + "%)");
}

void ARMLoopPrefetchOptimization::printMemoryAccessPattern(const MemoryAccessPattern& pattern) const {
    if (!verboseLogging) return;

    Utils::Debug::debug("=== 内存访问模式详情 ===");

    // 访问类型
    std::string accessTypeStr;
    switch (pattern.accessType) {
        case MemoryAccessPattern::STACK_ACCESS: accessTypeStr = "栈访问"; break;
        case MemoryAccessPattern::GLOBAL_ACCESS: accessTypeStr = "全局访问"; break;
        case MemoryAccessPattern::ARRAY_ACCESS: accessTypeStr = "数组访问"; break;
        case MemoryAccessPattern::POINTER_ACCESS: accessTypeStr = "指针访问"; break;
        default: accessTypeStr = "未知访问"; break;
    }

    Utils::Debug::debug("  访问类型: " + accessTypeStr);
    Utils::Debug::debug("  是否为写访问: " + std::string(pattern.isWriteAccess ? "是" : "否"));
    Utils::Debug::debug("  是否为规律访问: " + std::string(pattern.isRegularAccess ? "是" : "否"));
    Utils::Debug::debug("  使用循环变量: " + std::string(pattern.usesLoopVariable ? "是" : "否"));

    // 地址信息
    if (pattern.baseRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
        Utils::Debug::debug("  基址寄存器: r" + std::to_string(pattern.baseRegister));
    }
    if (pattern.indexRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
        Utils::Debug::debug("  索引寄存器: r" + std::to_string(pattern.indexRegister));
    }
    Utils::Debug::debug("  偏移量: " + std::to_string(pattern.exactOffset));
    Utils::Debug::debug("  访问步长: " + std::to_string(pattern.stride) + " 字节");
    Utils::Debug::debug("  访问频率: " + std::to_string(pattern.accessFrequency));

    // 循环信息
    if (pattern.loop) {
        Utils::Debug::debug("  所属循环嵌套层级: " + std::to_string(pattern.loop->nestingLevel));
    }
}

// ============================================================================
// 占位符实现 - 这些方法将在后续任务中实现
// ============================================================================

bool ARMLoopPrefetchOptimization::analyzeMemoryInstruction(ARMInstruction* instr,
                                                          ARMBasicBlock* block,
                                                          Analysis::LoopInfo* loop,
                                                          MemoryAccessPattern& pattern) {
    pattern.instruction = instr;
    pattern.block = block;
    pattern.loop = loop;
    pattern.isWriteAccess = (instr->getType() == ARMInstrType::STR ||
                            instr->getType() == ARMInstrType::STP);

    // 1. 分类访问类型
    pattern.accessType = classifyAccessType(instr);

    // 2. 根据访问类型进行具体分析
    bool analyzed = false;
    switch (pattern.accessType) {
        case MemoryAccessPattern::STACK_ACCESS:
            analyzed = analyzeStackAccess(instr, pattern);
            break;
        case MemoryAccessPattern::GLOBAL_ACCESS:
            analyzed = analyzeGlobalAccess(instr, pattern);
            break;
        case MemoryAccessPattern::ARRAY_ACCESS:
            analyzed = analyzeArrayAccess(instr, pattern);
            break;
        default:
            analyzed = false;
            break;
    }

    if (analyzed) {
        // 3. 分析是否使用循环变量
        if (pattern.indexRegister != -1) {
            pattern.usesLoopVariable = isLoopVariable(pattern.indexRegister, loop);
            pattern.loopVariableReg = pattern.indexRegister;
        }

        // 4. 计算访问步长
        pattern.stride = calculateAccessStride(pattern);

        // 5. 判断是否为规律访问
        pattern.isRegularAccess = (pattern.stride > 0 && pattern.stride <= CACHE_LINE_SIZE);

        // 6. 估计访问频率
        const auto& blockInfo = controlFlowInfo->getBlockInfo(block);
        pattern.accessFrequency = static_cast<int>(blockInfo.executionFrequency);
    }

    return analyzed;
}

MemoryAccessPattern::AccessType ARMLoopPrefetchOptimization::classifyAccessType(ARMInstruction* instr) {
    auto& operands = instr->getOperands();
    if (operands.size() < 2) return MemoryAccessPattern::UNKNOWN_ACCESS;

    // 内存操作数通常是第二个操作数（LDR dst, [mem]）或第一个操作数（STR src, [mem]）
    size_t memOpIndex = (instr->getType() == ARMInstrType::LDR ||
                        instr->getType() == ARMInstrType::LDP) ? 1 : 0;

    if (memOpIndex >= operands.size()) return MemoryAccessPattern::UNKNOWN_ACCESS;

    auto& memOperand = operands[memOpIndex];
    if (!memOperand.isMemory()) return MemoryAccessPattern::UNKNOWN_ACCESS;

    // 根据寻址模式分类
    if (memOperand.isFrameIndex()) {
        return MemoryAccessPattern::STACK_ACCESS;
    } else if (memOperand.isLabel()) {
        return MemoryAccessPattern::GLOBAL_ACCESS;
    } else if (memOperand.isMemory()) {
        // 简单的内存访问，可能是数组访问或指针访问
        // 这里需要进一步分析来区分数组访问和指针访问
        return MemoryAccessPattern::ARRAY_ACCESS;
    } else {
        return MemoryAccessPattern::UNKNOWN_ACCESS;
    }
}

bool ARMLoopPrefetchOptimization::analyzeStackAccess(ARMInstruction* instr, MemoryAccessPattern& pattern) {
    auto& operands = instr->getOperands();
    size_t memOpIndex = (instr->getType() == ARMInstrType::LDR ||
                        instr->getType() == ARMInstrType::LDP) ? 1 : 0;

    if (memOpIndex >= operands.size()) return false;
    auto& memOperand = operands[memOpIndex];

    // 栈访问：[fp, #offset] 或 FrameIndex
    if (memOperand.isFrameIndex()) {
        pattern.baseRegister = -1; // FrameIndex还未解析为具体寄存器
        pattern.exactOffset = memOperand.getOffset();
        pattern.indexRegister = -1;
        pattern.scaleShift = 0;
        return true;
    } else if (memOperand.isMemory() && memOperand.isStackPointer()) {
        // [sp, #offset] 形式的栈访问
        pattern.baseRegister = static_cast<int>(memOperand.getValue());
        pattern.exactOffset = memOperand.getOffset();
        pattern.indexRegister = -1;
        pattern.scaleShift = 0;
        return true;
    }

    return false;
}

bool ARMLoopPrefetchOptimization::analyzeGlobalAccess(ARMInstruction* instr, MemoryAccessPattern& pattern) {
    auto& operands = instr->getOperands();
    size_t memOpIndex = (instr->getType() == ARMInstrType::LDR ||
                        instr->getType() == ARMInstrType::LDP) ? 1 : 0;

    if (memOpIndex >= operands.size()) return false;
    auto& memOperand = operands[memOpIndex];

    // 全局访问：通常是 [base, #offset] 形式，其中base包含全局变量地址
    if (memOperand.isMemory()) {
        pattern.baseRegister = static_cast<int>(memOperand.getValue());
        pattern.exactOffset = memOperand.getOffset();
        pattern.indexRegister = -1;
        pattern.scaleShift = 0;
        return true;
    } else if (memOperand.isLabel()) {
        // 直接的全局符号引用
        pattern.baseRegister = -1; // 没有基址寄存器
        pattern.exactOffset = 0;
        pattern.indexRegister = -1;
        pattern.scaleShift = 0;
        return true;
    }

    return false;
}

bool ARMLoopPrefetchOptimization::analyzeArrayAccess(ARMInstruction* instr, MemoryAccessPattern& pattern) {
    auto& operands = instr->getOperands();
    size_t memOpIndex = (instr->getType() == ARMInstrType::LDR ||
                        instr->getType() == ARMInstrType::LDP) ? 1 : 0;

    if (memOpIndex >= operands.size()) return false;
    auto& memOperand = operands[memOpIndex];

    // 数组访问：[base, index, lsl #scale] 或简单的 [base, #offset]
    if (memOperand.isMemory()) {
        pattern.baseRegister = static_cast<int>(memOperand.getValue());
        pattern.exactOffset = memOperand.getOffset();

        // 在当前的ARMOperand实现中，我们无法直接获取索引寄存器信息
        // 这是一个简化的实现，假设所有内存访问都可能是数组访问
        pattern.indexRegister = -1; // 暂时无法确定索引寄存器
        pattern.scaleShift = 0;     // 暂时无法确定缩放

        // 如果有偏移量，可能是数组访问
        if (pattern.exactOffset != 0) {
            return true;
        }

        // 即使没有偏移量，也可能是简单的指针解引用，也值得考虑预取
        return true;
    }

    return false;
}

bool ARMLoopPrefetchOptimization::isLoopVariable(int reg, Analysis::LoopInfo* loop) {
    if (reg < 0 || !loop) return false;

    // 在循环中查找对该寄存器的递增/递减操作
    for (ARMBasicBlock* block : loop->blocks) {
        for (auto& instr : block->getInstructions()) {
            ARMInstruction* armInstr = static_cast<ARMInstruction*>(instr.get());

            // 查找 ADD reg, reg, #constant 或 SUB reg, reg, #constant 模式
            if ((armInstr->getType() == ARMInstrType::ADD ||
                 armInstr->getType() == ARMInstrType::SUB) &&
                armInstr->getOperands().size() >= 3) {

                auto& dst = armInstr->getOperands()[0];
                auto& src1 = armInstr->getOperands()[1];
                auto& src2 = armInstr->getOperands()[2];

                if (dst.isRegister() && src1.isRegister() && src2.isImmediate() &&
                    dst.getValue() == reg && src1.getValue() == reg) {

                    Utils::Debug::debug("ARMLoopPrefetchOptimization: 发现循环变量 r" +
                                       std::to_string(reg) + " 在基本块 " + block->getName());
                    return true; // 找到循环变量递增/递减
                }
            }

            // 也检查 MOV reg, reg + #constant 形式（如果存在）
            if (armInstr->getType() == ARMInstrType::MOV &&
                armInstr->getOperands().size() >= 2) {

                auto& dst = armInstr->getOperands()[0];
                auto& src = armInstr->getOperands()[1];

                // 这里可以扩展检查更复杂的循环变量模式
                // 暂时保持简单的实现
            }
        }
    }

    return false;
}

int ARMLoopPrefetchOptimization::calculateAccessStride(const MemoryAccessPattern& pattern) {
    int baseStride = 4; // 默认32位访问

    // 根据指令类型调整步长
    if (pattern.instruction->getType() == ARMInstrType::LDP ||
        pattern.instruction->getType() == ARMInstrType::STP) {
        baseStride = 8; // 64位对访问
    }

    // 应用缩放（如果有的话）
    if (pattern.scaleShift > 0) {
        baseStride <<= pattern.scaleShift;
    }

    // 如果使用循环变量，尝试分析循环变量的递增步长
    if (pattern.usesLoopVariable && pattern.loopVariableReg >= 0) {
        int loopStride = analyzeLoopVariableStride(pattern.loopVariableReg, pattern.loop);
        if (loopStride > 0) {
            // 循环变量步长 * 数据类型大小
            return loopStride * baseStride;
        }
    }

    // 对于非循环变量访问，返回基础步长
    return baseStride;
}

int ARMLoopPrefetchOptimization::analyzeLoopVariableStride(int reg, Analysis::LoopInfo* loop) {
    if (reg < 0 || !loop) return 1;

    // 查找循环变量的递增/递减步长
    for (ARMBasicBlock* block : loop->blocks) {
        for (auto& instr : block->getInstructions()) {
            ARMInstruction* armInstr = static_cast<ARMInstruction*>(instr.get());

            if ((armInstr->getType() == ARMInstrType::ADD ||
                 armInstr->getType() == ARMInstrType::SUB) &&
                armInstr->getOperands().size() >= 3) {

                auto& dst = armInstr->getOperands()[0];
                auto& src1 = armInstr->getOperands()[1];
                auto& src2 = armInstr->getOperands()[2];

                if (dst.isRegister() && src1.isRegister() && src2.isImmediate() &&
                    dst.getValue() == reg && src1.getValue() == reg) {

                    int stride = static_cast<int>(src2.getValue());
                    if (armInstr->getType() == ARMInstrType::SUB) {
                        stride = -stride; // 递减
                    }

                    Utils::Debug::debug("ARMLoopPrefetchOptimization: 循环变量 r" +
                                       std::to_string(reg) + " 步长: " + std::to_string(stride));
                    return std::abs(stride); // 返回绝对值
                }
            }
        }
    }

    return 1; // 默认步长为1
}

int ARMLoopPrefetchOptimization::estimateLoopTripCount(Analysis::LoopInfo* loop) const {
    if (!loop || loop->blocks.empty()) {
        return MIN_LOOP_TRIP_COUNT;
    }

    // 简化的循环迭代次数估计
    // 基于循环嵌套层级和执行频率
    double avgFrequency = 0.0;
    int blockCount = 0;

    for (ARMBasicBlock* block : loop->blocks) {
        const auto& blockInfo = controlFlowInfo->getBlockInfo(block);
        avgFrequency += blockInfo.executionFrequency;
        blockCount++;
    }

    if (blockCount > 0) {
        avgFrequency /= blockCount;

        // 估计迭代次数：平均频率除以嵌套权重
        // 嵌套层级越深，单次循环的迭代次数可能越少
        double nestingFactor = std::pow(10.0, loop->nestingLevel);
        int estimatedTripCount = static_cast<int>(avgFrequency / nestingFactor);

        // 限制在合理范围内
        estimatedTripCount = std::max(estimatedTripCount, MIN_LOOP_TRIP_COUNT);
        estimatedTripCount = std::min(estimatedTripCount, 10000); // 最大10000次迭代

        Utils::Debug::debug("ARMLoopPrefetchOptimization: 估计循环迭代次数: " +
                           std::to_string(estimatedTripCount) +
                           " (嵌套层级: " + std::to_string(loop->nestingLevel) +
                           ", 平均频率: " + std::to_string(avgFrequency) + ")");

        return estimatedTripCount;
    }

    return MIN_LOOP_TRIP_COUNT; // 默认最小迭代次数
}

bool ARMLoopPrefetchOptimization::shouldInsertPrefetch(const MemoryAccessPattern& pattern) {
    // 1. 必须是规律访问
    if (!pattern.isRegularAccess) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过非规律访问");
        return false;
    }

    // 2. 检查循环嵌套层级（接受所有循环，包括顶层循环）
    // 注意：顶层循环的nestingLevel可能是0，这是正常的
    if (pattern.loop->nestingLevel < 0) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过无效的循环嵌套层级");
        return false;
    }

    // 3. 检查访问步长（只对合适的步长进行预取）
    if (pattern.stride <= 0 || pattern.stride < 16 || pattern.stride > CACHE_LINE_SIZE) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过步长不合适的访问 (步长: " +
                           std::to_string(pattern.stride) + " 字节，要求16-64字节)");
        stats.rejectedByStride++;
        return false;
    }

    // 4. 检查基本块执行频率（只在高频基本块中预取）
    const auto& blockInfo = controlFlowInfo->getBlockInfo(pattern.block);
    if (blockInfo.executionFrequency < MIN_EXECUTION_FREQUENCY) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过低频基本块 (频率: " +
                           std::to_string(blockInfo.executionFrequency) + ")");
        stats.rejectedByFrequency++;
        return false;
    }

    // 5. 估计循环迭代次数（只在迭代次数足够的循环中预取）
    int tripCount = estimateLoopTripCount(pattern.loop);
    if (tripCount < MIN_LOOP_TRIP_COUNT) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过迭代次数过少的循环 (迭代次数: " +
                           std::to_string(tripCount) + ")");
        stats.rejectedByTripCount++;
        return false;
    }

    // 6. 成本效益分析（确保预取的收益大于成本）
    if (!isProfitableToPrefetch(pattern)) {
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过成本效益不佳的预取");
        stats.rejectedByCostBenefit++;
        return false;
    }

    // 7. 特殊情况：栈访问通常不需要预取（已经在缓存中）
    if (pattern.accessType == MemoryAccessPattern::STACK_ACCESS &&
        std::abs(pattern.exactOffset) < 1024) { // 小于1KB的栈访问
        Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过小范围栈访问");
        return false;
    }

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 决定插入预取指令");
    return true;
}

bool ARMLoopPrefetchOptimization::isProfitableToPrefetch(const MemoryAccessPattern& pattern) {
    double benefit = estimatePrefetchBenefit(pattern);
    double cost = estimatePrefetchCost(pattern);

    // 收益必须显著超过成本才值得预取（提高门槛）
    bool profitable = benefit > cost * 2.0;

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 成本效益分析 - 收益: " +
                       std::to_string(benefit) + ", 成本: " + std::to_string(cost) +
                       ", 是否有利: " + (profitable ? "是" : "否"));

    return profitable;
}

double ARMLoopPrefetchOptimization::estimatePrefetchBenefit(const MemoryAccessPattern& pattern) {
    double baseBenefit = 10.0; // 基础收益分数

    // 1. 根据访问频率调整收益
    // 访问频率越高，预取的收益越大，但不要过度惩罚低频访问
    double frequencyFactor = std::max(1.0, pattern.accessFrequency / 10.0);
    baseBenefit *= std::min(frequencyFactor, 5.0); // 最大5倍增益

    // 2. 根据循环嵌套层级调整收益
    // 嵌套层级越深，内存访问的重要性越高
    double nestingFactor = std::pow(2.0, pattern.loop->nestingLevel);
    baseBenefit *= nestingFactor;

    // 3. 根据访问类型调整收益
    switch (pattern.accessType) {
        case MemoryAccessPattern::ARRAY_ACCESS:
            baseBenefit *= 2.0; // 数组访问最有可能受益于预取
            break;
        case MemoryAccessPattern::GLOBAL_ACCESS:
            baseBenefit *= 1.5; // 全局变量访问也有较好收益
            break;
        case MemoryAccessPattern::STACK_ACCESS:
            baseBenefit *= 0.5; // 栈访问通常已经在缓存中
            break;
        default:
            baseBenefit *= 1.0; // 其他访问保持基础收益
            break;
    }

    // 4. 根据访问步长调整收益
    // 步长适中的访问更容易受益于预取
    if (pattern.stride > 0 && pattern.stride <= CACHE_LINE_SIZE) {
        baseBenefit *= 1.5; // 步长在一个缓存行内，收益较高
    } else if (pattern.stride <= CACHE_LINE_SIZE * 2) {
        baseBenefit *= 1.2; // 步长在两个缓存行内，收益中等
    } else {
        baseBenefit *= 0.8; // 步长过大，收益降低
    }

    // 5. 根据循环变量使用情况调整收益
    if (pattern.usesLoopVariable) {
        baseBenefit *= 1.3; // 使用循环变量的访问更规律，收益更高
    }

    // 6. 根据估计的循环迭代次数调整收益
    int tripCount = estimateLoopTripCount(pattern.loop);
    if (tripCount >= 100) {
        baseBenefit *= 2.0; // 高迭代次数，收益显著
    } else if (tripCount >= 50) {
        baseBenefit *= 1.5; // 中等迭代次数，收益中等
    }

    return baseBenefit;
}

double ARMLoopPrefetchOptimization::estimatePrefetchCost(const MemoryAccessPattern& pattern) {
    double baseCost = 1.0; // 基础成本分数

    // 1. 指令执行成本
    // 每个预取指令都有执行开销
    baseCost += 0.5; // 预取指令的执行成本

    // 2. 内存带宽成本
    // 预取会消耗内存带宽
    baseCost += 1.0; // 内存带宽成本

    // 3. 缓存污染风险
    // 根据访问步长评估缓存污染的风险
    if (pattern.stride > CACHE_LINE_SIZE) {
        // 大步长访问可能导致缓存污染
        double pollutionFactor = static_cast<double>(pattern.stride) / CACHE_LINE_SIZE;
        baseCost += pollutionFactor * 2.0; // 缓存污染成本
    }

    // 4. 预取准确性成本
    // 如果预取不准确，会浪费资源
    if (!pattern.usesLoopVariable) {
        baseCost += 1.5; // 非循环变量访问的预取准确性较低
    }

    // 5. 循环嵌套层级成本
    // 深度嵌套的循环中，预取指令会被执行更多次
    if (pattern.loop->nestingLevel >= 3) {
        baseCost += pattern.loop->nestingLevel * 0.5; // 深度嵌套的额外成本
    }

    // 6. 访问类型相关成本
    switch (pattern.accessType) {
        case MemoryAccessPattern::STACK_ACCESS:
            baseCost += 3.0; // 大幅增加栈访问的成本惩罚（栈通常在L1缓存中）
            break;
        case MemoryAccessPattern::GLOBAL_ACCESS:
            baseCost += 0.5; // 全局访问预取成本中等
            break;
        case MemoryAccessPattern::ARRAY_ACCESS:
            baseCost += 0.2; // 数组访问预取成本较低
            break;
        default:
            baseCost += 1.0; // 其他访问的默认成本
            break;
    }

    // 7. 频率相关成本
    // 高频访问的预取成本相对较低（摊销效应）
    if (pattern.accessFrequency > 100) {
        baseCost *= 0.8; // 高频访问降低相对成本
    } else if (pattern.accessFrequency < 20) {
        baseCost *= 1.5; // 低频访问增加相对成本
    }

    return baseCost;
}

::ARM::Opcode ARMLoopPrefetchOptimization::selectPrefetchType(const MemoryAccessPattern& pattern) {
    // ARM64使用统一的PRFM指令，预取类型通过操作数指定
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 选择PRFM指令（ARM64预取）");
    return ::ARM::Opcode::PRFM;

    // 注意：PLI（指令预取）在数据预取优化中通常不使用
}

int ARMLoopPrefetchOptimization::calculatePrefetchDistance(const MemoryAccessPattern& pattern) {
    int prefetchDistance = DEFAULT_PREFETCH_DISTANCE; // 默认2个缓存行

    // 1. 根据循环嵌套层级调整预取距离
    if (pattern.loop->nestingLevel >= 3) {
        // 深度嵌套循环，减少预取距离避免缓存污染
        prefetchDistance = CACHE_LINE_SIZE; // 1个缓存行
    } else if (pattern.loop->nestingLevel >= 2) {
        // 中等嵌套，适中的预取距离
        prefetchDistance = CACHE_LINE_SIZE + CACHE_LINE_SIZE / 2; // 1.5个缓存行
    }

    // 2. 根据访问步长调整预取距离
    if (pattern.stride > 0) {
        // 确保预取距离是步长的整数倍，提高预取效率
        int cacheLines = std::max(1, prefetchDistance / pattern.stride);
        prefetchDistance = cacheLines * pattern.stride;

        // 如果步长很大，减少预取距离
        if (pattern.stride > CACHE_LINE_SIZE) {
            prefetchDistance = pattern.stride; // 只预取下一个访问
        }
    }

    // 3. 根据循环迭代次数调整预取距离
    int tripCount = estimateLoopTripCount(pattern.loop);
    if (tripCount < 20) {
        // 迭代次数较少，减少预取距离
        prefetchDistance = std::min(prefetchDistance, CACHE_LINE_SIZE);
    } else if (tripCount > 100) {
        // 迭代次数很多，可以增加预取距离
        prefetchDistance = std::min(prefetchDistance * 2, MAX_PREFETCH_DISTANCE);
    }

    // 4. 根据访问类型调整预取距离
    switch (pattern.accessType) {
        case MemoryAccessPattern::ARRAY_ACCESS:
            // 数组访问通常有很好的空间局部性，可以预取更远
            break; // 保持默认距离
        case MemoryAccessPattern::GLOBAL_ACCESS:
            // 全局变量访问，适中的预取距离
            prefetchDistance = std::min(prefetchDistance, DEFAULT_PREFETCH_DISTANCE);
            break;
        case MemoryAccessPattern::STACK_ACCESS:
            // 栈访问通常已经在缓存中，减少预取距离
            prefetchDistance = std::min(prefetchDistance, CACHE_LINE_SIZE);
            break;
        default:
            // 其他访问类型，保守的预取距离
            prefetchDistance = std::min(prefetchDistance, CACHE_LINE_SIZE);
            break;
    }

    // 5. 限制在合理范围内
    prefetchDistance = std::max(prefetchDistance, CACHE_LINE_SIZE); // 最小1个缓存行
    prefetchDistance = std::min(prefetchDistance, MAX_PREFETCH_DISTANCE); // 最大4个缓存行

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 计算预取距离: " +
                       std::to_string(prefetchDistance) + " 字节 (" +
                       std::to_string(prefetchDistance / CACHE_LINE_SIZE) + " 个缓存行)");

    return prefetchDistance;
}

ARMBasicBlock* ARMLoopPrefetchOptimization::findOptimalInsertionBlock(const MemoryAccessPattern& pattern) {
    // 1. 优先选择循环头进行预取
    // 在循环头插入预取指令可以在每次迭代开始时预取下一次迭代的数据
    if (pattern.loop->header &&
        pattern.loop->blocks.find(pattern.loop->header) != pattern.loop->blocks.end()) {

        Utils::Debug::debug("ARMLoopPrefetchOptimization: 选择循环头作为插入点: " +
                           pattern.loop->header->getName());
        return pattern.loop->header;
    }

    // 2. 如果循环头不可用，选择包含原始访问的基本块
    // 在原始访问之前插入预取指令
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 选择原始访问所在基本块作为插入点: " +
                       pattern.block->getName());
    return pattern.block;
}

size_t ARMLoopPrefetchOptimization::findOptimalInsertionPoint(ARMBasicBlock* block, const MemoryAccessPattern& pattern) {
    auto& instructions = block->getInstructions();

    // 1. 如果是在原始访问的基本块中，在原始指令之前插入
    if (block == pattern.block) {
        for (size_t i = 0; i < instructions.size(); ++i) {
            if (instructions[i].get() == pattern.instruction) {
                Utils::Debug::debug("ARMLoopPrefetchOptimization: 在原始指令前插入，位置: " +
                                   std::to_string(i));
                return i; // 在原始指令之前插入
            }
        }
    }

    // 2. 否则在基本块开始处插入
    // 简化实现：直接在基本块开始处插入
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 在基本块开始处插入，位置: 0");
    return 0;

    // 3. 如果基本块为空或只有标签，在末尾插入
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 在基本块末尾插入，位置: " +
                       std::to_string(instructions.size()));
    return instructions.size();
}

std::unique_ptr<ARMInstruction> ARMLoopPrefetchOptimization::createPrefetchInstruction(
    const MemoryAccessPattern& pattern, int prefetchDistance) {

    // 1. 选择预取指令类型
    ::ARM::Opcode opcode = selectPrefetchType(pattern);

    // 2. 创建ARM64 PRFM指令
    auto prefetchInstr = std::make_unique<ARMInstruction>(opcode);

    // 3. 添加预取操作类型操作数（ARM64特有）
    std::string prfop = pattern.isWriteAccess ? "pstl1keep" : "pldl1keep";
    ARMOperand prfopOperand = ARMOperand::createLabel(prfop);
    prefetchInstr->addOperand(prfopOperand);

    // 4. 构造预取地址操作数
    ARMOperand prefetchAddr = constructPrefetchAddress(pattern, prefetchDistance);

    // 5. 添加地址操作数到指令
    prefetchInstr->addOperand(prefetchAddr);

    std::string opcodeStr = pattern.isWriteAccess ? "PRFM pstl1keep" : "PRFM pldl1keep";
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 创建预取指令 " + opcodeStr +
                       " 预取距离: " + std::to_string(prefetchDistance));

    return prefetchInstr;
}

std::string ARMLoopPrefetchOptimization::generatePrefetchKey(const MemoryAccessPattern& pattern, int prefetchDistance) const {
    // 生成预取地址的唯一标识符，用于去重
    Utils::Debug::debug("ARMLoopPrefetchOptimization: 🔑 开始生成预取键");

    std::string key;

    // 1. 基础地址信息
    if (pattern.baseRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
        key += "base_r" + std::to_string(pattern.baseRegister);
        Utils::Debug::debug("  添加基址寄存器: r" + std::to_string(pattern.baseRegister));
    } else {
        Utils::Debug::debug("  ⚠️ 没有基址寄存器");
    }

    if (pattern.indexRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
        key += "_idx_r" + std::to_string(pattern.indexRegister);
        Utils::Debug::debug("  添加索引寄存器: r" + std::to_string(pattern.indexRegister));
    }

    // 2. 偏移量信息
    key += "_offset_" + std::to_string(pattern.exactOffset);
    Utils::Debug::debug("  添加偏移量: " + std::to_string(pattern.exactOffset));

    // 3. 预取距离
    key += "_dist_" + std::to_string(prefetchDistance);
    Utils::Debug::debug("  添加预取距离: " + std::to_string(prefetchDistance));

    // 4. 访问类型
    std::string accessTypeStr;
    switch (pattern.accessType) {
        case MemoryAccessPattern::STACK_ACCESS:
            key += "_stack";
            accessTypeStr = "栈访问";
            break;
        case MemoryAccessPattern::GLOBAL_ACCESS:
            key += "_global";
            accessTypeStr = "全局访问";
            break;
        case MemoryAccessPattern::ARRAY_ACCESS:
            key += "_array";
            accessTypeStr = "数组访问";
            break;
        case MemoryAccessPattern::POINTER_ACCESS:
            key += "_pointer";
            accessTypeStr = "指针访问";
            break;
        default:
            key += "_unknown";
            accessTypeStr = "未知访问";
            break;
    }
    Utils::Debug::debug("  添加访问类型: " + accessTypeStr);

    // 5. 读写类型
    std::string rwType = pattern.isWriteAccess ? "_write" : "_read";
    key += rwType;
    Utils::Debug::debug("  添加读写类型: " + std::string(pattern.isWriteAccess ? "写" : "读"));

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 🔑 生成的预取键: " + key);

    return key;
}

ARMOperand ARMLoopPrefetchOptimization::constructPrefetchAddress(
    const MemoryAccessPattern& pattern, int prefetchDistance) {

    Utils::Debug::debug("ARMLoopPrefetchOptimization: 🔧 开始构造预取地址");
    Utils::Debug::debug("  输入参数:");
    Utils::Debug::debug("    - 基址寄存器: " + std::to_string(pattern.baseRegister));
    Utils::Debug::debug("    - 索引寄存器: " + std::to_string(pattern.indexRegister));
    Utils::Debug::debug("    - 精确偏移: " + std::to_string(pattern.exactOffset));
    Utils::Debug::debug("    - 预取距离: " + std::to_string(prefetchDistance));
    Utils::Debug::debug("    - 访问类型: " + std::to_string(static_cast<int>(pattern.accessType)));

    switch (pattern.accessType) {
        case MemoryAccessPattern::STACK_ACCESS:
        case MemoryAccessPattern::GLOBAL_ACCESS:
        case MemoryAccessPattern::POINTER_ACCESS:
            // 栈访问、全局访问和指针访问：[base, #(offset + prefetchDistance)]
            if (pattern.baseRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
                int finalOffset = pattern.exactOffset + prefetchDistance;
                Utils::Debug::debug("ARMLoopPrefetchOptimization: 构造内存预取地址 [r" +
                                   std::to_string(pattern.baseRegister) + ", #" +
                                   std::to_string(finalOffset) + "]");
                return ARMOperand::createMemory(
                    pattern.baseRegister,
                    finalOffset
                );
            } else {
                // 如果没有基址寄存器，使用默认的内存操作数
                Utils::Debug::debug("ARMLoopPrefetchOptimization: ⚠️ 没有基址寄存器，使用默认地址 [r0, #" +
                                   std::to_string(prefetchDistance) + "]");
                return ARMOperand::createMemory(0, prefetchDistance);
            }

        case MemoryAccessPattern::ARRAY_ACCESS:
            // 数组访问：更复杂的寻址模式
            if (pattern.baseRegister != -1) {  // -1表示无寄存器，负数是正常的物理寄存器
                if (pattern.indexRegister != -1) {
                    // 有索引寄存器的情况：[base, index] + prefetchDistance
                    // 由于当前ARMOperand不直接支持复杂寻址，简化为基址+偏移
                    Utils::Debug::debug("ARMLoopPrefetchOptimization: 构造数组预取地址（简化） [r" +
                                       std::to_string(pattern.baseRegister) + ", #" +
                                       std::to_string(pattern.exactOffset + prefetchDistance) + "]");
                    return ARMOperand::createMemory(
                        pattern.baseRegister,
                        pattern.exactOffset + prefetchDistance
                    );
                } else {
                    // 没有索引寄存器：[base, #(offset + prefetchDistance)]
                    Utils::Debug::debug("ARMLoopPrefetchOptimization: 构造简单数组预取地址 [r" +
                                       std::to_string(pattern.baseRegister) + ", #" +
                                       std::to_string(pattern.exactOffset + prefetchDistance) + "]");
                    return ARMOperand::createMemory(
                        pattern.baseRegister,
                        pattern.exactOffset + prefetchDistance
                    );
                }
            } else {
                // 没有基址寄存器，使用默认操作数
                return ARMOperand::createMemory(0, prefetchDistance);
            }

        default:
            // 未知访问类型，使用默认的内存操作数
            Utils::Debug::debug("ARMLoopPrefetchOptimization: 构造默认预取地址（未知类型）");
            return ARMOperand::createMemory(0, prefetchDistance);
    }
}

bool ARMLoopPrefetchOptimization::insertPrefetchInstructions(const std::vector<MemoryAccessPattern>& patterns) {
    bool changed = false;

    // 用于去重的数据结构：记录已经预取的地址
    std::set<std::string> insertedPrefetches;

    // 按循环分组处理，避免在同一循环中插入过多预取指令
    std::map<ARMBasicBlock*, std::vector<MemoryAccessPattern>> patternsByLoop;
    for (const auto& pattern : patterns) {
        ARMBasicBlock* loopHeader = findOptimalInsertionBlock(pattern);
        patternsByLoop[loopHeader].push_back(pattern);
    }

    // 为每个循环处理预取指令
    for (auto& [insertionBlock, loopPatterns] : patternsByLoop) {
        // 限制每个循环最多插入的预取指令数量（更保守）
        const int MAX_PREFETCHES_PER_LOOP = 1;
        int insertedCount = 0;
        size_t currentInsertionPoint = 0;

        Utils::Debug::debug("ARMLoopPrefetchOptimization: 处理循环 " + insertionBlock->getName() +
                           " 有 " + std::to_string(loopPatterns.size()) + " 个候选");

        for (const auto& pattern : loopPatterns) {
            if (insertedCount >= MAX_PREFETCHES_PER_LOOP) {
                Utils::Debug::debug("ARMLoopPrefetchOptimization: 达到循环预取指令数量限制，跳过剩余候选");
                break;
            }

            // 1. 计算预取距离
            int prefetchDistance = calculatePrefetchDistance(pattern);

            // 2. 生成预取地址的唯一标识符（用于去重）
            std::string prefetchKey = generatePrefetchKey(pattern, prefetchDistance);

            // 3. 检查是否已经插入了相同的预取
            if (insertedPrefetches.find(prefetchKey) != insertedPrefetches.end()) {
                Utils::Debug::debug("ARMLoopPrefetchOptimization: 跳过重复的预取地址: " + prefetchKey);
                continue;
            }

            // 4. 创建预取指令
            auto prefetchInstr = createPrefetchInstruction(pattern, prefetchDistance);
            if (!prefetchInstr) {
                Utils::Debug::warn("ARMLoopPrefetchOptimization: 创建预取指令失败");
                continue;
            }

            // 5. 插入指令到基本块
            try {
                insertionBlock->insertInstruction(currentInsertionPoint, std::move(prefetchInstr));

                // 6. 记录已插入的预取，避免重复
                insertedPrefetches.insert(prefetchKey);
                insertedCount++;
                currentInsertionPoint++; // 下一个预取指令插入到后面的位置

                // 7. 更新统计信息
                stats.prefetchInstructionsInserted++;
                if (pattern.isWriteAccess) {
                    stats.pldwInstructions++;
                } else {
                    stats.pldInstructions++;
                }

                switch (pattern.accessType) {
                    case MemoryAccessPattern::STACK_ACCESS:
                        stats.stackPrefetches++;
                        break;
                    case MemoryAccessPattern::GLOBAL_ACCESS:
                        stats.globalPrefetches++;
                        break;
                    case MemoryAccessPattern::ARRAY_ACCESS:
                        stats.arrayPrefetches++;
                        break;
                    default:
                        break;
                }

                changed = true;

                Utils::Debug::debug("ARMLoopPrefetchOptimization: 成功插入预取指令到基本块 " +
                                   insertionBlock->getName() + " 位置 " + std::to_string(currentInsertionPoint-1) +
                                   " 地址: " + prefetchKey);

            } catch (const std::exception& e) {
                Utils::Debug::warn("ARMLoopPrefetchOptimization: 插入预取指令失败: " + std::string(e.what()));
            }
        }

        Utils::Debug::debug("ARMLoopPrefetchOptimization: 循环 " + insertionBlock->getName() +
                           " 实际插入了 " + std::to_string(insertedCount) + " 个预取指令");
    }

    return changed;
}

} // namespace ARM
} // namespace Target
