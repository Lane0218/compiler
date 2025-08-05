#include "passes/ARMPeepholeOptimization.h"
#include "ARMInstruction.h"
#include "Debug.h"
#include <algorithm>
#include <regex>

namespace Target::ARM {

bool ARMPeepholeOptimization::runOnFunction(ARMFunction* function) {
    Utils::Debug::debug("窥孔优化函数: " + function->getName());

    // 重置统计信息
    optimizedInstructions = 0;
    removedLoadStores = 0;
    optimizedDivisions = 0;
    optimizedModulos = 0;
    removedMoves = 0;
    optimizedArrayAccesses = 0;

    bool changed = false;
    for (auto& bb : function->getBasicBlocks()) {
        changed |= runOnBasicBlock(bb.get());
    }

    if (changed) {
        Utils::Debug::info("函数 " + function->getName() + " 窥孔优化完成:");
        Utils::Debug::info("  - 优化指令总数: " + std::to_string(optimizedInstructions));
        Utils::Debug::info("  - 消除load/store对: " + std::to_string(removedLoadStores));
        Utils::Debug::info("  - 优化除法为右移: " + std::to_string(optimizedDivisions));
        Utils::Debug::info("  - 优化取模为按位与: " + std::to_string(optimizedModulos));
        Utils::Debug::info("  - 消除冗余move: " + std::to_string(removedMoves));
        Utils::Debug::info("  - 优化数组访问: " + std::to_string(optimizedArrayAccesses));
    }

    return changed;
}

std::string ARMPeepholeOptimization::getName() const {
    return "ARMPeepholeOptimization";
}

bool ARMPeepholeOptimization::runOnBasicBlock(ARMBasicBlock* bb) {
    bool changed = true;
    int iterations = 0;
    const int maxIterations = 10; // 防止无限循环
    
    while (changed && iterations < maxIterations) {
        changed = false;
        iterations++;
        
        // 按优先级顺序执行优化
        changed |= optimizeLoadStorePairs(bb);
        changed |= optimizeDivisionToShift(bb);
        changed |= optimizeModuloToAnd(bb);
        changed |= optimizeRedundantMoves(bb);
        changed |= optimizeArrayAccess(bb);
    }
    
    if (iterations >= maxIterations) {
        Utils::Debug::info("窥孔优化达到最大迭代次数限制");
    }

    return iterations > 1; // 如果进行了优化迭代，返回true
}

bool ARMPeepholeOptimization::optimizeLoadStorePairs(ARMBasicBlock* bb) {
    bool changed = false;
    auto& instructions = bb->getInstructions();
    
    for (size_t i = 0; i < instructions.size() - 1; i++) {
        auto inst1 = instructions[i].get();
        auto inst2 = instructions[i + 1].get();
        
        // 模式1: str reg, [addr]; ldr reg, [addr] -> 消除
        if (isStoreInstruction(inst1) && isLoadInstruction(inst2)) {
            if (isRedundantLoadStore(inst1, inst2)) {
                Utils::Debug::debug("消除冗余load/store对: " + inst1->toString() + " + " + inst2->toString());
                
                // 移除load指令，保留store指令
                instructions.erase(instructions.begin() + i + 1);
                removedLoadStores++;
                optimizedInstructions++;
                changed = true;
                continue;
            }
        }
        
        // 模式2: str reg1, [addr]; str reg1, [addr] -> 消除第二个
        if (isStoreInstruction(inst1) && isStoreInstruction(inst2)) {
            if (getMemoryOperand(inst1) == getMemoryOperand(inst2) &&
                getSourceRegister(inst1) == getSourceRegister(inst2)) {
                Utils::Debug::debug("消除重复store: " + inst2->toString());
                
                instructions.erase(instructions.begin() + i + 1);
                removedLoadStores++;
                optimizedInstructions++;
                changed = true;
                continue;
            }
        }
    }
    
    return changed;
}

bool ARMPeepholeOptimization::optimizeDivisionToShift(ARMBasicBlock* bb) {
    // 暂时禁用除法优化，因为需要添加LSR指令到Opcode枚举
    Utils::Debug::debug("除法优化暂时禁用");
    return false;
}

bool ARMPeepholeOptimization::optimizeModuloToAnd(ARMBasicBlock* bb) {
    // 暂时禁用取模优化，因为需要添加AND指令到Opcode枚举
    Utils::Debug::debug("取模优化暂时禁用");
    return false;
}

bool ARMPeepholeOptimization::optimizeRedundantMoves(ARMBasicBlock* bb) {
    bool changed = false;
    auto& instructions = bb->getInstructions();
    
    for (size_t i = 0; i < instructions.size() - 1; i++) {
        auto inst1 = instructions[i].get();
        auto inst2 = instructions[i + 1].get();
        
        if (isRedundantMove(inst1, inst2)) {
            Utils::Debug::debug("消除冗余move: " + inst1->toString() + " + " + inst2->toString());
            
            // 移除两条冗余的move指令
            instructions.erase(instructions.begin() + i, instructions.begin() + i + 2);
            removedMoves += 2;
            optimizedInstructions += 2;
            changed = true;
            
            if (i > 0) i--; // 回退一步重新检查
        }
    }
    
    return changed;
}

bool ARMPeepholeOptimization::optimizeArrayAccess(ARMBasicBlock* bb) {
    bool changed = false;
    auto& instructions = bb->getInstructions();
    
    // 查找重复的数组基地址计算
    for (size_t i = 0; i < instructions.size() - 1; i++) {
        auto inst1 = instructions[i].get();
        auto inst2 = instructions[i + 1].get();
        
        if (isArrayBaseAddressComputation(inst1, inst2)) {
            // 在循环中查找是否有重复的相同计算
            for (size_t j = i + 2; j < instructions.size() - 1; j++) {
                auto inst3 = instructions[j].get();
                auto inst4 = instructions[j + 1].get();
                
                if (inst1->toString() == inst3->toString() && 
                    inst2->toString() == inst4->toString()) {
                    Utils::Debug::debug("发现重复的数组基地址计算，可以优化");
                    // 这里可以标记为可优化，但实际优化需要更复杂的分析
                    optimizedArrayAccesses++;
                    break;
                }
            }
        }
    }
    
    return changed;
}

// 模式匹配辅助方法实现
bool ARMPeepholeOptimization::isRedundantLoadStore(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 检查是否为 str reg, [addr]; ldr reg, [addr] 模式
    if (!isStoreInstruction(inst1) || !isLoadInstruction(inst2)) {
        return false;
    }

    std::string memOp1 = getMemoryOperand(inst1);
    std::string memOp2 = getMemoryOperand(inst2);
    std::string srcReg = getSourceRegister(inst1);
    std::string dstReg = getDestRegister(inst2);

    // 相同内存位置，相同寄存器
    return (memOp1 == memOp2) && (srcReg == dstReg);
}

bool ARMPeepholeOptimization::isDivisionByPowerOfTwo(ARMInstruction* inst, int& power) {
    std::string instStr = inst->toString();

    // 匹配 sdiv rd, rn, #imm 模式
    std::regex divPattern(R"(\s*sdiv\s+\w+,\s*\w+,\s*#(\d+))");
    std::smatch match;

    if (std::regex_match(instStr, match, divPattern)) {
        int divisor = std::stoi(match[1].str());

        // 检查是否为2的幂
        if (divisor > 0 && (divisor & (divisor - 1)) == 0) {
            power = 0;
            int temp = divisor;
            while (temp > 1) {
                temp >>= 1;
                power++;
            }
            return true;
        }
    }

    return false;
}

bool ARMPeepholeOptimization::isModuloByPowerOfTwo(ARMInstruction* inst1, ARMInstruction* inst2, ARMInstruction* /* inst3 */, int& power) {
    // 检查模式: sdiv rd, rn, #imm; msub rd2, rd, #imm, rn
    // 这个模式计算 rn % imm

    std::string inst1Str = inst1->toString();
    std::string inst2Str = inst2->toString();

    std::regex divPattern(R"(\s*sdiv\s+(\w+),\s*(\w+),\s*#(\d+))");
    std::regex msubPattern(R"(\s*msub\s+(\w+),\s*(\w+),\s*#(\d+),\s*(\w+))");

    std::smatch divMatch, msubMatch;

    if (std::regex_match(inst1Str, divMatch, divPattern) &&
        std::regex_match(inst2Str, msubMatch, msubPattern)) {

        std::string divDst = divMatch[1].str();
        std::string divSrc = divMatch[2].str();
        int divisor = std::stoi(divMatch[3].str());

        std::string msubDst = msubMatch[1].str();
        std::string msubSrc1 = msubMatch[2].str();
        int multiplier = std::stoi(msubMatch[3].str());
        std::string msubSrc2 = msubMatch[4].str();

        // 检查是否匹配模运算模式
        if (divDst == msubSrc1 && divisor == multiplier && divSrc == msubSrc2) {
            // 检查是否为2的幂
            if (divisor > 0 && (divisor & (divisor - 1)) == 0) {
                power = 0;
                int temp = divisor;
                while (temp > 1) {
                    temp >>= 1;
                    power++;
                }
                return true;
            }
        }
    }

    return false;
}

bool ARMPeepholeOptimization::isRedundantMove(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 检查模式: mov r1, r2; mov r2, r1 (相互移动)
    if (!isMoveInstruction(inst1) || !isMoveInstruction(inst2)) {
        return false;
    }

    std::string src1 = getSourceRegister(inst1);
    std::string dst1 = getDestRegister(inst1);
    std::string src2 = getSourceRegister(inst2);
    std::string dst2 = getDestRegister(inst2);

    return (src1 == dst2) && (dst1 == src2);
}

bool ARMPeepholeOptimization::isArrayBaseAddressComputation(ARMInstruction* inst1, ARMInstruction* inst2) {
    // 检查模式: adrp reg, symbol; add reg, reg, :lo12:symbol
    std::string inst1Str = inst1->toString();
    std::string inst2Str = inst2->toString();

    return inst1Str.find("adrp") != std::string::npos &&
           inst2Str.find("add") != std::string::npos &&
           inst2Str.find(":lo12:") != std::string::npos;
}

// 工具方法实现
bool ARMPeepholeOptimization::isLoadInstruction(ARMInstruction* inst) {
    std::string instStr = inst->toString();
    return instStr.find("ldr") != std::string::npos;
}

bool ARMPeepholeOptimization::isStoreInstruction(ARMInstruction* inst) {
    std::string instStr = inst->toString();
    return instStr.find("str") != std::string::npos;
}

bool ARMPeepholeOptimization::isDivisionInstruction(ARMInstruction* inst) {
    std::string instStr = inst->toString();
    return instStr.find("sdiv") != std::string::npos || instStr.find("udiv") != std::string::npos;
}

bool ARMPeepholeOptimization::isMoveInstruction(ARMInstruction* inst) {
    std::string instStr = inst->toString();
    return instStr.find("mov") != std::string::npos;
}

std::string ARMPeepholeOptimization::getMemoryOperand(ARMInstruction* inst) {
    std::string instStr = inst->toString();

    // 提取内存操作数 [reg, #offset] 或 [reg]
    std::regex memPattern(R"(\[([^\]]+)\])");
    std::smatch match;

    if (std::regex_search(instStr, match, memPattern)) {
        return match[1].str();
    }

    return "";
}

std::string ARMPeepholeOptimization::getSourceRegister(ARMInstruction* inst) {
    std::string instStr = inst->toString();

    // 简化的寄存器提取，实际实现需要更精确的解析
    std::regex srcPattern(R"(\s*\w+\s+\w+,\s*(\w+))");
    std::smatch match;

    if (std::regex_search(instStr, match, srcPattern)) {
        return match[1].str();
    }

    return "";
}

std::string ARMPeepholeOptimization::getDestRegister(ARMInstruction* inst) {
    std::string instStr = inst->toString();

    // 简化的寄存器提取，实际实现需要更精确的解析
    std::regex dstPattern(R"(\s*\w+\s+(\w+),)");
    std::smatch match;

    if (std::regex_search(instStr, match, dstPattern)) {
        return match[1].str();
    }

    return "";
}

} // namespace Target::ARM
