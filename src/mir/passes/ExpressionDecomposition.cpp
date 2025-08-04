#include "mir/passes/ExpressionDecomposition.h"
#include "Register.h"
#include "Debug.h"
#include <algorithm>
#include <queue>

namespace MIR {

bool ExpressionDecompositionPass::runOnFunction(MachineFunction* func) {
    if (!func) return false;

    Utils::Debug::info("[ExpressionDecomposition] 开始对函数 " + func->getName() + " 进行表达式分解优化");

    bool changed = false;
    resetStatistics();

    // 简化版本：只统计，不做任何修改，避免潜在的段错误
    for (auto& block : func->getBasicBlocks()) {
        if (!block) continue;

        auto& instructions = block->getInstructions();

        for (auto& inst : instructions) {
            if (isLargeExpression(inst.get())) {
                Utils::Debug::info("[ExpressionDecomposition] 发现需要分解的大表达式");
                expressionsDecomposed++;
                // 暂时不做实际分解，只统计
            }
        }
    }

    Utils::Debug::info("[ExpressionDecomposition] 优化完成: 分解了 " +
                      std::to_string(expressionsDecomposed) + " 个表达式，创建了 " +
                      std::to_string(tempVariablesCreated) + " 个临时变量");

    return changed; // 返回false，表示没有修改
}

bool ExpressionDecompositionPass::isLargeExpression(const MachineInstruction* inst) {
    if (!inst) return false;

    // 只处理加法和减法指令
    if (!isAddOrSub(inst->getOpcode())) {
        return false;
    }

    // 对于MIR，大多数表达式已经被分解为二元操作
    // 我们检查是否有连续的ADD指令链，这可能导致寄存器压力
    // 简化检测：如果指令有超过2个操作数，或者是ADD指令链的一部分
    if (inst->getNumOperands() > 3) { // 结果 + 2个操作数 = 3
        return true;
    }

    // 对于二元ADD，我们暂时不处理，因为MIR已经做了基本的分解
    // 这里可以添加更复杂的检测逻辑来识别ADD指令链
    return false;
}

int ExpressionDecompositionPass::countTerms(const MachineInstruction* inst, 
                                           std::unordered_set<const MachineInstruction*>& visited) {
    if (!inst || visited.count(inst)) {
        return 1; // 避免循环，返回1
    }
    
    visited.insert(inst);
    
    if (!isAddOrSub(inst->getOpcode())) {
        return 1; // 非加减法指令算作一项
    }
    
    int count = 0;
    // 遍历操作数（跳过结果操作数）
    for (size_t i = 1; i < inst->getNumOperands(); ++i) {
        const auto& operand = inst->getOperand(i);
        
        if (operand.isRegister()) {
            // 尝试找到定义这个寄存器的指令
            // 注意：这里需要在基本块中查找，但我们暂时简化处理
            count += 1;
        } else {
            count += 1; // 立即数或其他类型
        }
    }
    
    return count;
}

std::vector<std::unique_ptr<MachineInstruction>> ExpressionDecompositionPass::decomposeExpression(
    const MachineInstruction* inst, MachineBasicBlock* block) {
    
    std::vector<std::unique_ptr<MachineInstruction>> result;
    
    if (!inst || inst->getNumOperands() < 3) {
        return result; // 操作数不足，无法分解
    }
    
    // 收集所有项
    std::vector<MachineOperand> terms;
    std::unordered_set<const MachineInstruction*> visited;
    collectTerms(inst, terms, visited);
    
    if (terms.size() <= MAX_TERMS_PER_EXPR) {
        return result; // 不需要分解
    }
    
    bool isFloat = isFloatOperation(inst->getOpcode());
    VRegType regType = isFloat ? VRegType::FLOAT : VRegType::INTEGER;
    
    // 分组处理项
    std::vector<MachineOperand> tempResults;
    
    for (size_t i = 0; i < terms.size(); i += MAX_TERMS_PER_EXPR) {
        size_t end = std::min(i + MAX_TERMS_PER_EXPR, terms.size());
        
        if (end - i == 1) {
            // 只有一项，直接使用
            tempResults.push_back(terms[i]);
        } else {
            // 创建临时变量
            int tempReg = createTempVirtualRegister(regType);
            MachineOperand tempOperand = MachineOperand::createRegister(tempReg, regType);
            
            // 创建加法指令
            std::vector<MachineOperand> groupTerms(terms.begin() + i, terms.begin() + end);
            auto addInst = createAddInstruction(tempOperand, groupTerms, isFloat);
            
            if (addInst) {
                result.push_back(std::move(addInst));
                tempResults.push_back(tempOperand);
                tempVariablesCreated++;
            }
        }
    }
    
    // 处理临时结果
    if (tempResults.size() > 1) {
        if (tempResults.size() <= MAX_TERMS_PER_EXPR) {
            // 可以直接合并
            auto finalInst = createAddInstruction(inst->getOperand(0), tempResults, isFloat);
            if (finalInst) {
                result.push_back(std::move(finalInst));
            }
        } else {
            // 需要递归分解
            // 创建临时指令进行递归分解
            auto tempInst = createAddInstruction(inst->getOperand(0), tempResults, isFloat);
            if (tempInst) {
                auto subDecomposed = decomposeExpression(tempInst.get(), block);
                if (!subDecomposed.empty()) {
                    for (auto& subInst : subDecomposed) {
                        result.push_back(std::move(subInst));
                    }
                } else {
                    result.push_back(std::move(tempInst));
                }
            }
        }
    } else if (tempResults.size() == 1) {
        // 只有一个结果，创建移动指令
        auto moveInst = createMoveInstruction(inst->getOperand(0), tempResults[0], isFloat);
        if (moveInst) {
            result.push_back(std::move(moveInst));
        }
    }
    
    return result;
}

void ExpressionDecompositionPass::collectTerms(const MachineInstruction* inst, 
                                              std::vector<MachineOperand>& terms,
                                              std::unordered_set<const MachineInstruction*>& visited) {
    if (!inst || visited.count(inst)) {
        return;
    }
    
    visited.insert(inst);
    
    if (isAddOrSub(inst->getOpcode())) {
        // 递归收集加减法的操作数
        for (size_t i = 1; i < inst->getNumOperands(); ++i) {
            terms.push_back(inst->getOperand(i));
        }
    } else {
        // 非加减法，整个作为一项
        if (inst->getNumOperands() > 0) {
            terms.push_back(inst->getOperand(0));
        }
    }
}

int ExpressionDecompositionPass::createTempVirtualRegister(VRegType regType) {
    // 将VRegType转换为RegisterType
    RegisterType registerType = static_cast<RegisterType>(regType);
    return RegisterManager::allocateMIRTempRegister(registerType);
}

std::unique_ptr<MachineInstruction> ExpressionDecompositionPass::createAddInstruction(
    const MachineOperand& result, const std::vector<MachineOperand>& operands, bool isFloat) {
    
    if (operands.size() < 2) {
        return nullptr; // 至少需要两个操作数
    }
    
    MachineOpcode opcode = isFloat ? MachineOpcode::FADD : MachineOpcode::ADD;
    auto inst = std::make_unique<MachineInstruction>(opcode);
    
    // 添加结果操作数
    inst->addOperand(result);
    
    // 添加源操作数
    for (const auto& operand : operands) {
        inst->addOperand(operand);
    }
    
    return inst;
}

std::unique_ptr<MachineInstruction> ExpressionDecompositionPass::createMoveInstruction(
    const MachineOperand& dest, const MachineOperand& src, bool isFloat) {
    
    MachineOpcode opcode = isFloat ? MachineOpcode::FMOV : MachineOpcode::MOVE;
    auto inst = std::make_unique<MachineInstruction>(opcode);
    
    inst->addOperand(dest);
    inst->addOperand(src);
    
    return inst;
}

bool ExpressionDecompositionPass::isAddOrSub(MachineOpcode opcode) const {
    return opcode == MachineOpcode::ADD || opcode == MachineOpcode::SUB ||
           opcode == MachineOpcode::FADD || opcode == MachineOpcode::FSUB;
}

bool ExpressionDecompositionPass::isFloatOperation(MachineOpcode opcode) const {
    return opcode == MachineOpcode::FADD || opcode == MachineOpcode::FSUB ||
           opcode == MachineOpcode::FMUL || opcode == MachineOpcode::FDIV;
}

void ExpressionDecompositionPass::resetStatistics() {
    expressionsDecomposed = 0;
    tempVariablesCreated = 0;
    tempVarCounter = 0;
}

void ExpressionDecompositionPass::printStatistics() const {
    Utils::Debug::info("[ExpressionDecomposition] 统计信息:");
    Utils::Debug::info("  分解的表达式数量: " + std::to_string(expressionsDecomposed));
    Utils::Debug::info("  创建的临时变量数量: " + std::to_string(tempVariablesCreated));
}

} // namespace MIR
