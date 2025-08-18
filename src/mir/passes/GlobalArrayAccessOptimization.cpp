/**
 * @file GlobalArrayAccessOptimization.cpp
 * @brief 全局数组访存优化Pass的实现
 */

#include "passes/GlobalArrayAccessOptimization.h"
#include "Debug.h"
#include "Register.h"
#include "MIRUtils.h"
#include <algorithm>
#include <iterator>
#include <memory>

namespace MIR {

bool GlobalArrayAccessOptimizationPass::runOnFunction(MachineFunction* func) {
    if (!func) return false;

    // 重置状态
    cleanup();
    resetStatistics();

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                    "Running GlobalArrayAccessOptimization on function: " + func->getName());

    // 1. 收集所有全局数组访存
    auto accesses = collectGlobalArrayAccesses(func);

    if (accesses.empty()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "No global array accesses found in function: " + func->getName());
        return false;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                    "Found " + std::to_string(accesses.size()) + " global array accesses");

    // 2. 简化的优化策略：在entry块插入全局变量访存，删除其他所有访存
    bool changed = optimizeWithEntryBlockInsertion(accesses, func);

    if (!changed) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "No optimization performed");
        return false;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                    "GlobalArrayAccessOptimization completed. Eliminated " +
                    std::to_string(redundantAccessesEliminated) + " redundant accesses");

    return changed;
}

std::vector<GlobalArrayAccess> GlobalArrayAccessOptimizationPass::collectGlobalArrayAccesses(
    MachineFunction* func) {
    
    std::vector<GlobalArrayAccess> accesses;
    
    for (auto& block : func->getBasicBlocks()) {
        if (!block) continue;
        
        auto& instructions = block->getInstructions();
        
        for (auto it = instructions.begin(); it != instructions.end(); ++it) {
            auto* inst = it->get();
            
            // 查找ADRP指令
            if (isAdrpInstruction(inst)) {
                std::string symbol = getGlobalSymbol(inst);
                if (symbol.empty()) continue;
                
                int targetReg = getTargetRegister(inst);
                if (targetReg == -1) continue;
                
                // 查找配对的ADRPL指令
                auto* adrplInst = findMatchingAdrpl(inst, block.get());
                if (adrplInst) {
                    accesses.emplace_back(symbol, inst, adrplInst, targetReg, block.get());
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                                    "Found global array access: " + symbol +
                                    " -> register " + std::to_string(targetReg));
                }
            }
        }
    }
    
    return accesses;
}

bool GlobalArrayAccessOptimizationPass::isAdrpInstruction(const MachineInstruction* inst) const {
    return inst && inst->getOpcode() == MachineOpcode::ADRP;
}

bool GlobalArrayAccessOptimizationPass::isAdrplInstruction(const MachineInstruction* inst) const {
    return inst && inst->getOpcode() == MachineOpcode::ADRPL;
}

MachineInstruction* GlobalArrayAccessOptimizationPass::findMatchingAdrpl(
    MachineInstruction* adrpInst, MachineBasicBlock* block) {
    
    if (!adrpInst || !block) return nullptr;
    
    int adrpTargetReg = getTargetRegister(adrpInst);
    if (adrpTargetReg == -1) return nullptr;
    
    std::string adrpSymbol = getGlobalSymbol(adrpInst);
    if (adrpSymbol.empty()) return nullptr;
    
    auto& instructions = block->getInstructions();
    
    // 从ADRP指令的下一条指令开始查找
    bool foundAdrp = false;
    for (auto& inst : instructions) {
        if (inst.get() == adrpInst) {
            foundAdrp = true;
            continue;
        }
        
        if (!foundAdrp) continue;
        
        // 检查是否为ADRPL指令
        if (isAdrplInstruction(inst.get())) {
            int adrplTargetReg = getTargetRegister(inst.get());
            std::string adrplSymbol = getGlobalSymbol(inst.get());
            
            // 检查目标寄存器和符号是否匹配
            if (adrplTargetReg == adrpTargetReg && 
                isSameGlobalSymbol(adrpSymbol, adrplSymbol)) {
                return inst.get();
            }
        }
        
        // 如果目标寄存器被其他指令重新定义，停止查找
        if (inst->getNumOperands() > 0 && inst->isDefOperand(0)) {
            int defReg = getTargetRegister(inst.get());
            if (defReg == adrpTargetReg) {
                break;
            }
        }
    }
    
    return nullptr;
}

std::string GlobalArrayAccessOptimizationPass::getGlobalSymbol(const MachineInstruction* inst) const {
    if (!inst) return "";
    
    // ADRP指令：操作数1是全局符号
    // ADRPL指令：操作数2是全局符号
    size_t symbolIndex = 1;
    if (inst->getOpcode() == MachineOpcode::ADRPL) {
        symbolIndex = 2;
    }
    
    if (inst->getNumOperands() <= symbolIndex) return "";
    
    const auto& operand = inst->getOperand(symbolIndex);
    if (operand.isGlobal()) {
        return operand.getSymbolName();
    }
    
    return "";
}

int GlobalArrayAccessOptimizationPass::getTargetRegister(const MachineInstruction* inst) const {
    if (!inst || inst->getNumOperands() == 0) return -1;

    const auto& operand = inst->getOperand(0);
    if (operand.isRegister()) {
        return operand.getRegister();
    }

    return -1;
}

bool GlobalArrayAccessOptimizationPass::optimizeWithEntryBlockInsertion(
    const std::vector<GlobalArrayAccess>& accesses, MachineFunction* func) {

    if (accesses.empty() || !func) return false;

    auto& blocks = func->getBasicBlocks();
    if (blocks.empty()) return false;

    MachineBasicBlock* entryBlock = blocks[0].get();
    if (!entryBlock) return false;

    // 1. 收集所有使用的全局符号，并为每个符号选择一个代表性的寄存器
    std::unordered_map<std::string, int> symbolToRegister;
    for (const auto& access : accesses) {
        const std::string& symbol = access.globalSymbol;
        if (symbolToRegister.find(symbol) == symbolToRegister.end()) {
            // 第一次遇到这个符号，保存其寄存器
            symbolToRegister[symbol] = access.targetRegister;
            entryBlockRegisters[symbol] = access.targetRegister;
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                            "Selected register " + std::to_string(access.targetRegister) +
                            " for global symbol: " + symbol);
        }
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                    "Found " + std::to_string(symbolToRegister.size()) + " unique global symbols");

    // 2. 为每个全局符号在entry块开头插入ADRP+ADRPL指令
    bool changed = insertGlobalAccessesInEntryBlock(entryBlock, symbolToRegister, func);

    // 3. 标记所有原有的ADRP+ADRPL指令对为删除，并设置寄存器替换
    for (const auto& access : accesses) {
        instructionsToDelete.insert(access.adrpInst);
        instructionsToDelete.insert(access.adrplInst);

        // 记录寄存器替换：将原寄存器替换为该符号选定的寄存器
        int selectedRegister = symbolToRegister[access.globalSymbol];
        if (access.targetRegister != selectedRegister) {
            registerReplacements[access.targetRegister] = selectedRegister;
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                            "Will replace register " + std::to_string(access.targetRegister) +
                            " with selected register " + std::to_string(selectedRegister) +
                            " for symbol: " + access.globalSymbol);
        }
    }

    // 4. 替换寄存器使用
    if (replaceRegisterUsages(func)) {
        changed = true;
    }

    // 5. 删除标记的指令
    if (removeMarkedInstructions(func)) {
        changed = true;
    }

    // 更新统计信息
    redundantAccessesEliminated = accesses.size() - symbolToRegister.size();
    instructionsRemoved = accesses.size() * 2; // 每个访存包含ADRP+ADRPL
    registersReused = accesses.size() - symbolToRegister.size();

    return changed;
}

bool GlobalArrayAccessOptimizationPass::processRedundantAccesses(
    const std::vector<GlobalArrayAccess>& accesses, MachineFunction* func) {

    bool changed = false;

    for (const auto& access : accesses) {
        const std::string& symbol = access.globalSymbol;

        // 检查是否已经记录了这个符号的第一次访存
        auto it = firstAccesses.find(symbol);
        if (it == firstAccesses.end()) {
            // 这是第一次访存，记录下来
            firstAccesses[symbol] = access;
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                            "Recording first access for symbol: " + symbol +
                            " in register " + std::to_string(access.targetRegister));
        } else {
            // 这是冗余访存，检查是否可以安全优化
            if (canOptimizeAccess(access, it->second, func)) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                                "Found redundant access for symbol: " + symbol +
                                " (register " + std::to_string(access.targetRegister) +
                                " -> " + std::to_string(it->second.targetRegister) + ")");

                instructionsToDelete.insert(access.adrpInst);
                instructionsToDelete.insert(access.adrplInst);

                // 记录寄存器替换：将当前访存的寄存器替换为第一次访存的寄存器
                registerReplacements[access.targetRegister] = it->second.targetRegister;

                redundantAccessesEliminated++;
                instructionsRemoved += 2; // ADRP + ADRPL
                registersReused++;
                changed = true;
            } else {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                                "Cannot optimize access for symbol: " + symbol +
                                " due to control flow constraints");
            }
        }
    }

    return changed;
}

bool GlobalArrayAccessOptimizationPass::replaceRegisterUsages(MachineFunction* func) {
    if (registerReplacements.empty()) return false;
    
    bool changed = false;
    
    for (auto& block : func->getBasicBlocks()) {
        if (!block) continue;
        
        for (auto& inst : block->getInstructions()) {
            if (!inst || instructionsToDelete.count(inst.get())) continue;
            
            // 替换指令中的寄存器使用
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                auto& operand = inst->getOperand(i);
                if (operand.isRegister()) {
                    int regId = operand.getRegister();
                    auto it = registerReplacements.find(regId);
                    if (it != registerReplacements.end()) {
                        // 创建新的操作数替换旧的
                        auto newOperand = MachineOperand::createRegister(it->second, operand.getRegType());
                        inst->setOperand(i, newOperand);
                        changed = true;

                        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                                        "Replaced register " + std::to_string(regId) +
                                        " with " + std::to_string(it->second));
                    }
                }
            }
        }
    }
    
    return changed;
}

bool GlobalArrayAccessOptimizationPass::removeMarkedInstructions(MachineFunction* func) {
    if (instructionsToDelete.empty()) return false;
    
    bool changed = false;
    
    for (auto& block : func->getBasicBlocks()) {
        if (!block) continue;
        
        auto& instructions = block->getInstructions();
        
        // 使用remove_if删除标记的指令
        auto newEnd = std::remove_if(instructions.begin(), instructions.end(),
            [this](const std::unique_ptr<MachineInstruction>& inst) {
                return instructionsToDelete.count(inst.get()) > 0;
            });
        
        if (newEnd != instructions.end()) {
            instructions.erase(newEnd, instructions.end());
            changed = true;
        }
    }
    
    return changed;
}

bool GlobalArrayAccessOptimizationPass::isSameGlobalSymbol(
    const std::string& symbol1, const std::string& symbol2) const {
    return symbol1 == symbol2;
}

MachineInstruction* GlobalArrayAccessOptimizationPass::findAdrpInBlock(
    MachineBasicBlock* block, const std::string& globalSymbol,
    MachineInstruction* beforeInst) const {

    if (!block) return nullptr;

    auto& instructions = block->getInstructions();

    for (auto& inst : instructions) {
        // 如果指定了beforeInst，则只查找在它之前的指令
        if (beforeInst && inst.get() == beforeInst) {
            break;
        }

        if (isAdrpInstruction(inst.get())) {
            std::string symbol = getGlobalSymbol(inst.get());
            if (isSameGlobalSymbol(symbol, globalSymbol)) {
                return inst.get();
            }
        }
    }

    return nullptr;
}

bool GlobalArrayAccessOptimizationPass::allPathsContainAccess(
    MachineBasicBlock* targetBlock, MachineInstruction* targetInst,
    const std::string& globalSymbol, MachineFunction* func) const {

    if (!func || !targetBlock || !targetInst) return false;

    // 获取函数的入口基本块
    auto& blocks = func->getBasicBlocks();
    if (blocks.empty()) return false;

    MachineBasicBlock* entryBlock = blocks[0].get();
    if (!entryBlock) return false;

    // 如果目标就在入口块中，检查入口块中在目标指令之前是否有该符号的访存
    if (targetBlock == entryBlock) {
        return findAdrpInBlock(entryBlock, globalSymbol, targetInst) != nullptr;
    }

    // 使用深度优先搜索检查所有从入口到目标块的路径
    std::unordered_set<MachineBasicBlock*> visited;
    return dfsCheckAllPaths(entryBlock, targetBlock, globalSymbol, visited);
}

bool GlobalArrayAccessOptimizationPass::dfsCheckAllPaths(
    MachineBasicBlock* currentBlock, MachineBasicBlock* targetBlock,
    const std::string& globalSymbol, std::unordered_set<MachineBasicBlock*>& visited) const {

    if (!currentBlock) return false;

    // 避免无限循环
    if (visited.count(currentBlock)) return true;
    visited.insert(currentBlock);

    // 检查当前块是否包含该符号的ADRP指令
    bool hasAccess = findAdrpInBlock(currentBlock, globalSymbol) != nullptr;

    // 如果到达目标块
    if (currentBlock == targetBlock) {
        visited.erase(currentBlock);
        return hasAccess;
    }

    // 获取后继基本块
    auto successors = getSuccessors(currentBlock);
    if (successors.empty()) {
        visited.erase(currentBlock);
        return false; // 死路，无法到达目标块
    }

    // 检查所有后继路径
    bool allPathsHaveAccess = true;
    for (auto* successor : successors) {
        bool pathHasAccess = dfsCheckAllPaths(successor, targetBlock, globalSymbol, visited);
        if (!pathHasAccess && !hasAccess) {
            allPathsHaveAccess = false;
            break;
        }
    }

    visited.erase(currentBlock);
    return allPathsHaveAccess && (hasAccess || allPathsHaveAccess);
}

bool GlobalArrayAccessOptimizationPass::canOptimizeAccess(
    const GlobalArrayAccess& currentAccess, const GlobalArrayAccess& firstAccess,
    MachineFunction* func) const {

    // 基本检查：符号必须相同
    if (!isSameGlobalSymbol(currentAccess.globalSymbol, firstAccess.globalSymbol)) {
        return false;
    }
    return true;
    // 新的优化条件：检查从入口点到当前指令的所有路径是否都包含该符号的访存
    return allPathsContainAccess(currentAccess.block, currentAccess.adrpInst,
                                currentAccess.globalSymbol, func);
}

std::vector<MachineBasicBlock*> GlobalArrayAccessOptimizationPass::getSuccessors(
    MachineBasicBlock* block) const {

    if (!block) return {};

    // 直接使用MachineBasicBlock的getSuccessors方法
    const auto& successors = block->getSuccessors();
    return std::vector<MachineBasicBlock*>(successors.begin(), successors.end());
}

bool GlobalArrayAccessOptimizationPass::insertGlobalAccessesInEntryBlock(
    MachineBasicBlock* entryBlock,
    const std::unordered_map<std::string, int>& symbolToRegister,
    MachineFunction* func) {

    if (!entryBlock || symbolToRegister.empty()) return false;

    auto& instructions = entryBlock->getInstructions();

    // 在entry块的开头插入ADRP+ADRPL指令对
    auto insertPos = instructions.begin();

    for (const auto& pair : symbolToRegister) {
        const std::string& symbol = pair.first;
        int targetRegister = pair.second;

        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "Inserting ADRP+ADRPL for symbol: " + symbol +
                        " into register " + std::to_string(targetRegister));

        // 创建操作数
        auto targetRegOp = MIR::OperandFactory::createVirtualReg(targetRegister, VRegType::POINTER);
        auto symbolOp = MachineOperand::createSymbol(symbol);

        // 创建ADRP指令：ADRP targetReg, symbol
        auto adrpInst = MIR::InstructionFactory::createAdrp(targetRegOp, symbolOp);
        adrpInst->setParent(entryBlock);

        // 创建ADRPL指令：ADRPL targetReg, symbol
        auto adrplInst = MIR::InstructionFactory::createAdrpl(targetRegOp, symbolOp);
        adrplInst->setParent(entryBlock);

        // 插入指令到entry块开头
        insertPos = instructions.insert(insertPos, std::move(adrpInst));
        ++insertPos;
        insertPos = instructions.insert(insertPos, std::move(adrplInst));
        ++insertPos;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                    "Inserted " + std::to_string(symbolToRegister.size() * 2) +
                    " instructions into entry block");

    return !symbolToRegister.empty();
}

void GlobalArrayAccessOptimizationPass::cleanup() {
    firstAccesses.clear();
    instructionsToDelete.clear();
    registerReplacements.clear();
    entryBlockRegisters.clear();
}

void GlobalArrayAccessOptimizationPass::resetStatistics() {
    redundantAccessesEliminated = 0;
    instructionsRemoved = 0;
    registersReused = 0;
}

void GlobalArrayAccessOptimizationPass::printStatistics() const {
    if (redundantAccessesEliminated > 0) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "GlobalArrayAccessOptimization Statistics:");
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "  Redundant accesses eliminated: " + std::to_string(redundantAccessesEliminated));
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "  Instructions removed: " + std::to_string(instructionsRemoved));
        DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_OPT,
                        "  Registers reused: " + std::to_string(registersReused));
    }
}

} // namespace MIR
