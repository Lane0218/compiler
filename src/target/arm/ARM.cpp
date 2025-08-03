/**
 * @file ARM.cpp
 * @brief ARM后端核心数据结构实现
 * 
 * 本文件实现了ARM.h中定义的核心数据结构，包括ARMModule、ARMFunction、
 * ARMBasicBlock和ARMGlobalVariable类的方法。这些实现支持ARM后端代码生成
 * 的数据管理和结构操作，为指令选择和代码生成提供基础设施。
 * 
 * 主要实现包括：
 * - 构造函数和析构函数
 * - 管理函数、基本块和指令的方法
 * - 控制流图管理（前驱和后继）
 * - 字符串化方法用于调试输出
 */

#include "ARM.h"
#include "ARMInstructionSet.h"
#include "Debug.h"
#include <algorithm>
#include <cassert>
#include <sstream>
#include <set>

namespace Target {
namespace ARM {

// ARMBasicBlock实现

ARMBasicBlock::ARMBasicBlock(const std::string& name)
    : name(name), parent(nullptr) 
{
}

void ARMBasicBlock::addInstruction(std::unique_ptr<ARMInstruction> instr)
{
    instructions.push_back(std::move(instr));
}

void ARMBasicBlock::insertInstruction(size_t pos, std::unique_ptr<ARMInstruction> instr)
{
    if (pos <= instructions.size()) {
        instructions.insert(instructions.begin() + pos, std::move(instr));
    } else {
        instructions.push_back(std::move(instr));
    }
}

void ARMBasicBlock::removeInstruction(size_t pos)
{
    if (pos < instructions.size()) {
        instructions.erase(instructions.begin() + pos);
    }
}

void ARMBasicBlock::addPredecessor(ARMBasicBlock* pred)
{
    if (pred && std::find(predecessors.begin(), predecessors.end(), pred) == predecessors.end()) {
        predecessors.push_back(pred);
    }
}

void ARMBasicBlock::addSuccessor(ARMBasicBlock* succ)
{
    if (succ && std::find(successors.begin(), successors.end(), succ) == successors.end()) {
        successors.push_back(succ);
    }
}

void ARMBasicBlock::removePredecessor(ARMBasicBlock* pred)
{
    auto it = std::find(predecessors.begin(), predecessors.end(), pred);
    if (it != predecessors.end()) {
        predecessors.erase(it);
    }
}

void ARMBasicBlock::removeSuccessor(ARMBasicBlock* succ)
{
    auto it = std::find(successors.begin(), successors.end(), succ);
    if (it != successors.end()) {
        successors.erase(it);
    }
}

void ARMBasicBlock::insertInstAfterPrologue(std::unique_ptr<ARMInstruction> instr)
{
    // 找到函数序言指令(通常是栈帧设置指令)，并在其后插入
    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        ARMInstrType type = (*it)->getType();
        // 通常在STP之后，这里假设第一个STP就是序言的结束
        if (type == ARMInstrType::STP) {
            instructions.insert(it + 1, std::move(instr));
            return;
        }
    }
    
    // 如果没有找到序言指令，就插入到开头
    instructions.insert(instructions.begin(), std::move(instr));
}

void ARMBasicBlock::insertInstBeforeTerminator(std::unique_ptr<ARMInstruction> instr)
{
    // 找到终结指令(通常是RET、BR、B等)，并在其前插入
    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        ARMInstrType type = (*it)->getType();
        if (type == ARMInstrType::RET || type == ARMInstrType::B) {
            instructions.insert(it, std::move(instr));
            return;
        }
    }
    
    // 如果没有找到终结指令，就插入到末尾
    instructions.push_back(std::move(instr));
}

void ARMBasicBlock::insertInstBefore(std::vector<std::unique_ptr<ARMInstruction>>::iterator pos, 
                                    std::unique_ptr<ARMInstruction> instr)
{
    if (pos != instructions.end()) {
        instructions.insert(pos, std::move(instr));
    } else {
        instructions.push_back(std::move(instr));
    }
}

void ARMBasicBlock::insertInstAfter(std::vector<std::unique_ptr<ARMInstruction>>::iterator pos, 
                                    std::unique_ptr<ARMInstruction> instr)
{
    if (pos != instructions.end() && pos != instructions.end()) {
        instructions.insert(pos+1, std::move(instr));
    } else {
        instructions.push_back(std::move(instr));
    }
}

// ARMFunction实现

ARMFunction::ARMFunction(const std::string& name)
    : name(name), parent(nullptr), isExternal(false), stackFrameSize(0), argsNum(0)
{
}

void ARMFunction::addBasicBlock(std::unique_ptr<ARMBasicBlock> block)
{
    if (block) {
        block->setParent(this);
        basicBlocks.push_back(std::move(block));
    }
}

ARMBasicBlock* ARMFunction::getBasicBlock(const std::string& name)
{
    for (auto& block : basicBlocks) {
        if (block->getName() == name) {
            return block.get();
        }
    }
    return nullptr;
}

int ARMFunction::getSpillSlot(int vreg) const
{
    auto it = spillSlots.find(vreg);
    if (it != spillSlots.end()) {
        return it->second;
    }
    return -1; // No spill slot for this register
}

size_t ARMFunction::getInstructionCount() const
{
    size_t count = 0;
    for (const auto& block : basicBlocks) {
        count += block->getInstructionCount();
    }
    return count;
}

// ARMGlobalVariable实现

ARMGlobalVariable::ARMGlobalVariable(const std::string& name, size_t size, RegisterType type)
    : name(name), size(size), alignment(8), isConstant(false), regType(type)
{
}

// ARMModule实现

ARMModule::ARMModule(const std::string& name)
    : name(name)
{
}

void ARMModule::addFunction(std::unique_ptr<ARMFunction> function)
{
    if (function) {
        function->setParent(this);
        functions.push_back(std::move(function));
    }
}

ARMFunction* ARMModule::getFunction(const std::string& name)
{
    for (auto& function : functions) {
        if (function->getName() == name) {
            return function.get();
        }
    }
    return nullptr;
}

void ARMModule::addGlobalVariable(std::unique_ptr<ARMGlobalVariable> globalVar)
{
    if (globalVar) {
        globalVariables.push_back(std::move(globalVar));
    }
}

ARMGlobalVariable* ARMModule::getGlobalVariable(const std::string& name)
{
    for (auto& globalVar : globalVariables) {
        if (globalVar->getName() == name) {
            return globalVar.get();
        }
    }
    return nullptr;
}



// 记录溢出寄存器，用于后续栈布局计算
void ARMModule::recordSpilledReg(ARMFunction* func, int vreg, int size) {
    if (!func) return;
    
    // 如果没有这个函数的记录，创建一个空映射
    if (spilledRegs.find(func) == spilledRegs.end()) {
        spilledRegs[func] = std::unordered_map<int, int>();
    }
    
    // 记录虚拟寄存器和其大小，后续用于分配栈空间
    spilledRegs[func][vreg] = size;
    DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL, "函数 " + func->getName() + " 记录溢出寄存器：v" + 
                      std::to_string(vreg) + " 大小：" + std::to_string(size));
}

// 生成加载大立即数的指令序列
std::vector<std::unique_ptr<ARMInstruction>> ARMModule::loadLargeImmediate(int64_t imm, int destReg, ARMRegType regType) {
    std::vector<std::unique_ptr<ARMInstruction>> instructions;

    // 处理负数
    uint64_t value;
    bool isNegative = (imm < 0);
    if (isNegative) {
        value = static_cast<uint64_t>(-imm);
    } else {
        value = static_cast<uint64_t>(imm);
    }

    // 分解为16位段
    uint16_t low16 = value & 0xFFFF;
    uint16_t mid16 = (value >> 16) & 0xFFFF;
    uint16_t high16 = (value >> 32) & 0xFFFF;
    uint16_t top16 = (value >> 48) & 0xFFFF;

    // 生成MOVZ指令加载最低的非零16位段
    bool firstMove = true;

    if (low16 != 0 || (mid16 == 0 && high16 == 0 && top16 == 0)) {
        auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg, regType));
        movzInst->addOperand(ARMOperand::createImmediate(low16));
        movzInst->addOperand(ARMOperand::createImmediate(0)); // lsl #0
        instructions.push_back(std::move(movzInst));
        firstMove = false;
    }

    // 生成MOVK指令加载其他非零16位段
    if (mid16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, regType));
        movInst->addOperand(ARMOperand::createImmediate(mid16));
        movInst->addOperand(ARMOperand::createImmediate(16)); // lsl #16
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (high16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, regType));
        movInst->addOperand(ARMOperand::createImmediate(high16));
        movInst->addOperand(ARMOperand::createImmediate(32)); // lsl #32
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (top16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, regType));
        movInst->addOperand(ARMOperand::createImmediate(top16));
        movInst->addOperand(ARMOperand::createImmediate(48)); // lsl #48
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    // 如果是负数，需要取反
    if (isNegative) {
        auto negInst = std::make_unique<ARMInstruction>(ARMInstrType::NEG);
        negInst->addOperand(ARMOperand::createRegister(destReg, regType));
        negInst->addOperand(ARMOperand::createRegister(destReg, regType));
        instructions.push_back(std::move(negInst));
    }

    return instructions;
}

// 统一的栈布局计算函数
int ARMModule::computeStackLayout(ARMFunction* func, bool includeSpills) {
    // ====== 1. callee-saved 区域 ======
    int calleeSavedSize = 16; // x29, x30
    if (!func->usedCalleesaved.empty()) {
        int additionalRegs = func->usedCalleesaved.size();
        calleeSavedSize += ((additionalRegs + 1) / 2) * 16;
    }

    // ====== 2. caller-saved 区域 ======
    int callerSavedSize = 0;
    if (!func->usedCallersaved.empty()) {
        callerSavedSize = func->usedCallersaved.size() * 8;
        callerSavedSize = (callerSavedSize + 15) & ~15; // 16B 对齐
    }

    // ====== 3. spill slot 区域（可选） ======
    int spillAreaSize = 0;
    if (includeSpills && spilledRegs.find(func) != spilledRegs.end()) {
        for (const auto& [vreg, size] : spilledRegs[func]) {
            spillAreaSize += (size + 7) & ~7;
        }
        spillAreaSize = (spillAreaSize + 15) & ~15;
    }

    // ====== 4. 局部变量区域 ======
    int localVarSize = 0;
    for (int fi = 0; fi < func->getNumFrameIndices(); ++fi) {
        localVarSize += (func->getFrameIndexSize(fi) + 15) & ~15;
    }

    return calleeSavedSize + callerSavedSize + spillAreaSize + localVarSize;
}

int ARMModule::estimateFrameIndexOffset(ARMFunction* func, int frameIndex) {
    // 使用统一的栈布局计算，但不包含spills
    int totalSize = computeStackLayout(func, false);
    
    // 计算这个frameIndex在locals中的位置
    int localOffset = 0;
    for (int fi = 0; fi < frameIndex; ++fi) {
        localOffset += (func->getFrameIndexSize(fi) + 15) & ~15;
    }
    
    // 最终预估（负值）
    return -(totalSize - localOffset);
}


// Simplified ReplaceAllocas: replaces stack-allocated regs with memory ops and reuses loadLargeImmediate
void ARMModule::ReplaceAllocas(ARMFunction* func) {
    constexpr int MAX_ARM_IMM_OFFSET = 4095; // AArch64 load/store 12-bit unsigned offset

    for (auto &bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInsts;

        for (auto &instPtr : bb->instructions) {
            ARMInstruction *inst = instPtr.get();
            auto type = inst->getType();

            // ===== 情况 1: MOV/MOVZ/MOVK/MOVN + alloca (取地址) =====
            if ((type == ARMInstrType::MOV || type == ARMInstrType::MOVZ ||
                 type == ARMInstrType::MOVK || type == ARMInstrType::MOVN) &&
                inst->getNumOperands() == 2) {

                auto dst = inst->getOperand(0);
                auto src = inst->getOperand(1);

                if (src.isRegister() && func->isAllocaVReg(src.getValue())) {
                    int fi = func->getFrameIndexForVReg(src.getValue());
                    int estOff = estimateFrameIndexOffset(func, fi);

                    if (estOff == 0) {
                        // MOV dst, x29
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(dst);
                        movInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER)); // FP
                        newInsts.push_back(std::move(movInst));
                    } else if (estOff > 0) {
                        // ADD dst, x29, #imm
                        if (estOff <= MAX_ARM_IMM_OFFSET) {
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(dst);
                            addInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createImmediate(estOff));
                            newInsts.push_back(std::move(addInst));
                        } else {
                            // 大偏移 → 临时寄存器
                            int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                            auto seq = loadLargeImmediate(estOff, tmp, ARMRegType::POINTER);
                            for (auto &i : seq) newInsts.push_back(std::move(i));
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(dst);
                            addInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createRegister(tmp, ARMRegType::POINTER));
                            newInsts.push_back(std::move(addInst));
                        }
                    } else { // estOff < 0
                        int absOff = -estOff;
                        if (absOff <= MAX_ARM_IMM_OFFSET) {
                            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                            subInst->addOperand(dst);
                            subInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER));
                            subInst->addOperand(ARMOperand::createImmediate(absOff));
                            newInsts.push_back(std::move(subInst));
                        } else {
                            int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                            auto seq = loadLargeImmediate(absOff, tmp, ARMRegType::POINTER);
                            for (auto &i : seq) newInsts.push_back(std::move(i));
                            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                            subInst->addOperand(dst);
                            subInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER));
                            subInst->addOperand(ARMOperand::createRegister(tmp, ARMRegType::POINTER));
                            newInsts.push_back(std::move(subInst));
                        }
                    }
                    continue; // 已处理
                }
            }

            // ===== 情况 2: ADD/SUB + alloca (地址计算) =====
            if ((type == ARMInstrType::ADD || type == ARMInstrType::SUB) &&
                inst->getNumOperands() == 3) {

                auto dst = inst->getOperand(0);
                auto op1 = inst->getOperand(1);
                auto op2 = inst->getOperand(2);

                // --- 处理 op1 ---
                if (op1.isRegister() && func->isAllocaVReg(op1.getValue())) {
                    int fi = func->getFrameIndexForVReg(op1.getValue());
                    int estOff = estimateFrameIndexOffset(func, fi);

                    if (std::abs(estOff) <= MAX_ARM_IMM_OFFSET) {
                        op1 = ARMOperand::createRegister(29, ARMRegType::POINTER); // FP
                        if (op2.isImmediate()) {
                            int newOff = op2.getValue() + estOff;
                            if (newOff >= 0 && newOff <= MAX_ARM_IMM_OFFSET) {
                                op2 = ARMOperand::createImmediate(newOff);
                            } else {
                                // 大偏移合并不了 → 临时寄存器
                                int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                                auto seq = loadLargeImmediate(newOff, tmp, ARMRegType::POINTER);
                                for (auto &i : seq) newInsts.push_back(std::move(i));
                                op2 = ARMOperand::createRegister(tmp, ARMRegType::POINTER);
                            }
                        } else {
                            int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                            auto seq = loadLargeImmediate(estOff, tmp, ARMRegType::POINTER);
                            for (auto &i : seq) newInsts.push_back(std::move(i));
                            op2 = ARMOperand::createRegister(tmp, ARMRegType::POINTER);
                        }
                    } else {
                        int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                        auto seq = loadLargeImmediate(estOff, tmp, ARMRegType::POINTER);
                        for (auto &i : seq) newInsts.push_back(std::move(i));
                        op1 = ARMOperand::createRegister(tmp, ARMRegType::POINTER);
                    }
                }

                // --- 处理 op2 ---
                if (op2.isRegister() && func->isAllocaVReg(op2.getValue())) {
                    int fi = func->getFrameIndexForVReg(op2.getValue());
                    int estOff = estimateFrameIndexOffset(func, fi);
                    if (std::abs(estOff) <= MAX_ARM_IMM_OFFSET) {
                        op2 = ARMOperand::createImmediate(estOff);
                    } else {
                        int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                        auto seq = loadLargeImmediate(estOff, tmp, ARMRegType::POINTER);
                        for (auto &i : seq) newInsts.push_back(std::move(i));
                        op2 = ARMOperand::createRegister(tmp, ARMRegType::POINTER);
                    }
                }

                // 重新生成 ADD/SUB
                auto arith = std::make_unique<ARMInstruction>(type);
                arith->addOperand(dst);
                arith->addOperand(op1);
                arith->addOperand(op2);
                newInsts.push_back(std::move(arith));
                continue;
            }

            // ===== 情况 3: 默认通用替换 (load/store等) =====
            auto cloned = std::make_unique<ARMInstruction>(*inst);
            cloned->getOperands().clear();

            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto op = inst->getOperand(i);
                if (op.isRegister() && func->isAllocaVReg(op.getValue())) {
                    int fi = func->getFrameIndexForVReg(op.getValue());
                    int estOff = estimateFrameIndexOffset(func, fi);
                    if (std::abs(estOff) > MAX_ARM_IMM_OFFSET) {
                        int tmp = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);
                        auto seq = loadLargeImmediate(estOff, tmp, ARMRegType::POINTER);
                        for (auto &i : seq) newInsts.push_back(std::move(i));
                        op = ARMOperand::createRegister(tmp, ARMRegType::POINTER);
                    } else {
                        op = ARMOperand::createFrameIndex(fi); // 占位，resolveFrameIndices 再替
                    }
                }
                cloned->addOperand(op);
            }

            newInsts.push_back(std::move(cloned));
        }

        bb->instructions.swap(newInsts);
    }
}


void ARMModule::resolveFrameIndices(ARMFunction* func) {
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& instPtr : bb->instructions) {
            ARMInstruction* inst = instPtr.get();
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto& op = inst->getOperandRef(i);
                if (op.isFrameIndex()) {
                    int fi = op.getValue();
                    int offset = func->getFrameIndexOffset(fi);
                    op = ARMOperand::createMemory(29, offset); // x29 = FP
                    Utils::Debug::verbose(
                        "FrameIndex #" + std::to_string(fi) +
                        " resolved to [fp, " + std::to_string(offset) + "]"
                    );
                }
            }
        }
    }
}

// 计算栈布局：为所有变量和溢出寄存器在栈上分配空间
void ARMModule::calculateStackLayout(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::info("栈布局: 开始计算函数 " + func->getName() + " 的完整栈布局");

    // 使用统一的栈布局计算函数，包含spills
    int totalStackSize = computeStackLayout(func, true);
    totalStackSize = (totalStackSize + 15) & ~15; // 16B对齐
    func->setStackFrameSize(totalStackSize);

    // ====== 计算各区域大小 ======
    int calleeSavedSize = 16; // x29, x30
    if (!func->usedCalleesaved.empty()) {
        int additionalRegs = func->usedCalleesaved.size();
        calleeSavedSize += ((additionalRegs + 1) / 2) * 16;
    }

    int callerSavedSize = 0;
    if (!func->usedCallersaved.empty()) {
        callerSavedSize = func->usedCallersaved.size() * 8;
        callerSavedSize = (callerSavedSize + 15) & ~15;
    }

    int spillAreaSize = 0;
    if (spilledRegs.find(func) != spilledRegs.end()) {
        for (const auto& [vreg, size] : spilledRegs[func]) {
            spillAreaSize += (size + 7) & ~7;
        }
        spillAreaSize = (spillAreaSize + 15) & ~15;
    }

    int localVarSize = 0;
    for (int fi = 0; fi < func->getNumFrameIndices(); ++fi) {
        localVarSize += (func->getFrameIndexSize(fi) + 15) & ~15;
    }

    // ====== 设置各区域偏移 ======
    func->setCalleeSavedAreaOffset(-16);
    func->setCalleeSavedAreaSize(calleeSavedSize);

    func->setCallerSavedAreaOffset(-calleeSavedSize);
    func->setCallerSavedAreaSize(callerSavedSize);

    func->setSpillAreaOffset(-(calleeSavedSize + callerSavedSize));
    func->setSpillAreaSize(spillAreaSize);

    func->setLocalVarAreaOffset(-(calleeSavedSize + callerSavedSize + spillAreaSize));
    func->setLocalVarAreaSize(localVarSize);

    // ====== 计算FrameIndex偏移 ======
    int offset = func->getLocalVarAreaOffset();
    for (int fi = 0; fi < func->getNumFrameIndices(); ++fi) {
        func->setFrameIndexOffset(fi, offset);
        offset -= (func->getFrameIndexSize(fi) + 15) & ~15;
    }

    // ====== 更新spill slot偏移 ======
    if (spilledRegs.find(func) != spilledRegs.end()) {
        int spillOffset = func->getSpillAreaOffset();
        for (const auto& [vreg, size] : spilledRegs[func]) {
            spillOffset -= (size + 7) & ~7;
            func->setSpillSlot(vreg, spillOffset);
        }
    }

    // ====== 打印调试信息 ======
    Utils::Debug::info("  Callee-saved: " + std::to_string(calleeSavedSize) + "B @ offset 0");
    Utils::Debug::info("  Caller-saved: " + std::to_string(callerSavedSize) + "B @ offset " + std::to_string(func->getCallerSavedAreaOffset()));
    Utils::Debug::info("  Spill: " + std::to_string(spillAreaSize) + "B @ offset " + std::to_string(func->getSpillAreaOffset()));
    Utils::Debug::info("  Local vars: " + std::to_string(localVarSize) + "B @ offset " + std::to_string(func->getLocalVarAreaOffset()));
    Utils::Debug::info("  Total stack: " + std::to_string(totalStackSize) + "B");
}



 void ARMModule::addCallerSaved(ARMFunction* func)
 {
     if (!func || func->usedCallersaved.empty()) return;
 
     DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL,
         "为函数 " + func->getName() + " 补全 CallerSaved，数量: " +
         std::to_string(func->usedCallersaved.size()));
 
     // 从 calculateStackLayout() 计算好的偏移获取位置
     int callerSavedSize   = func->getCallerSavedAreaSize();
     int callerSavedOffset = func->getCallerSavedAreaOffset(); // 相对 FP 的偏移
 
     if (callerSavedSize <= 0) {
         DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL,
             "函数 " + func->getName() + " caller-saved 区域大小为 0，跳过处理");
         return;
     }
 
     // 为每个 caller-saved 生成存储位置（基于 FP）
     std::unordered_map<int, ARMOperand> positions;
     int offset = callerSavedOffset; // 这里是负数
     for (auto reg : func->usedCallersaved) {
         positions[reg] = ARMOperand::createMemory(
             RegisterManager::getFramePointerRegister(), offset);
         offset -= 8; // 每个寄存器 8 字节
     }
 
     for (auto& bb : func->getBasicBlocks()) {
         std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
         bool called = false;
 
         for (auto& instPtr : bb->getInstructions()) {
             ARMInstruction* inst = instPtr.get();
 
             // 在调用前保存 caller-saved
             if (inst->getType() == ARMInstrType::BL) {
                 for (auto reg : func->usedCallersaved) {
                     auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                     strInst->addOperand(ARMOperand::createRegister((int)reg));
                     strInst->addOperand(positions[reg]);
                     newInstructions.push_back(std::move(strInst));
                 }
                 called = true;
             }
 
             newInstructions.push_back(std::make_unique<ARMInstruction>(*inst));
 
             // 在调用后恢复 caller-saved
             if (called && inst->getType() == ARMInstrType::BL) {
                 for (auto reg : func->usedCallersaved) {
                     auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                     ldrInst->addOperand(ARMOperand::createRegister((int)reg));
                     ldrInst->addOperand(positions[reg]);
                     newInstructions.push_back(std::move(ldrInst));
                 }
                 called = false;
             }
         }
 
         bb->instructions.swap(newInstructions);
     }
 }
 
 } // namespace ARM
 } // namespace Target 