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
        Utils::Debug::info("模块级别: 为函数 " + func->getName() + " 创建溢出寄存器映射");
    }

    // 记录虚拟寄存器和其大小，后续用于分配栈空间
    spilledRegs[func][vreg] = size;
    Utils::Debug::info("模块级别: 函数 " + func->getName() + " 记录溢出寄存器 vreg" +
                      std::to_string(vreg) + " 大小: " + std::to_string(size) +
                      " (总计: " + std::to_string(spilledRegs[func].size()) + " 个)");
}

// 生成加载大立即数的指令序列 - 返回指令序列和目标寄存器操作数
std::pair<std::vector<std::unique_ptr<ARMInstruction>>, std::shared_ptr<ARMOperand>>
ARMModule::loadLargeImmediate(int64_t imm, int destReg, ARMRegType regType) {
    std::vector<std::unique_ptr<ARMInstruction>> instructions;

    // 创建共享的目标寄存器操作数 - 这个对象会被所有指令和调用方共享
    auto regOp = std::make_shared<ARMOperand>(ARMOperand::createRegister(destReg, regType));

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
        movzInst->addOperand(*regOp);  // 使用共享的寄存器操作数
        movzInst->addOperand(ARMOperand::createImmediate(low16));
        movzInst->addOperand(ARMOperand::createImmediate(0)); // lsl #0
        instructions.push_back(std::move(movzInst));
        firstMove = false;
    }

    // 生成MOVK指令加载其他非零16位段
    if (mid16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(*regOp);  // 使用共享的寄存器操作数
        movInst->addOperand(ARMOperand::createImmediate(mid16));
        movInst->addOperand(ARMOperand::createImmediate(16)); // lsl #16
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (high16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(*regOp);  // 使用共享的寄存器操作数
        movInst->addOperand(ARMOperand::createImmediate(high16));
        movInst->addOperand(ARMOperand::createImmediate(32)); // lsl #32
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (top16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(*regOp);  // 使用共享的寄存器操作数
        movInst->addOperand(ARMOperand::createImmediate(top16));
        movInst->addOperand(ARMOperand::createImmediate(48)); // lsl #48
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    // 如果是负数，需要取反 - 关键修复：使用同一个寄存器对象
    if (isNegative) {
        auto negInst = std::make_unique<ARMInstruction>(ARMInstrType::NEG);
        negInst->addOperand(*regOp);  // 目标寄存器：使用共享的寄存器操作数
        negInst->addOperand(*regOp);  // 源寄存器：使用同一个共享的寄存器操作数！
        instructions.push_back(std::move(negInst));
    }

    return {std::move(instructions), regOp};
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
    int numFrameIndices = func->getNumFrameIndices();
    Utils::Debug::info("computeStackLayout: 函数 " + func->getName() + " 有 " + std::to_string(numFrameIndices) + " 个FrameIndex");

    for (int fi = 0; fi < numFrameIndices; ++fi) {
        int size = func->getFrameIndexSize(fi);
        // 合理对齐：8字节变量8字节对齐，4字节变量4字节对齐，1字节变量1字节对齐
        int alignment = (size >= 8) ? 8 : ((size >= 4) ? 4 : 1);
        int oldLocalVarSize = localVarSize;
        localVarSize = (localVarSize + alignment - 1) & ~(alignment - 1);
        localVarSize += size;

        Utils::Debug::info("computeStackLayout: FrameIndex " + std::to_string(fi) +
                          " 大小=" + std::to_string(size) +
                          " 对齐=" + std::to_string(alignment) +
                          " 旧大小=" + std::to_string(oldLocalVarSize) +
                          " 新大小=" + std::to_string(localVarSize));
    }

    Utils::Debug::info("computeStackLayout: 局部变量总大小=" + std::to_string(localVarSize));

    return calleeSavedSize + callerSavedSize + spillAreaSize + localVarSize;
}

int ARMModule::estimateFrameIndexOffset(ARMFunction* func, int frameIndex) {
    // 使用统一的栈布局计算，但不包含spills
    int totalSize = computeStackLayout(func, false);
    
    // 计算这个frameIndex在locals中的位置
    int localOffset = 0;
    for (int fi = 0; fi < frameIndex; ++fi) {
        int size = func->getFrameIndexSize(fi);
        int alignment = (size >= 8) ? 8 : ((size >= 4) ? 4 : 1);
        localOffset = (localOffset + alignment - 1) & ~(alignment - 1);
        localOffset += size;
    }
    
    // 最终预估（负值）
    return -(totalSize - localOffset);
}

// 返回 FrameIndex 占位，不做真实偏移计算
ARMOperand ARMModule::getAllocaBaseOperand(
    ARMFunction* func,
    const ARMOperand& vregOp
) {
    if (!vregOp.isRegister() || !func->isAllocaVReg(vregOp.getValue())) {
        return vregOp; // 不是 alloca，直接返回
    }
    
    int fi = func->getFrameIndexForVReg(vregOp.getValue());
    return ARMOperand::createFIOPerand(fi); // 占位
}

// Simplified ReplaceAllocas: replaces stack-allocated regs with memory ops and reuses loadLargeImmediate
// 替换 alloca 虚拟寄存器为 FrameIndex 占位（支持 GEP 偏移）
void ARMModule::ReplaceAllocas(ARMFunction* func) {
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInsts;

        for (auto& instPtr : bb->instructions) {
            ARMInstruction* inst = instPtr.get();
            auto type = inst->getType();

            // ========== 1. MOV dst, alloca ==========
            // MOV/MOVZ dst, alloca_vreg  → ADD dst, FP, FrameIndex
            if ((type == ARMInstrType::MOV || type == ARMInstrType::MOVZ) &&
                inst->getNumOperands() == 2) {
                
                auto dst = inst->getOperand(0);
                auto src = inst->getOperand(1);

                if (src.isRegister() && func->isAllocaVReg(src.getValue())) {
                    int fi = func->getFrameIndexForVReg(src.getValue());

                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                    addInst->addOperand(dst);
                    addInst->addOperand(ARMOperand::createRegister(
                        RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                    addInst->addOperand(ARMOperand::createFIOPerand(fi)); // 无偏移
                    newInsts.push_back(std::move(addInst));
                    continue;
                }
            }

            // ========== 2. ADD/SUB dst, alloca, #imm ==========
            // GEP 已经 Lower 成 add/sub vreg, alloca, #imm
            if ((type == ARMInstrType::ADD || type == ARMInstrType::SUB) &&
                inst->getNumOperands() == 3) {

                auto dst = inst->getOperand(0);
                auto op1 = inst->getOperand(1);
                auto op2 = inst->getOperand(2);

                // 2.1 op1 是 alloca_vreg，op2 是立即数 → GEP 偏移
                if (op1.isRegister() && func->isAllocaVReg(op1.getValue()) && op2.isImmediate()) {
                    int fi = func->getFrameIndexForVReg(op1.getValue());
                    int gepOffset = op2.getValue();
                    if (type == ARMInstrType::SUB) gepOffset = -gepOffset; // SUB 要反号

                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                    addInst->addOperand(dst);
                    addInst->addOperand(ARMOperand::createRegister(
                        RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                    addInst->addOperand(ARMOperand::createFIOPerand(fi, gepOffset));
                    newInsts.push_back(std::move(addInst));
                    continue;
                }

                // 2.2 op1 是 alloca_vreg（无立即数）
                if (op1.isRegister() && func->isAllocaVReg(op1.getValue())) {
                    Utils::Debug::info("[ReplaceAllocas] 处理alloca ADD指令: vreg" + std::to_string(op1.getValue()));
                    // 这种情况下，我们需要先计算alloca的基地址，然后进行ADD操作
                    int fi = func->getFrameIndexForVReg(op1.getValue());

                    // 生成两条指令：
                    // 1. ADD temp, x29, #frameindex_offset  (计算alloca基地址)
                    // 2. ADD dst, temp, op2                 (原来的ADD操作)

                    // 创建临时寄存器
                    int tempReg = RegisterManager::allocateARMTempRegister(ARMRegType::POINTER);

                    // 第一条指令：计算alloca基地址
                    auto baseInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                    baseInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                    baseInst->addOperand(ARMOperand::createRegister(
                        RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                    baseInst->addOperand(ARMOperand::createFIOPerand(fi, 0));
                    newInsts.push_back(std::move(baseInst));

                    // 第二条指令：原来的ADD操作
                    auto arithInst = std::make_unique<ARMInstruction>(type);
                    arithInst->addOperand(dst);
                    arithInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                    arithInst->addOperand(op2);
                    newInsts.push_back(std::move(arithInst));
                    continue;
                }

                // 2.3 op2 是 alloca_vreg
                if (op2.isRegister() && func->isAllocaVReg(op2.getValue())) {
                    op2 = getAllocaBaseOperand(func, op2);
                }

                auto arithInst = std::make_unique<ARMInstruction>(type);
                arithInst->addOperand(dst);
                arithInst->addOperand(op1);
                arithInst->addOperand(op2);
                newInsts.push_back(std::move(arithInst));
                continue;
            }

            // ========== 3. 其他情况（load/store等）替换 alloca ==========
            auto cloned = std::make_unique<ARMInstruction>(*inst);
            cloned->getOperands().clear();
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto op = inst->getOperand(i);
                if (op.isRegister() && func->isAllocaVReg(op.getValue())) {
                    op = getAllocaBaseOperand(func, op);
                }
                cloned->addOperand(op);
            }
            newInsts.push_back(std::move(cloned));
        }

        bb->instructions.swap(newInsts);
    }
}

// 把 FrameIndex 占位替换成真实偏移（相对 FP）// 把 FrameIndex 占位替换成真实偏移（相对 FP）
void ARMModule::resolveFrameIndices(ARMFunction* func) {
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInsts;

        for (auto& instPtr : bb->instructions) {
            ARMInstruction* inst = instPtr.get();
            auto type = inst->getType();
            bool replaced = false;

            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto& op = inst->getOperandRef(i);
                if (!op.isFrameIndex()) continue;

                int fi = op.getValue();
                int baseOffset = func->getFrameIndexOffset(fi); // 基础偏移
                int gepOffset = op.getOffset(); // GEP偏移
                int totalOffset = baseOffset + gepOffset; // 总偏移

                // ADD/SUB 指令需要根据正负号新建
                if (type == ARMInstrType::ADD || type == ARMInstrType::SUB) {
                    auto instrType = (totalOffset < 0) ? ARMInstrType::SUB : ARMInstrType::ADD;
                    int absOffset = (totalOffset < 0) ? -totalOffset : totalOffset;

                    if (absOffset <= 4095) {
                        // 偏移量在ARM64立即数范围内，直接使用ADD/SUB指令
                        auto newInst = std::make_unique<ARMInstruction>(instrType);
                        // dst
                        newInst->addOperand(inst->getOperand(0));
                        // FP
                        newInst->addOperand(ARMOperand::createRegister(
                            RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                        // 立即数
                        newInst->addOperand(ARMOperand::createImmediate(absOffset));
                        newInsts.push_back(std::move(newInst));
                    } else {
                        // 偏移量超出ARM64立即数范围，使用大立即数加载
                        // 使用x16作为临时物理寄存器（避免与其他地方的x17冲突）
                        int tempReg = RegisterManager::getPhysicalRegister(16); // x16

                        // 获取大立即数加载指令序列和寄存器操作数
                        auto [loadSeq, tempRegOp] = loadLargeImmediate(absOffset, tempReg, ARMRegType::POINTER);
                        for (auto &loadInst : loadSeq) {
                            newInsts.push_back(std::move(loadInst));
                        }

                        // 使用临时寄存器进行ADD/SUB
                        auto newInst = std::make_unique<ARMInstruction>(instrType);
                        // dst
                        newInst->addOperand(inst->getOperand(0));
                        // FP
                        newInst->addOperand(ARMOperand::createRegister(
                            RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                        // 临时寄存器 - 使用返回的寄存器操作数
                        newInst->addOperand(*tempRegOp);
                        newInsts.push_back(std::move(newInst));
                    }

                    replaced = true;
                    break; // 这条指令处理完
                }
                else {
                    // 内存访问类直接用 [FP, #totalOffset]
                    op = ARMOperand::createMemory(
                        RegisterManager::getFramePointerRegister(), totalOffset);
                }
            }

            if (!replaced) {
                // 没替换过就保留原指令
                newInsts.push_back(std::make_unique<ARMInstruction>(*inst));
            }
        }

        bb->instructions.swap(newInsts);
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

    // 使用computeStackLayout中已经正确计算的localVarSize，避免重复计算
    // computeStackLayout使用合理对齐（4字节变量4字节对齐），而不是强制16字节对齐
    int localVarSize = 0;
    for (int fi = 0; fi < func->getNumFrameIndices(); ++fi) {
        int size = func->getFrameIndexSize(fi);
        int alignment = (size >= 8) ? 8 : ((size >= 4) ? 4 : 1);
        localVarSize = (localVarSize + alignment - 1) & ~(alignment - 1);
        localVarSize += size;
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
    // 使用与computeStackLayout相同的逻辑，但是从局部变量区域的起始偏移开始向下分配
    int baseOffset = func->getLocalVarAreaOffset();
    Utils::Debug::info("栈布局: 函数 " + func->getName() + " 局部变量区域起始偏移: " + std::to_string(baseOffset));

    int currentLocalOffset = 0; // 在局部变量区域内的相对偏移
    for (int fi = 0; fi < func->getNumFrameIndices(); ++fi) {
        int size = func->getFrameIndexSize(fi);
        int alignment = (size >= 8) ? 8 : ((size >= 4) ? 4 : 1);

        // 先对齐，再分配空间（与computeStackLayout保持一致）
        currentLocalOffset = (currentLocalOffset + alignment - 1) & ~(alignment - 1);

        // 计算实际的栈偏移（相对于FP）
        int actualOffset = baseOffset - currentLocalOffset - size;

        func->setFrameIndexOffset(fi, actualOffset);

        Utils::Debug::info("栈布局: FrameIndex " + std::to_string(fi) + " 大小=" + std::to_string(size) +
                          " 对齐=" + std::to_string(alignment) +
                          " 局部偏移=" + std::to_string(currentLocalOffset) +
                          " 最终偏移=" + std::to_string(actualOffset));

        // 更新局部偏移
        currentLocalOffset += size;
    }

    // ====== 更新spill slot偏移 ======
    if (spilledRegs.find(func) != spilledRegs.end()) {
        int spillOffset = func->getSpillAreaOffset();
        Utils::Debug::info("栈布局: 开始分配溢出寄存器偏移，起始偏移: " + std::to_string(spillOffset));

        // 从spill区域的起始偏移开始，向下（更负的方向）分配每个溢出寄存器
        int currentSpillOffset = 0; // 在spill区域内的相对偏移
        for (const auto& [vreg, size] : spilledRegs[func]) {
            // 8字节对齐
            int alignedSize = (size + 7) & ~7;
            currentSpillOffset += alignedSize;

            // 计算实际的栈偏移（相对于FP）
            int actualOffset = spillOffset - currentSpillOffset;
            func->setSpillSlot(vreg, actualOffset);

            Utils::Debug::info("栈布局: 溢出寄存器 " + std::to_string(vreg) +
                              " 大小=" + std::to_string(size) +
                              " 对齐大小=" + std::to_string(alignedSize) +
                              " 相对偏移=" + std::to_string(currentSpillOffset) +
                              " 最终偏移=" + std::to_string(actualOffset));
        }

        Utils::Debug::info("栈布局: 溢出区域分配完成，共 " + std::to_string(spilledRegs[func].size()) + " 个寄存器");
    } else {
        Utils::Debug::info("栈布局: 没有溢出寄存器需要分配");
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
                     int offset = positions[reg].getOffset();
                     // 检查偏移量是否在ARM64立即数范围内
                     if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                         // 偏移量超出范围，使用临时寄存器计算地址
                         int tempReg = RegisterManager::getPhysicalRegister(16); // x16
                         int absOffset = -offset; // 转为正数

                         // 生成大立即数加载指令序列和寄存器操作数
                         auto [loadSeq, tempRegOp] = loadLargeImmediate(absOffset, tempReg, ARMRegType::POINTER);
                         for (auto &loadInst : loadSeq) {
                             newInstructions.push_back(std::move(loadInst));
                         }

                         // 生成地址计算指令：SUB tempReg, FP, tempReg
                         auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                         subInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                         subInst->addOperand(ARMOperand::createRegister(
                             RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                         subInst->addOperand(*tempRegOp);  // 使用同一个寄存器操作数
                         newInstructions.push_back(std::move(subInst));

                         // 生成STR指令，使用临时寄存器作为基址，偏移量为0
                         auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                         strInst->addOperand(ARMOperand::createRegister((int)reg));
                         strInst->addOperand(ARMOperand::createMemory(tempReg, 0));
                         newInstructions.push_back(std::move(strInst));
                     } else {
                         // 偏移量在范围内，直接使用STR指令
                         auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                         strInst->addOperand(ARMOperand::createRegister((int)reg));
                         strInst->addOperand(positions[reg]);
                         newInstructions.push_back(std::move(strInst));
                     }
                 }
                 called = true;
             }

             newInstructions.push_back(std::make_unique<ARMInstruction>(*inst));

             // 在调用后恢复 caller-saved
             if (called && inst->getType() == ARMInstrType::BL) {
                 for (auto reg : func->usedCallersaved) {
                     int offset = positions[reg].getOffset();
                     // 检查偏移量是否在ARM64立即数范围内
                     if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                         // 偏移量超出范围，使用临时寄存器计算地址
                         int tempReg = RegisterManager::getPhysicalRegister(16); // x16
                         int absOffset = -offset; // 转为正数

                         // 生成大立即数加载指令序列和寄存器操作数
                         auto [loadSeq, tempRegOp] = loadLargeImmediate(absOffset, tempReg, ARMRegType::POINTER);
                         for (auto &loadInst : loadSeq) {
                             newInstructions.push_back(std::move(loadInst));
                         }

                         // 生成地址计算指令：SUB tempReg, FP, tempReg
                         auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                         subInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                         subInst->addOperand(ARMOperand::createRegister(
                             RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                         subInst->addOperand(*tempRegOp);  // 使用同一个寄存器操作数
                         newInstructions.push_back(std::move(subInst));

                         // 生成LDR指令，使用临时寄存器作为基址，偏移量为0
                         auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                         ldrInst->addOperand(ARMOperand::createRegister((int)reg));
                         ldrInst->addOperand(ARMOperand::createMemory(tempReg, 0));
                         newInstructions.push_back(std::move(ldrInst));
                     } else {
                         // 偏移量在范围内，直接使用LDR指令
                         auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                         ldrInst->addOperand(ARMOperand::createRegister((int)reg));
                         ldrInst->addOperand(positions[reg]);
                         newInstructions.push_back(std::move(ldrInst));
                     }
                 }
                 called = false;
             }
         }

         bb->instructions.swap(newInstructions);
     }
 }

// 解析溢出槽占位符：将SPILL_SLOT操作数替换为实际的内存操作数
void ARMModule::resolveSpillSlots(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::info("解析溢出槽: 开始处理函数 " + func->getName());

    int resolvedCount = 0;
    int largeOffsetCount = 0;

    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

        for (auto& inst : bb->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());
            bool hasLargeOffset = false;

            // 检查是否有需要处理的大偏移量spill slot
            for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                ARMOperand& op = armInst->getOperand(i);

                if (op.isSpillSlot()) {
                    int vreg = op.getValue(); // 虚拟寄存器编号

                    // 从函数的spill slot映射中获取实际偏移
                    int spillOffset = func->getSpillSlot(vreg);
                    if (spillOffset != -1) {
                        // 检查偏移量是否超出ARM64立即数范围
                        if (spillOffset < -256 || spillOffset > 252 || (spillOffset % 4 != 0)) {
                            hasLargeOffset = true;
                            largeOffsetCount++;

                            Utils::Debug::info("解析溢出槽: vreg" + std::to_string(vreg) +
                                              " 偏移=" + std::to_string(spillOffset) + " 超出范围，需要分解");
                            break;
                        } else {
                            // 偏移量在范围内，直接替换
                            op = ARMOperand::createMemory(29, spillOffset); // x29 = FP
                            resolvedCount++;

                            Utils::Debug::verbose("解析溢出槽: vreg" + std::to_string(vreg) +
                                                " -> [x29, #" + std::to_string(spillOffset) + "]");
                        }
                    } else {
                        Utils::Debug::error("解析溢出槽失败: 找不到 vreg" + std::to_string(vreg) + " 的偏移");
                    }
                }
            }

            if (hasLargeOffset) {
                // 处理大偏移量：将指令分解为多个指令
                handleLargeOffsetSpillInstruction(armInst, func, newInstructions);
            } else {
                // 正常指令，直接添加
                newInstructions.push_back(std::make_unique<ARMInstruction>(*armInst));
            }
        }

        // 替换基本块中的指令
        bb->instructions.swap(newInstructions);
    }

    Utils::Debug::info("解析溢出槽完成: 函数 " + func->getName() +
                      " 共解析 " + std::to_string(resolvedCount) + " 个溢出槽，" +
                      std::to_string(largeOffsetCount) + " 个大偏移量");
}

// 处理包含大偏移量spill slot的指令
void ARMModule::handleLargeOffsetSpillInstruction(ARMInstruction* inst, ARMFunction* func,
                                                  std::vector<std::unique_ptr<ARMInstruction>>& newInstructions) {
    // 使用固定的临时寄存器 x16 (IP0) 来处理大偏移量
    // x16 是调用者保存的寄存器，可以安全地用作临时寄存器
    const int tempReg = 16; // x16

    // 处理指令中的每个spill slot操作数
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        ARMOperand& op = inst->getOperand(i);

        if (op.isSpillSlot()) {
            int vreg = op.getValue();
            int spillOffset = func->getSpillSlot(vreg);

            if (spillOffset != -1 && (spillOffset < -256 || spillOffset > 252 || (spillOffset % 4 != 0))) {
                // 生成基址计算指令：ADD/SUB x16, x29, #spillOffset
                if (spillOffset >= -4095 && spillOffset <= 4095) {
                    if (spillOffset >= 0) {
                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                        addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                        addInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER)); // x29 = FP
                        addInst->addOperand(ARMOperand::createImmediate(spillOffset));
                        newInstructions.push_back(std::move(addInst));
                    } else {
                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                        subInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                        subInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER)); // x29 = FP
                        subInst->addOperand(ARMOperand::createImmediate(-spillOffset));
                        newInstructions.push_back(std::move(subInst));
                    }
                } else {
                    // 偏移量太大，需要使用MOV+ADD
                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                    movInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                    movInst->addOperand(ARMOperand::createImmediate(spillOffset));
                    newInstructions.push_back(std::move(movInst));

                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                    addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                    addInst->addOperand(ARMOperand::createRegister(29, ARMRegType::POINTER)); // x29 = FP
                    addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                    newInstructions.push_back(std::move(addInst));
                }

                // 将spill slot操作数替换为使用临时寄存器的内存操作数
                op = ARMOperand::createMemory(tempReg, 0);

                Utils::Debug::info("大偏移量处理: vreg" + std::to_string(vreg) +
                                  " 偏移=" + std::to_string(spillOffset) +
                                  " -> 使用临时寄存器 x" + std::to_string(tempReg));
                break; // 假设每个指令只有一个spill slot操作数
            }
        }
    }

    // 添加修改后的原指令
    newInstructions.push_back(std::make_unique<ARMInstruction>(*inst));
}

 } // namespace ARM
 } // namespace Target