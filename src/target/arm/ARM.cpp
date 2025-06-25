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

#include "target/arm/ARM.h"
#include "target/arm/ARMInstructionSet.h"
#include "utils/Debug.h"
#include <algorithm>
#include <cassert>
#include <sstream>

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

std::string ARMBasicBlock::toString() const
{
    std::ostringstream oss;
    oss << name << ":\n";
    
    for (const auto& instr : instructions) {
        oss << "    " << instr->toString() << "\n";
    }
    
    return oss.str();
}

// ARMFunction实现

ARMFunction::ARMFunction(const std::string& name)
    : name(name), parent(nullptr), isExternal(false), stackFrameSize(0) 
{
    allocas=std::unordered_map<int,int>();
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

std::string ARMFunction::toString() const
{
    std::ostringstream oss;
    
    if (isExternal) {
        oss << ".extern " << name << "\n";
    } else {
        oss << ".global " << name << "\n";
        oss << name << ":\n";
        
        for (const auto& block : basicBlocks) {
            oss << block->toString();
        }
    }
    
    return oss.str();
}

// ARMGlobalVariable实现

ARMGlobalVariable::ARMGlobalVariable(const std::string& name, size_t size)
    : name(name), size(size), alignment(8), isConstant(false)
{
}

std::string ARMGlobalVariable::toString() const
{
    std::ostringstream oss;
    
    oss << ".align " << alignment << "\n";
    
    if (isConstant) {
        oss << ".const ";
    } else {
        oss << ".global ";
    }
    
    oss << name << "\n";
    oss << name << ":\n";
    
    // 初始化数据
    if (!initialData.empty()) {
        oss << ".byte ";
        for (size_t i = 0; i < initialData.size(); ++i) {
            oss << static_cast<int>(initialData[i]);
            if (i < initialData.size() - 1) {
                oss << ", ";
            }
        }
        oss << "\n";
    } else {
        oss << ".space " << size << "\n";
    }
    
    return oss.str();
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

// 记录变量分配，用于后续栈布局计算
void ARMModule::recordVarAllocation(ARMFunction* func, int regNum, int size) {
    if (!func) return;
    
    VarAllocation allocation;
    allocation.regNum = regNum;
    allocation.size = size;
    allocation.offset = 0; // 初始化为0，后续计算
    
    // 如果没有这个函数的记录，创建一个空的向量
    if (varAllocations.find(func) == varAllocations.end()) {
        varAllocations[func] = std::unordered_map<int,VarAllocation>();
        AllocationOrder[func] = std::queue<int>();
    }
    
    varAllocations[func][regNum]=allocation;
    AllocationOrder[func].push(regNum);
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, "函数 " + func->getName() + " 记录变量：x" + 
                      std::to_string(regNum) + " 大小：" + std::to_string(size));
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
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, "函数 " + func->getName() + " 记录溢出寄存器：v" + 
                      std::to_string(vreg) + " 大小：" + std::to_string(size));
}

// 计算栈布局：为所有变量和溢出寄存器在栈上分配空间
void ARMModule::calculateStackLayout(ARMFunction* func) {
    if (!func) return;
    
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, "重新计算函数 " + func->getName() + " 的栈布局");
    
    // 计算栈帧大小
    int stackSize = 0; // 基础栈帧大小，用于保存FP/LR
    
    // 1. 分配局部变量空间
    // 变量从栈底向上分配，通过FP访问
    int variableSpace = 0;
    if (varAllocations.find(func) != varAllocations.end()) {
        auto allocs=varAllocations[func];
        auto allocOrder=AllocationOrder[func];
        while(!allocOrder.empty())
        {
            int vreg=allocOrder.front();
            auto var=&varAllocations[func][vreg];
            int alignedSize = (var->size + 7) & ~7;
            variableSpace += alignedSize;
            // 设置变量相对于FP的偏移量
            var->offset = stackSize;
            stackSize += alignedSize;
            allocOrder.pop();
        }
    }

    
    // 2. 分配溢出寄存器空间
    int spillSpace = 0;
    if (spilledRegs.find(func) != spilledRegs.end()) {
        for (auto& [vreg, size] : spilledRegs[func]) {
            // 确保8字节对齐
            int alignedSize = (size + 7) & ~7;
            spillSpace += alignedSize;
            // 设置溢出寄存器槽位相对于FP的偏移量
            func->setSpillSlot(vreg, stackSize);
            stackSize += alignedSize;
        }
    }
    
    // 3. 分配被调用者保存寄存器空间 (x19, x20)
    // 这些寄存器应该在栈帧底部保存，便于访问
    int calleeSavedSpace = 16; // x19 和 x20 各占8字节
    
    // 4. 确保栈帧总大小16字节对齐
    if (stackSize % 16 != 0) {
        int padding = 16 - (stackSize % 16);
        stackSize += padding;
    }
    
    // 5. 设置函数的栈帧大小
    func->setStackFrameSize(stackSize);
    
    DEBUG_INFO_CAT(Utils::DebugCategory::BACKEND, "函数 " + func->getName() + " 栈帧大小：" + 
                  std::to_string(stackSize) + " 字节 (变量空间: " + std::to_string(variableSpace) + 
                  ", 溢出空间: " + std::to_string(spillSpace) + 
                  ", 被调用者保存: " + std::to_string(calleeSavedSpace) + ")");
    
    // 6. 检查并清除入口块中已有的栈帧设置指令，避免重复
    for (auto& bb : func->getBasicBlocks()) {
        if (bb->getName() == "entry") {
            // 移除所有重复的变量地址计算指令
            std::vector<size_t> toRemove;
            
            // 第一遍：标记要删除的指令
            for (size_t i = 0; i < bb->getInstructions().size(); i++) {
                auto& inst = bb->getInstructions()[i];
                if (inst->getType() == ARMInstrType::ADD) {
                    // 如果是设置x19/x20地址的指令，则移除
                    auto armInst = static_cast<ARMInstruction*>(inst.get());
                    if (armInst->getNumOperands() >= 2) {
                        const auto& op1 = armInst->getOperand(0);
                        const auto& op2 = armInst->getOperand(1);
                        
                        // 检查是否是x19/x20 = fp + offset
                        if (op1.isRegister() && op2.isRegister() &&
                            (op1.getValue() == 19 || op1.getValue() == 20) &&
                            op2.getValue() == static_cast<int>(::ARM::Register::FP)) {
                            toRemove.push_back(i);
                        }
                    }
                }
                // 如果是多余的STP x19, x20指令，也移除
                else if (inst->getType() == ARMInstrType::STP) {
                    auto armInst = static_cast<ARMInstruction*>(inst.get());
                    if (armInst->getNumOperands() >= 3) {
                        const auto& op1 = armInst->getOperand(0);
                        const auto& op2 = armInst->getOperand(1);
                        
                        if (op1.isRegister() && op2.isRegister() &&
                            op1.getValue() == 19 && op2.getValue() == 20) {
                            // 在入口块开头保留一个STP指令，其余删除
                            if (i > 0) {
                                toRemove.push_back(i);
                            }
                        }
                    }
                }
            }
            
            // 从后向前删除指令，避免索引问题
            std::sort(toRemove.begin(), toRemove.end(), std::greater<size_t>());
            for (size_t idx : toRemove) {
                bb->removeInstruction(idx);
            }
            
            break;
        }
    }
    
    // 7. 确保每个入口块都有正确的变量地址初始化指令
    for (auto& bb : func->getBasicBlocks()) {
        if (bb->getName() == "entry") {
            // 在入口块添加保存x19/x20指令
            auto saveRegsInst = std::make_unique<ARMInstruction>(ARMInstrType::STP);
            saveRegsInst->addOperand(ARMOperand::createRegister(19)); // x19
            saveRegsInst->addOperand(ARMOperand::createRegister(20)); // x20
            saveRegsInst->addOperand(ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), -16)); // [fp, #-16]
            
            // 插入在序言之后
            bb->insertInstAfterPrologue(std::move(saveRegsInst));
            
            break;
        }
    }
    
    // 8. 确保函数退出时正确恢复寄存器
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (inst->getType() == ARMInstrType::RET) {
                // 找到所有退出点，在RET指令前添加恢复x19/x20的指令
                auto loadRegsInst = std::make_unique<ARMInstruction>(ARMInstrType::LDP);
                loadRegsInst->addOperand(ARMOperand::createRegister(19)); // x19
                loadRegsInst->addOperand(ARMOperand::createRegister(20)); // x20
                loadRegsInst->addOperand(ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), -16)); // [fp, #-16]
                
                // 插入在RET指令前
                auto instIt = std::find_if(bb->getInstructions().begin(), bb->getInstructions().end(),
                                          [&inst](const auto& i) { return i.get() == inst.get(); });
                if (instIt != bb->getInstructions().end()) {
                    bb->insertInstBefore(instIt, std::move(loadRegsInst));
                }
            }
        }
    }
}

// 获取变量的栈偏移量
int ARMModule::getVarOffset(ARMFunction* func, int regNum){
    if (!func)
    {
        return -1;
    }
    if(varAllocations.find(func) == varAllocations.end())
    {
        return -2;
    }
    auto allocas=varAllocations[func];
    int off=allocas[regNum].offset;
    return off;
}

std::string ARMModule::toString() const
{
    std::ostringstream oss;
    
    // 模块注释头
    oss << "// Module: " << name << "\n\n";
    
    // 添加外部符号声明
    oss << ".extern _sysy_starttime\n";
    oss << ".extern _sysy_stoptime\n";
    oss << ".extern getarray\n";
    oss << ".extern getch\n";
    oss << ".extern getfarray\n";
    oss << ".extern getfloat\n";
    oss << ".extern getint\n";
    
    // 全局变量
    for (const auto& globalVar : globalVariables) {
        oss << globalVar->toString() << "\n";
    }
    
    // 函数
    for (const auto& function : functions) {
        oss << function->toString() << "\n";
    }
    
    // 添加外部符号声明（用于输出）
    oss << ".extern putarray\n";
    oss << ".extern putch\n";
    oss << ".extern putf\n";
    oss << ".extern putfarray\n";
    oss << ".extern putfloat\n";
    oss << ".extern putint\n";
    
    return oss.str();
}

} // namespace ARM
} // namespace Target 