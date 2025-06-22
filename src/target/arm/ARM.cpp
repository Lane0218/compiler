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
        ::ARM::Opcode type = (*it)->getType();
        // 通常在STP之后，这里假设第一个STP就是序言的结束
        if (type == ::ARM::Opcode::STP) {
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
        ::ARM::Opcode type = (*it)->getType();
        if (type == ::ARM::Opcode::RET || type == ::ARM::Opcode::B) {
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
    for (auto& func : functions) {
        if (func->getName() == name) {
            return func.get();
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
    for (auto& var : globalVariables) {
        if (var->getName() == name) {
            return var.get();
        }
    }
    return nullptr;
}

std::string ARMModule::toString() const
{
    std::ostringstream oss;
    
    // 输出全局变量
    if (!globalVariables.empty()) {
        oss << ".data\n";
        for (const auto& var : globalVariables) {
            oss << var->toString() << "\n";
        }
    }
    
    // 输出函数
    if (!functions.empty()) {
        oss << ".text\n";
        for (const auto& func : functions) {
            oss << func->toString() << "\n";
        }
    }
    
    return oss.str();
}

} // namespace ARM
} // namespace Target 