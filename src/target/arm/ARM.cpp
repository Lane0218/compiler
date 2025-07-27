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
    : name(name), parent(nullptr), isExternal(false), stackFrameSize(0), nextTempVirtualRegId(1000), argsNum(0)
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

void cmpdefUse(ARMInstruction* inst, std::map<int,int>& defs, std::map<int,int>& uses)
{
    defs.clear();
    uses.clear();
    
    std::set<int> specialPhysicalRegs = {19, 20, 29};

    ::ARM::Opcode type = inst->getType();
    
    switch (type) {
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCVT:
        case ::ARM::Opcode::FCVTZS:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum]=0;
                    }
                }
            }

            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg]=i;
                    }
                }
            }
            break;
        
        // 内存存储指令：所有操作数都是使用
        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg]=i;
                    }
                }
            }
            break;
        
        // 比较指令：所有操作数都是使用
        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
            }
            break;
        
        // 分支指令：所有操作数都是使用
        case ::ARM::Opcode::B:
        case ::ARM::Opcode::BCOND:
        case ::ARM::Opcode::BL:
        case ::ARM::Opcode::CBZ:
        case ::ARM::Opcode::CBNZ:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
            }
            break;
        
        // 返回指令：可能有一个返回值寄存器作为使用
        case ::ARM::Opcode::RET:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
            }
            break;
        
        // 算术运算指令和逻辑运算指令：第一个操作数通常是定义，其他是使用
        case ::ARM::Opcode::ADD:
        case ::ARM::Opcode::SUB:
        case ::ARM::Opcode::MUL:
        case ::ARM::Opcode::SDIV:
        case ::ARM::Opcode::FADD:
        case ::ARM::Opcode::FSUB:
        case ::ARM::Opcode::FMUL:
        case ::ARM::Opcode::FDIV:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum]=0;
                    }
                }
            }
            // 其余操作数都是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=i;
                    }
                }
            }
            break;
        
        // 移动指令：第一个操作数是定义，第二个是使用
        case ::ARM::Opcode::MOV:
        case ::ARM::Opcode::MOVZ:
        case ::ARM::Opcode::MOVK:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum]=0;
                    }
                }
            }
            if (inst->getNumOperands() > 1) {
                const auto& op = inst->getOperand(1);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum]=1;
                    }
                }
            }
            break;
        
        // 所有其他指令：默认处理方式
        default:
            // 安全的默认处理：假设第一个寄存器操作数是def，其余是use
            bool foundDef = false;
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        if (!foundDef) {
                            defs[regNum]=i;
                            foundDef = true;
                        } else {
                            uses[regNum]=i;
                        }
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg]=i;
                    }
                }
            }
            break;
        }
}

void ARMFunction::insertSpillInst(int vreg,int size)
{
    int alignedSize = (size + 7) & ~7;
    spilledRegs.insert(vreg);
    int offset=-1*currentStackSize;
    currentStackSize += alignedSize;
    std::map<int,int> defs, uses;
    for (auto& bb : getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        for (auto inst = bb->getInstructions().begin(); inst != bb->getInstructions().end();inst++) {
            ARMInstruction* armInst=inst->get();
            cmpdefUse(armInst,defs,uses);
            if(uses.count(vreg)>0)
            {
                ARMOperand op1=armInst->getOperand(uses[vreg]);
                ARMOperand op2=ARMOperand::createMemory(29,offset,1);
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                ldrInst->addOperand(op1);
                ldrInst->addOperand(op2);
                //Utils::Debug::warn(ldrInst->toString());
                newInstructions.push_back(std::move(ldrInst));
            }
            auto insertInst = std::make_unique<ARMInstruction>(armInst->getType());
            for(int i=0;i<armInst->getNumOperands();++i)
            {
                auto op=armInst->getOperand(i);
                insertInst->addOperand(op);
            }
            insertInst->setCondition(armInst->getCondition());
            newInstructions.push_back(std::move(insertInst));
            if(defs.count(vreg)>0)
            {
                ARMOperand op1=armInst->getOperand(defs[vreg]);
                ARMOperand op2=ARMOperand::createMemory(29,offset,1);
                auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                strInst->addOperand(op1);
                strInst->addOperand(op2);
                newInstructions.push_back(std::move(strInst));
                //Utils::Debug::warn(inst->get()->toString());
            }
        }
        bb->instructions.swap(newInstructions);
    }
}

int ARMFunction::createTempVirtualRegister()
{
    return nextTempVirtualRegId++;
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

ARMGlobalVariable::ARMGlobalVariable(const std::string& name, size_t size)
    : name(name), size(size), alignment(8), isConstant(false)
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
    DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL, "函数 " + func->getName() + " 记录变量：x" + 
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
    DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL, "函数 " + func->getName() + " 记录溢出寄存器：v" + 
                      std::to_string(vreg) + " 大小：" + std::to_string(size));
}

void ARMModule::calculateLocalVarLayout(ARMFunction* func)
{
    int stackSize=0;
    int variableSpace = 0;
    if (varAllocations.find(func) != varAllocations.end()) {
        auto allocs=varAllocations[func];
        auto allocOrder=AllocationOrder[func];
        while(!allocOrder.empty())
        {
            int vreg=allocOrder.front();
            auto var=&varAllocations[func][vreg];
            int alignedSize = (var->size + 7) & ~7;  // 8字节对齐
            variableSpace += alignedSize;
            // 设置变量相对于FP的偏移量
            var->offset = -1*stackSize;
            stackSize += alignedSize;
            allocOrder.pop();
        }
    }
    
    // 记录原始栈大小
    int originalStackSize = stackSize;
    
    // 确保16字节对齐
    if (stackSize % 16 != 0) {
        int padding = 16 - (stackSize % 16);
        stackSize += padding;
        Utils::Debug::info("栈对齐: 函数 " + func->getName() + " 栈大小从 " + 
                          std::to_string(originalStackSize) + " 字节调整为 " + 
                          std::to_string(stackSize) + " 字节 (16字节对齐)");
    } else {
        Utils::Debug::info("栈对齐: 函数 " + func->getName() + " 栈大小已是16字节对齐: " + 
                          std::to_string(stackSize) + " 字节");
    }
    
    func->currentStackSize=stackSize;
}

void ARMModule::ReplaceAllocas(ARMFunction* func)
{
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        for (auto inst = bb->getInstructions().begin(); inst != bb->getInstructions().end();inst++)
        {
            ARMInstruction* armInst=inst->get();
            auto insertInst = std::make_unique<ARMInstruction>(armInst->getType());
            if(!(armInst->getType()== Target::ARM::ARMInstrType::ADD||armInst->getType()== Target::ARM::ARMInstrType::MOV))
            {
                for(int i=0;i<armInst->getNumOperands();++i)
                {
                    auto op=armInst->getOperand(i);
                    if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                        int offset=getVarOffset(func,op.getValue());
                        ARMOperand newOp=ARMOperand::createMemory(29,offset);
                        op=newOp;
                    }
                    else if(op.isMemory()&&op.getValue() >= 100&&op.isAlloca())
                    {
                        int offset=getVarOffset(func,op.getValue());
                        ARMOperand newOp=ARMOperand::createMemory(29,offset);
                        op=newOp;
                    }
                    insertInst->addOperand(op);
                }
                insertInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(insertInst));
            }
            else if(armInst->getType()== Target::ARM::ARMInstrType::ADD)
            {
                int haveAllocas=-1;
                for(int i=0;i<3;++i)
                {
                    auto op=armInst->getOperand(i);
                    if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                        haveAllocas=i;
                    }
                }
                if(haveAllocas<0)
                {
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        insertInst->addOperand(op);
                    }
                    insertInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(insertInst));
                }
                else
                {
                    if(!haveAllocas==1)
                        abort();
                    auto op0=armInst->getOperand(0);
                    auto op2=armInst->getOperand(2);
                    auto op1_org=armInst->getOperand(1);
                    int offset=getVarOffset(func,op1_org.getValue());
                    if(offset==0)
                    {
                        auto op1=ARMOperand::createRegister(29,0,ARMRegType::ADDR);
                        insertInst->addOperand(op0);
                        insertInst->addOperand(op1);
                        insertInst->addOperand(op2);
                        newInstructions.push_back(std::move(insertInst));
                    }
                    else
                    {
                        auto x29Reg=ARMOperand::createRegister(29,0,ARMRegType::ADDR);
                        auto insertAddInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::SUB);
                        int tempRegNum= func->createTempVirtualRegister();
                        auto tempReg=ARMOperand::createRegister(tempRegNum, false, ARMRegType::ADDR);
                        auto immOprd=ARMOperand::createImmediate(offset*(-1));
                        insertAddInst->addOperand(tempReg);
                        insertAddInst->addOperand(x29Reg);
                        insertAddInst->addOperand(immOprd);
                        newInstructions.push_back(std::move(insertAddInst));
                        insertInst->addOperand(op0);
                        insertInst->addOperand(tempReg);
                        insertInst->addOperand(op2);
                        newInstructions.push_back(std::move(insertInst));
                    }
                }
            }
            else
            {
                int haveAllocas=-1;
                for(int i=0;i<2;++i)
                {
                    auto op=armInst->getOperand(i);
                    if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                        haveAllocas=i;
                    }
                }
                if(haveAllocas<0)
                {
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        insertInst->addOperand(op);
                    }
                    insertInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(insertInst));
                }
                else
                {
                    if(!haveAllocas==1)
                        abort();
                    auto op0=armInst->getOperand(0);
                    auto op1_org=armInst->getOperand(1);
                    int offset=getVarOffset(func,op1_org.getValue());
                    if(offset==0)
                    {
                        auto op1=ARMOperand::createRegister(29,0,ARMRegType::ADDR);
                        insertInst->addOperand(op0);
                        insertInst->addOperand(op1);
                        newInstructions.push_back(std::move(insertInst));
                    }
                    else
                    {
                        auto insertInst=std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::SUB);
                        auto x29Reg=ARMOperand::createRegister(29,0,ARMRegType::ADDR);
                        auto immOprd=ARMOperand::createImmediate(offset*(-1));
                        insertInst->addOperand(op0);
                        insertInst->addOperand(x29Reg);
                        insertInst->addOperand(immOprd);
                        newInstructions.push_back(std::move(insertInst));
                    }
                }
            }
        }
        bb->instructions.swap(newInstructions);
    }
}

// 计算栈布局：为所有变量和溢出寄存器在栈上分配空间
void ARMModule::calculateStackLayout(ARMFunction* func) {
    if (!func) return;
    
    DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL, "继续计算函数 " + func->getName() + " 的栈布局");
    
    // 计算栈帧大小
    int stackSize = func->currentStackSize; // 基础栈帧大小，用于保存FP/LR

    // 记录原始栈大小
    int originalStackSize = stackSize;
    
    // 确保栈帧总大小16字节对齐 - ARM64 ABI要求
    if (stackSize % 16 != 0) {
        int padding = 16 - (stackSize % 16);
        stackSize += padding;
        Utils::Debug::info("栈布局: 函数 " + func->getName() + " 栈帧大小从 " + 
                          std::to_string(originalStackSize) + " 字节调整为 " + 
                          std::to_string(stackSize) + " 字节 (16字节对齐)");
    } else {
        Utils::Debug::info("栈布局: 函数 " + func->getName() + " 栈帧大小已是16字节对齐: " + 
                          std::to_string(stackSize) + " 字节");
    }
    
    // 设置函数的栈帧大小
    func->setStackFrameSize(stackSize);
    
    // 检查并清除入口块中已有的栈帧设置指令，避免重复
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
    
    /*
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
    }*/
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

void ARMModule::addCallerSaved_and_adjustLocalVariable(ARMFunction* func)
{
    DEBUG_INFO_CAT(Utils::DebugCategory::INST_SEL, "为函数 " + func->getName() + "补全指令 with CallerSaved"+std::to_string(func->usedCallersaved.size()));
    
    // 计算需要的额外栈空间
    int additionalStackSize = 8 * ((func->argsNum >= 8 ? 8 : func->argsNum) + func->usedCallersaved.size());
    
    // 确保额外栈空间也是16字节对齐
    int originalAdditionalSize = additionalStackSize;
    if (additionalStackSize % 16 != 0) {
        int padding = 16 - (additionalStackSize % 16);
        additionalStackSize += padding;
        Utils::Debug::info("调用者保存: 函数 " + func->getName() + " 额外栈空间从 " + 
                          std::to_string(originalAdditionalSize) + " 字节调整为 " + 
                          std::to_string(additionalStackSize) + " 字节 (16字节对齐)");
    } else {
        Utils::Debug::info("调用者保存: 函数 " + func->getName() + " 额外栈空间已是16字节对齐: " + 
                          std::to_string(additionalStackSize) + " 字节");
    }
    
    std::unordered_map<Register,ARMOperand> positions;
    int offset=additionalStackSize-8;
    for(int i=0;i<8&&i<func->argsNum;++i)
    {
        positions[Register(i)]=ARMOperand::createMemory(31,offset);
        offset-=8;
    }
    for(auto reg=func->usedCallersaved.begin();reg!=func->usedCallersaved.end();++reg)
    {
        positions[*reg]=ARMOperand::createMemory(31,offset);
        offset-=8;
    }
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        int ready_to_end=0;
        int called=0;
        int inserted=0;
        for (auto inst = bb->getInstructions().begin(); inst != bb->getInstructions().end();inst++) {
            ARMInstruction* armInst=inst->get();
            if(called&&!(armInst->getType()==ARMInstrType::ADD&&armInst->getOperand(0).isRegister()&&armInst->getOperand(0).getValue()==31))
            {
                if(additionalStackSize>0)
                {
                    for(auto reg=func->usedCallersaved.rbegin();reg!=func->usedCallersaved.rend();++reg)
                    {
                        auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                        ldrInst->addOperand(ARMOperand::createRegister(int(*reg)));
                        ldrInst->addOperand(positions[*reg]);
                        newInstructions.push_back(std::move(ldrInst));
                    }
                }
                called=0;
            }
            if(!inserted&&!((armInst->getType()==ARMInstrType::MOV&&armInst->getOperand(1).isRegister()&& armInst->getOperand(1).getValue()==0)||
                        (armInst->getType()==ARMInstrType::ADD&&armInst->getOperand(0).isRegister()&&armInst->getOperand(0).getValue()==31)))
            {
                if(ready_to_end)
                {
                    if(additionalStackSize>0)
                    {
                        for(int i=((func->argsNum>=8?8:func->argsNum)-1);i>=0;--i)
                        {
                            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                            ldrInst->addOperand(ARMOperand::createRegister(i));
                            ldrInst->addOperand(positions[Register(i)]);
                            newInstructions.push_back(std::move(ldrInst));
                        }
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        addInst->addOperand(ARMOperand::createImmediate(additionalStackSize));
                        newInstructions.push_back(std::move(addInst));
                        ready_to_end=0;
                    }
                }
            }
            if((armInst->getType()==ARMInstrType::SUB&&armInst->getOperand(0).isRegister()&& armInst->getOperand(0).getValue()==31)
                || armInst->getType()==ARMInstrType::BL)
            {
                if(additionalStackSize>0&&!ready_to_end&&!called&&!inserted)
                {
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(ARMOperand::createRegister(31,true));
                    subInst->addOperand(ARMOperand::createRegister(31,true));
                    subInst->addOperand(ARMOperand::createImmediate(additionalStackSize));
                    newInstructions.push_back(std::move(subInst));
                    for(int i=0;i<8&&i<func->argsNum;++i)
                    {
                        auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                        strInst->addOperand(ARMOperand::createRegister(i));
                        strInst->addOperand(positions[Register(i)]);
                        newInstructions.push_back(std::move(strInst));
                    }
                    for(auto reg=func->usedCallersaved.begin();reg!=func->usedCallersaved.end();++reg)
                    {
                        auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                        strInst->addOperand(ARMOperand::createRegister(int(*reg)));
                        strInst->addOperand(positions[*reg]);
                        newInstructions.push_back(std::move(strInst));
                    }
                    ready_to_end=1;
                    inserted=1;
                }
            }
            if(armInst->getType()==ARMInstrType::BL)
            {
                called=1;
                inserted=0;
            }
            auto insertInst = std::make_unique<ARMInstruction>(armInst->getType());
            for(int i=0;i<armInst->getNumOperands();++i)
            {
                auto op=armInst->getOperand(i);
                if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                    int offset=getVarOffset(func,op.getValue());
                    ARMOperand newOp=ARMOperand::createMemory(29,offset);
                    op=newOp;
                }
                insertInst->addOperand(op);
            }
            insertInst->setCondition(armInst->getCondition());

            newInstructions.push_back(std::move(insertInst));
        }
        if(called&&ready_to_end)
        {
            if(additionalStackSize>0)
            {
                for(auto reg=func->usedCallersaved.rbegin();reg!=func->usedCallersaved.rend();++reg)
                {
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(int(*reg)));
                    ldrInst->addOperand(positions[*reg]);
                    newInstructions.push_back(std::move(ldrInst));
                }
            }
            for(int i=((func->argsNum>=8?8:func->argsNum)-1);i>=0;--i)
            {
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                ldrInst->addOperand(ARMOperand::createRegister(i));
                ldrInst->addOperand(positions[Register(i)]);
                newInstructions.push_back(std::move(ldrInst));
            }
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            addInst->addOperand(ARMOperand::createRegister(31,true));
            addInst->addOperand(ARMOperand::createRegister(31,true));
            addInst->addOperand(ARMOperand::createImmediate(additionalStackSize));
            newInstructions.push_back(std::move(addInst));
            ready_to_end=0;
        }
        bb->instructions.swap(newInstructions);
    }
}



} // namespace ARM
} // namespace Target 