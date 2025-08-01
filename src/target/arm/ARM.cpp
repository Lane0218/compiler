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





int ARMFunction::createTempVirtualRegister()
{
    int regId = VirtualRegisterManager::allocateARMTempRegister();
    DEBUG_INFO("[调试] 创建临时寄存器: " + VRegPrinter::formatVReg(regId));
    return regId;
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

    // *** 关键修改：计算函数序言中寄存器保存所需的空间 ***
    // 注意：此时寄存器分配还未完成，usedCalleesaved为空
    // 但从汇编代码可以看出，编译器总是为x19-x28分配固定的96字节空间
    // 这个计算必须与ARMAsmPrinter::printARMFunctionPrologue中的实际分配保持一致

    // 固定的函数序言栈空间：96字节
    // 包括：x29,x30(16字节) + x19-x28保存空间(80字节)
    int totalPrologueStackSize = 96;

    Utils::Debug::info("栈布局: 函数 " + func->getName() + " 使用固定的函数序言栈空间: " +
                      std::to_string(totalPrologueStackSize) + " 字节 " +
                      "(注意：此时寄存器分配未完成，使用固定值)");

    if (varAllocations.find(func) != varAllocations.end()) {
        auto allocs=varAllocations[func];
        auto allocOrder=AllocationOrder[func];
        while(!allocOrder.empty())
        {
            int vreg=allocOrder.front();
            auto var=&varAllocations[func][vreg];
            int alignedSize = (var->size + 7) & ~7;  // 8字节对齐
            variableSpace += alignedSize;
            stackSize += alignedSize;

            // *** 关键修改：偏移量需要考虑寄存器保存空间 ***
            // 变量偏移量 = -(变量栈空间 + 函数序言寄存器保存空间)
            var->offset = -1 * (stackSize + totalPrologueStackSize);

            Utils::Debug::verbose("栈布局: 函数 " + func->getName() + " 变量v" +
                                std::to_string(vreg) + " 偏移量: " + std::to_string(var->offset) +
                                " (大小: " + std::to_string(var->size) + " 字节)");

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

    Utils::Debug::info("栈布局: 函数 " + func->getName() + " 总栈空间需求: " +
                      std::to_string(stackSize + totalPrologueStackSize) + " 字节 " +
                      "(变量: " + std::to_string(stackSize) + " + 寄存器: " +
                      std::to_string(totalPrologueStackSize) + ")");
}

// 生成加载大立即数的指令序列
std::vector<std::unique_ptr<ARMInstruction>> ARMModule::loadLargeImmediate(int64_t imm, int destReg) {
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
        movzInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        movzInst->addOperand(ARMOperand::createImmediate(low16));
        movzInst->addOperand(ARMOperand::createImmediate(0)); // lsl #0
        instructions.push_back(std::move(movzInst));
        firstMove = false;
    }

    // 生成MOVK指令加载其他非零16位段
    if (mid16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        movInst->addOperand(ARMOperand::createImmediate(mid16));
        movInst->addOperand(ARMOperand::createImmediate(16)); // lsl #16
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (high16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        movInst->addOperand(ARMOperand::createImmediate(high16));
        movInst->addOperand(ARMOperand::createImmediate(32)); // lsl #32
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    if (top16 != 0) {
        ARMInstrType instrType = firstMove ? ARMInstrType::MOVZ : ARMInstrType::MOVK;
        auto movInst = std::make_unique<ARMInstruction>(instrType);
        movInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        movInst->addOperand(ARMOperand::createImmediate(top16));
        movInst->addOperand(ARMOperand::createImmediate(48)); // lsl #48
        instructions.push_back(std::move(movInst));
        firstMove = false;
    }

    // 如果是负数，需要取反
    if (isNegative) {
        auto negInst = std::make_unique<ARMInstruction>(ARMInstrType::NEG);
        negInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        negInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::ADDR));
        instructions.push_back(std::move(negInst));
    }

    return instructions;
}

void ARMModule::ReplaceAllocas(ARMFunction* func)
{
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
        for (auto inst = bb->getInstructions().begin(); inst != bb->getInstructions().end();inst++)
        {
            ARMInstruction* armInst=inst->get();
            auto insertInst = std::make_unique<ARMInstruction>(armInst->getType());
            if(!(armInst->getType()== Target::ARM::ARMInstrType::ADD||armInst->getType()== Target::ARM::ARMInstrType::MOV||armInst->getType()== Target::ARM::ARMInstrType::SUB))
            {
                // 特殊处理STR指令：第一个操作数（源寄存器）不应该被替换为内存操作数
                if (armInst->getType() == Target::ARM::ARMInstrType::STR) {
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        if (i == 0) {
                            // STR指令的第一个操作数是源寄存器，如果是alloca寄存器，需要先加载到临时寄存器
                            // 检查是否是alloca寄存器（虚拟寄存器且在allocas集合中）
                            if (op.isRegister() && op.getValue() >= 100 &&
                                func->allocas.find(op.getValue()) != func->allocas.end()) {
                                int offset = getVarOffset(func, op.getValue());
                                if (offset == -1 || offset == -2 || offset == -3) {  // 只有特定的错误值才认为是失败
                                    Utils::Debug::error("ReplaceAllocas: STR指令源操作数获取偏移量失败，寄存器 " +
                                                       std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                                    // 跳过这个操作数的处理，保持原样
                                } else {
                                    // 创建LDR指令先加载alloca变量到临时寄存器
                                    int tempReg = func->createTempVirtualRegister();
                                    auto ldrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                                    ldrInst->addOperand(ARMOperand::createRegister(tempReg, false, op.getRegType()));
                                    ldrInst->addOperand(ARMOperand::createMemory(29, offset));
                                    newInstructions.push_back(std::move(ldrInst));
                                    // 使用临时寄存器作为STR的源操作数
                                    op = ARMOperand::createRegister(tempReg, false, op.getRegType());
                                }
                            }
                        } else {
                            // 其他操作数正常处理
                            if (op.isRegister() && op.getValue() >= 100 &&
                                func->allocas.find(op.getValue()) != func->allocas.end()) {
                                int offset = getVarOffset(func, op.getValue());
                                if (offset == -1 || offset == -2 || offset == -3) {
                                    Utils::Debug::error("ReplaceAllocas: 寄存器操作数获取偏移量失败，寄存器 " +
                                                       std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                                    // 保持原操作数不变
                                } else {
                                    ARMOperand newOp = ARMOperand::createMemory(29, offset);
                                    op = newOp;
                                }
                            }
                            else if(op.isMemory() && op.getValue() >= 100 &&
                                    func->allocas.find(op.getValue()) != func->allocas.end())
                            {
                                int offset = getVarOffset(func, op.getValue());
                                if (offset == -1 || offset == -2 || offset == -3) {
                                    Utils::Debug::error("ReplaceAllocas: 内存操作数获取偏移量失败，寄存器 " +
                                                       std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                                    // 保持原操作数不变
                                } else {
                                    ARMOperand newOp = ARMOperand::createMemory(29, offset);
                                    op = newOp;
                                }
                            }
                        }
                        insertInst->addOperand(op);
                    }
                } else {
                    // 非STR指令的原有逻辑
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        if (op.isRegister() && op.getValue() >= 100 &&
                            func->allocas.find(op.getValue()) != func->allocas.end()) {
                            int offset = getVarOffset(func, op.getValue());
                            if (offset == -1 || offset == -2 || offset == -3) {
                                Utils::Debug::error("ReplaceAllocas: 非STR指令寄存器操作数获取偏移量失败，寄存器 " +
                                                   std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                                // 保持原操作数不变
                            } else {
                                ARMOperand newOp = ARMOperand::createMemory(29, offset);
                                op = newOp;
                            }
                        }
                        else if(op.isMemory() && op.getValue() >= 100 &&
                                func->allocas.find(op.getValue()) != func->allocas.end())
                        {
                            int offset = getVarOffset(func, op.getValue());
                            if (offset == -1 || offset == -2 || offset == -3) {
                                Utils::Debug::error("ReplaceAllocas: 非STR指令内存操作数获取偏移量失败，寄存器 " +
                                                   std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                                // 保持原操作数不变
                            } else {
                                ARMOperand newOp = ARMOperand::createMemory(29, offset);
                                op = newOp;
                            }
                        }
                        insertInst->addOperand(op);
                    }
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
                    long offset=getVarOffset(func,op1_org.getValue());
                    if (offset == -1 || offset == -2 || offset == -3) {
                        Utils::Debug::error("ReplaceAllocas: ADD指令获取偏移量失败，寄存器 " +
                                           std::to_string(op1_org.getValue()) + " 偏移量 " + std::to_string(offset));
                        // 使用默认处理，不进行alloca替换
                        for(int i=0;i<armInst->getNumOperands();++i)
                        {
                            auto op=armInst->getOperand(i);
                            insertInst->addOperand(op);
                        }
                        insertInst->setCondition(armInst->getCondition());
                        newInstructions.push_back(std::move(insertInst));
                        continue;
                    }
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
                        long imm=offset*-1;
                        if(imm>=0&&imm<0x0FFF)
                        {
                            auto immOprd=ARMOperand::createImmediate(imm);
                            insertAddInst->addOperand(tempReg);
                            insertAddInst->addOperand(x29Reg);
                            insertAddInst->addOperand(immOprd);
                        }
                        else if(imm>0&&imm<0x0FFFF)
                        {
                            auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                            auto immOprd=ARMOperand::createImmediate(imm);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertMovInst->addOperand(tempReg2);
                            insertMovInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertMovInst));
                            insertAddInst->addOperand(tempReg);
                            insertAddInst->addOperand(x29Reg);
                            insertAddInst->addOperand(tempReg2);
                        }
                        else
                        {
                            auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                            auto immOprd=ARMOperand::createLargeImmediate(imm);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertLdrInst->addOperand(tempReg2);
                            insertLdrInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertLdrInst));
                            insertAddInst->addOperand(tempReg);
                            insertAddInst->addOperand(x29Reg);
                            insertAddInst->addOperand(tempReg2);
                        }
                        newInstructions.push_back(std::move(insertAddInst));
                        insertInst->addOperand(op0);
                        insertInst->addOperand(tempReg);
                        insertInst->addOperand(op2);
                        newInstructions.push_back(std::move(insertInst));
                    }
                }
            }
            else if(armInst->getType()== Target::ARM::ARMInstrType::SUB)
            {
                // 处理SUB指令：检查是否有alloca寄存器需要替换
                int haveAllocas=-1;
                for(int i=0;i<armInst->getNumOperands();++i)
                {
                    auto op=armInst->getOperand(i);
                    if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                        haveAllocas=i;
                        break;
                    }
                }
                if(haveAllocas<0)
                {
                    // 没有alloca寄存器，正常处理
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        insertInst->addOperand(op);
                    }
                    insertInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(insertInst));
                }
                else if(haveAllocas==2)
                {
                    // 第三个操作数是alloca寄存器：dst = x29 - alloca_reg
                    auto op0=armInst->getOperand(0);
                    auto op1=armInst->getOperand(1);
                    auto op2_org=armInst->getOperand(2);

                    long offset=getVarOffset(func,op2_org.getValue());
                    if (offset == -1 || offset == -2 || offset == -3) {
                        Utils::Debug::error("ReplaceAllocas: SUB指令获取偏移量失败，寄存器 " +
                                           std::to_string(op2_org.getValue()) + " 偏移量 " + std::to_string(offset));
                        // 使用默认处理，不进行alloca替换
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
                        // 生成正确的SUB指令：dst = x29 - abs(offset)
                        long absOffset = abs(offset);
                        if (absOffset <= 4095) {
                            // 小偏移量，直接使用SUB指令
                            auto op2_new=ARMOperand::createImmediate(absOffset);
                            insertInst->addOperand(op0);
                            insertInst->addOperand(op1); // x29
                            insertInst->addOperand(op2_new);
                            newInstructions.push_back(std::move(insertInst));
                        } else {
                            // 大偏移量，需要使用临时寄存器
                            int tempReg = func->createTempVirtualRegister();
                            auto tempRegOp = ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR);

                            // 先加载大立即数到临时寄存器
                            if (absOffset < 0x10000) {
                                // 可以用一条MOVZ指令加载
                                auto movzInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOVZ);
                                movzInst->addOperand(tempRegOp);
                                movzInst->addOperand(ARMOperand::createImmediate(absOffset));
                                newInstructions.push_back(std::move(movzInst));
                            } else {
                                // 需要MOVZ和MOVK组合
                                uint32_t value = static_cast<uint32_t>(absOffset);
                                uint16_t low = value & 0xFFFF;
                                uint16_t high = (value >> 16) & 0xFFFF;

                                auto movzInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOVZ);
                                movzInst->addOperand(tempRegOp);
                                movzInst->addOperand(ARMOperand::createImmediate(low));
                                newInstructions.push_back(std::move(movzInst));

                                if (high != 0) {
                                    auto movkInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOVK);
                                    movkInst->addOperand(tempRegOp);
                                    movkInst->addOperand(ARMOperand::createImmediate(high));
                                    movkInst->addOperand(ARMOperand::createImmediate(16)); // shift amount
                                    newInstructions.push_back(std::move(movkInst));
                                }
                            }

                            // 然后使用SUB指令：dst = x29 - tempReg
                            insertInst->addOperand(op0);
                            insertInst->addOperand(op1); // x29
                            insertInst->addOperand(tempRegOp);
                            newInstructions.push_back(std::move(insertInst));
                        }
                    }
                }
                else
                {
                    // 其他位置的alloca寄存器，使用默认处理
                    for(int i=0;i<armInst->getNumOperands();++i)
                    {
                        auto op=armInst->getOperand(i);
                        insertInst->addOperand(op);
                    }
                    insertInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(insertInst));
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
                    if (offset == -1 || offset == -2 || offset == -3) {
                        Utils::Debug::error("ReplaceAllocas: MOV指令获取偏移量失败，寄存器 " +
                                           std::to_string(op1_org.getValue()) + " 偏移量 " + std::to_string(offset));
                        // 使用默认处理，不进行alloca替换
                        for(int i=0;i<armInst->getNumOperands();++i)
                        {
                            auto op=armInst->getOperand(i);
                            insertInst->addOperand(op);
                        }
                        insertInst->setCondition(armInst->getCondition());
                        newInstructions.push_back(std::move(insertInst));
                        continue;
                    }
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
                        long imm=offset*(-1);
                        if(imm>=0&&imm<0x0FFF)
                        {
                            auto immOprd=ARMOperand::createImmediate(imm);
                            insertInst->addOperand(op0);
                            insertInst->addOperand(x29Reg);
                            insertInst->addOperand(immOprd);
                        }
                        else if(imm>0&&imm<0x0FFFF)
                        {
                            auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                            auto immOprd=ARMOperand::createImmediate(imm);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertMovInst->addOperand(tempReg2);
                            insertMovInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertMovInst));
                            insertInst->addOperand(op0);
                            insertInst->addOperand(x29Reg);
                            insertInst->addOperand(tempReg2);
                        }
                        else
                        {
                            auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                            auto immOprd=ARMOperand::createLargeImmediate(imm);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertLdrInst->addOperand(tempReg2);
                            insertLdrInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertLdrInst));
                            insertInst->addOperand(op0);
                            insertInst->addOperand(x29Reg);
                            insertInst->addOperand(tempReg2);
                        }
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

    // *** 修复：需要计算实际需要的栈空间，包括寄存器溢出空间 ***
    // 在calculateLocalVarLayout中，变量偏移量是 -(stackSize + 96)
    // 最大的偏移量决定了我们需要分配的栈空间大小
    int maxOffsetMagnitude = 0;
    int additionalSpaceForPrologue = 96;

    // 找到最大的偏移量（绝对值）
    if (varAllocations.find(func) != varAllocations.end()) {
        for (const auto& [vreg, allocation] : varAllocations[func]) {
            int offsetMagnitude = abs(allocation.offset);
            if (offsetMagnitude > maxOffsetMagnitude) {
                maxOffsetMagnitude = offsetMagnitude;
            }
            Utils::Debug::verbose("栈布局检查: 变量v" + std::to_string(vreg) +
                                " 偏移量: " + std::to_string(allocation.offset) +
                                " 大小: " + std::to_string(allocation.size));
        }
    }

    // 找到最大偏移量对应的变量大小
    int maxOffsetVarSize = 0;
    if (varAllocations.find(func) != varAllocations.end()) {
        for (const auto& [vreg, allocation] : varAllocations[func]) {
            if (abs(allocation.offset) == maxOffsetMagnitude) {
                maxOffsetVarSize = allocation.size;
                break;
            }
        }
    }

    // 基础栈空间需求 = 最大偏移量 + 该变量的大小
    int baseStackSize = maxOffsetMagnitude + maxOffsetVarSize;

    // *** 关键修复：为寄存器溢出和caller-saved寄存器保护预留额外空间 ***
    // 根据ARM64 ABI和实际观察，复杂函数可能需要：
    // 1. 寄存器溢出空间：最多可能溢出所有临时寄存器，预留512字节
    // 2. Caller-saved寄存器保护：最多14个寄存器 * 8字节 = 112字节
    // 3. 函数调用参数传递：额外64字节缓冲
    // 4. 栈对齐要求：确保16字节对齐
    int spillReserve = 512;  // 寄存器溢出预留空间
    int callerSavedReserve = 112;  // Caller-saved寄存器保护空间
    int callBufferReserve = 64;   // 函数调用缓冲空间
    int totalReserve = spillReserve + callerSavedReserve + callBufferReserve;

    // 计算总栈空间需求
    int requiredStackSize = baseStackSize + totalReserve;

    // 确保16字节对齐
    requiredStackSize = (requiredStackSize + 15) & ~15;

    Utils::Debug::info("栈布局: 函数 " + func->getName() + " 详细计算:");
    Utils::Debug::info("  - 原始变量空间: " + std::to_string(func->currentStackSize) + " 字节");
    Utils::Debug::info("  - 最大偏移量: " + std::to_string(maxOffsetMagnitude) + " 字节");
    Utils::Debug::info("  - 最大偏移量变量大小: " + std::to_string(maxOffsetVarSize) + " 字节");
    Utils::Debug::info("  - 基础栈空间: " + std::to_string(baseStackSize) + " 字节");
    Utils::Debug::info("  - 寄存器溢出预留: " + std::to_string(spillReserve) + " 字节");
    Utils::Debug::info("  - Caller-saved预留: " + std::to_string(callerSavedReserve) + " 字节");
    Utils::Debug::info("  - 函数调用缓冲: " + std::to_string(callBufferReserve) + " 字节");
    Utils::Debug::info("  - 最终栈空间: " + std::to_string(requiredStackSize) + " 字节");

    stackSize = requiredStackSize;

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
        Utils::Debug::error("getVarOffset: func为空指针");
        return -1;
    }
    if(varAllocations.find(func) == varAllocations.end())
    {
        Utils::Debug::error("getVarOffset: 函数 " + func->getName() + " 没有变量分配信息");
        return -2;
    }

    // 使用引用而不是拷贝来访问varAllocations
    auto& allocas = varAllocations[func];

    // 检查regNum是否存在于allocas中
    if (allocas.find(regNum) == allocas.end()) {
        Utils::Debug::error("getVarOffset: 寄存器 " + std::to_string(regNum) +
                           " 在函数 " + func->getName() + " 中没有分配信息");
        return -3;
    }

    int off = allocas[regNum].offset;
    Utils::Debug::verbose("getVarOffset: 函数 " + func->getName() +
                         " 寄存器 " + std::to_string(regNum) +
                         " 偏移量 " + std::to_string(off));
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

                        // 检查偏移量是否超出ARM64立即数范围
                        auto memOp = positions[*reg];
                        int offset = memOp.getOffset();
                        if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            int baseReg = memOp.getValue();
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, baseReg, #offset
                            if (offset >= -4095 && offset <= 4095) {
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(offset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto loadSeq = loadLargeImmediate(offset, TEMP_BASE_REG);
                                for (auto& inst : loadSeq) {
                                    newInstructions.push_back(std::move(inst));
                                }
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            memOp = ARMOperand::createMemory(TEMP_BASE_REG, 0);

                            Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(offset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        }

                        ldrInst->addOperand(memOp);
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
                            // 跳过r0寄存器，因为它包含函数返回值
                            if (i == 0) {
                                continue;
                            }
                            // 修正：这里应该是LDR指令，不是STR
                            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                            ldrInst->addOperand(ARMOperand::createRegister(i));

                            // 检查偏移量是否超出ARM64立即数范围
                            auto memOp = positions[Register(i)];
                            int offset = memOp.getOffset();
                            if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                int baseReg = memOp.getValue();
                                int tempReg = func->createTempVirtualRegister();

                                // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                                if (offset >= -4095 && offset <= 4095) {
                                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createImmediate(offset));
                                    newInstructions.push_back(std::move(addInst));
                                } else {
                                    auto loadSeq = loadLargeImmediate(offset, tempReg);
                                    for (auto& inst : loadSeq) {
                                        newInstructions.push_back(std::move(inst));
                                    }
                                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                memOp = ARMOperand::createMemory(tempReg, 0);

                                Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(offset) +
                                                 " 超出范围，分解为基址计算+零偏移访问");
                            }

                            ldrInst->addOperand(memOp);
                            newInstructions.push_back(std::move(ldrInst));
                        }
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        addInst->addOperand(ARMOperand::createRegister(31,true));
                        if(additionalStackSize>=0&&additionalStackSize<=0x0FFF)
                        {
                            auto oprd3=ARMOperand::createImmediate(additionalStackSize);
                            addInst->addOperand(oprd3);
                        }
                        else if(additionalStackSize>0&&additionalStackSize<=0x0FFFF)
                        {
                            auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                            auto immOprd=ARMOperand::createImmediate(additionalStackSize);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertMovInst->addOperand(tempReg2);
                            insertMovInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertMovInst));
                            addInst->addOperand(tempReg2);
                        }
                        else
                        {
                            auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                            auto immOprd=ARMOperand::createLargeImmediate(additionalStackSize);
                            int tempRegNum2= func->createTempVirtualRegister();
                            auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                            insertLdrInst->addOperand(tempReg2);
                            insertLdrInst->addOperand(immOprd);
                            newInstructions.push_back(std::move(insertLdrInst));
                            addInst->addOperand(tempReg2);
                        }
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
                    if(additionalStackSize>=0&&additionalStackSize<=0x0FFF)
                    {
                        auto oprd3=ARMOperand::createImmediate(additionalStackSize);
                        subInst->addOperand(oprd3);
                    }
                    else if(additionalStackSize>0&&additionalStackSize<=0x0FFFF)
                    {
                        auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                        auto immOprd=ARMOperand::createImmediate(additionalStackSize);
                        int tempRegNum2= func->createTempVirtualRegister();
                        auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                        insertMovInst->addOperand(tempReg2);
                        insertMovInst->addOperand(immOprd);
                        newInstructions.push_back(std::move(insertMovInst));
                        subInst->addOperand(tempReg2);
                    }
                    else
                    {
                        auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                        auto immOprd=ARMOperand::createLargeImmediate(additionalStackSize);
                        int tempRegNum2= func->createTempVirtualRegister();
                        auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                        insertLdrInst->addOperand(tempReg2);
                        insertLdrInst->addOperand(immOprd);
                        newInstructions.push_back(std::move(insertLdrInst));
                        subInst->addOperand(tempReg2);
                    }
                    newInstructions.push_back(std::move(subInst));
                    for(int i=0;i<8&&i<func->argsNum;++i)
                    {
                        // 跳过r0寄存器，因为它将被用作函数参数或返回值
                        if (i == 0) {
                            continue;
                        }
                        auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                        strInst->addOperand(ARMOperand::createRegister(i));

                        // 检查偏移量是否超出ARM64立即数范围
                        auto memOp = positions[Register(i)];
                        int offset = memOp.getOffset();
                        if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            int baseReg = memOp.getValue();
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, baseReg, #offset
                            if (offset >= -4095 && offset <= 4095) {
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(offset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto loadSeq = loadLargeImmediate(offset, TEMP_BASE_REG);
                                for (auto& inst : loadSeq) {
                                    newInstructions.push_back(std::move(inst));
                                }
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            memOp = ARMOperand::createMemory(TEMP_BASE_REG, 0);

                            Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(offset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        }

                        strInst->addOperand(memOp);
                        newInstructions.push_back(std::move(strInst));
                    }
                    for(auto reg=func->usedCallersaved.begin();reg!=func->usedCallersaved.end();++reg)
                    {
                        auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                        strInst->addOperand(ARMOperand::createRegister(int(*reg)));

                        // 检查偏移量是否超出ARM64立即数范围
                        auto memOp = positions[*reg];
                        int offset = memOp.getOffset();
                        if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            int baseReg = memOp.getValue();
                            int tempReg = func->createTempVirtualRegister();

                            // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                            if (offset >= -4095 && offset <= 4095) {
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(offset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto loadSeq = loadLargeImmediate(offset, tempReg);
                                for (auto& inst : loadSeq) {
                                    newInstructions.push_back(std::move(inst));
                                }
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            memOp = ARMOperand::createMemory(tempReg, 0);

                            Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(offset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        }

                        strInst->addOperand(memOp);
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
            bool hasLargeOffset = false;

            for(int i=0;i<armInst->getNumOperands();++i)
            {
                auto op=armInst->getOperand(i);
                if (op.isRegister()&&op.getValue() >= 100&&op.isAlloca()) {
                    int offset=getVarOffset(func,op.getValue());
                    if (offset == -1 || offset == -2 || offset == -3) {
                        Utils::Debug::error("addCallerSaved_and_adjustLocalVariable: 获取偏移量失败，寄存器 " +
                                           std::to_string(op.getValue()) + " 偏移量 " + std::to_string(offset));
                        // 保持原操作数不变
                        insertInst->addOperand(op);
                        continue;
                    }

                    // 检查偏移量是否超出ARM64立即数范围
                    if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        hasLargeOffset = true;
                        int tempReg = func->createTempVirtualRegister();

                        // 检查偏移量是否超出ADD指令的立即数范围
                        if (offset >= -4095 && offset <= 4095) {
                            // 偏移量在ADD指令范围内，直接使用ADD
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createImmediate(offset));
                            newInstructions.push_back(std::move(addInst));
                        } else {
                            // 偏移量超出ADD指令范围，需要先加载到寄存器
                            // 1. 使用MOVZ/MOVK序列加载大立即数到临时寄存器
                            auto loadSeq = loadLargeImmediate(offset, tempReg);
                            for (auto& inst : loadSeq) {
                                newInstructions.push_back(std::move(inst));
                            }

                            // 2. ADD tempReg, x29, tempReg
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 3. 使用新的基址寄存器，偏移量为0
                        ARMOperand newOp = ARMOperand::createMemory(tempReg, 0);
                        op = newOp;

                        Utils::Debug::info("[大偏移量处理] Alloca偏移量 " + std::to_string(offset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    } else {
                        ARMOperand newOp=ARMOperand::createMemory(29,offset);
                        op=newOp;
                    }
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
                    // 跳过r0寄存器，因为它包含函数返回值
                    if (int(*reg) == 0) {
                        continue;
                    }
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(int(*reg)));

                    // 检查偏移量是否超出ARM64立即数范围
                    auto memOp = positions[*reg];
                    int offset = memOp.getOffset();
                    if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        int baseReg = memOp.getValue();
                        int tempReg = func->createTempVirtualRegister();

                        // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                        if (offset >= -4095 && offset <= 4095) {
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createImmediate(offset));
                            newInstructions.push_back(std::move(addInst));
                        } else {
                            auto loadSeq = loadLargeImmediate(offset, tempReg);
                            for (auto& inst : loadSeq) {
                                newInstructions.push_back(std::move(inst));
                            }
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        memOp = ARMOperand::createMemory(tempReg, 0);

                        Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(offset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    }

                    ldrInst->addOperand(memOp);
                    newInstructions.push_back(std::move(ldrInst));
                }
            }
            for(int i=((func->argsNum>=8?8:func->argsNum)-1);i>=0;--i)
            {
                // 跳过r0寄存器，因为它包含函数返回值
                if (i == 0) {
                    continue;
                }
                // 修正：这里应该是LDR指令，不是STR
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                ldrInst->addOperand(ARMOperand::createRegister(i));

                // 检查偏移量是否超出ARM64立即数范围
                auto memOp = positions[Register(i)];
                int offset = memOp.getOffset();
                if (offset < -256 || offset > 252 || (offset % 4 != 0)) {
                    // 偏移量超出范围，需要分解为基址+偏移量
                    int baseReg = memOp.getValue();
                    int tempReg = func->createTempVirtualRegister();

                    // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                    if (offset >= -4095 && offset <= 4095) {
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                        addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                        addInst->addOperand(ARMOperand::createImmediate(offset));
                        newInstructions.push_back(std::move(addInst));
                    } else {
                        auto loadSeq = loadLargeImmediate(offset, tempReg);
                        for (auto& inst : loadSeq) {
                            newInstructions.push_back(std::move(inst));
                        }
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                        addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                        addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                        newInstructions.push_back(std::move(addInst));
                    }

                    // 2. 使用新的基址寄存器，偏移量为0
                    memOp = ARMOperand::createMemory(tempReg, 0);

                    Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(offset) +
                                     " 超出范围，分解为基址计算+零偏移访问");
                }

                ldrInst->addOperand(memOp);
                newInstructions.push_back(std::move(ldrInst));
            }
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            addInst->addOperand(ARMOperand::createRegister(31,true));
            addInst->addOperand(ARMOperand::createRegister(31,true));
            if(additionalStackSize>=0&&additionalStackSize<=0x0FFF)
            {
                auto oprd3=ARMOperand::createImmediate(additionalStackSize);
                addInst->addOperand(oprd3);
            }
            else if(additionalStackSize>0&&additionalStackSize<=0x0FFFF)
            {
                auto insertMovInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::MOV);
                auto immOprd=ARMOperand::createImmediate(additionalStackSize);
                int tempRegNum2= func->createTempVirtualRegister();
                auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                insertMovInst->addOperand(tempReg2);
                insertMovInst->addOperand(immOprd);
                newInstructions.push_back(std::move(insertMovInst));
                addInst->addOperand(tempReg2);
            }
            else
            {
                auto insertLdrInst = std::make_unique<ARMInstruction>(Target::ARM::ARMInstrType::LDR);
                auto immOprd=ARMOperand::createLargeImmediate(additionalStackSize);
                int tempRegNum2= func->createTempVirtualRegister();
                auto tempReg2=ARMOperand::createRegister(tempRegNum2, false, ARMRegType::ADDR);
                insertLdrInst->addOperand(tempReg2);
                insertLdrInst->addOperand(immOprd);
                newInstructions.push_back(std::move(insertLdrInst));
                addInst->addOperand(tempReg2);
            }
            newInstructions.push_back(std::move(addInst));
            ready_to_end=0;
        }
        bb->instructions.swap(newInstructions);
    }
}

// 修正栈参数偏移量
void ARMModule::fixStackParameterOffsets(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::info("修正函数 " + func->getName() + " 的栈参数偏移量");

    // 计算实际的栈帧大小（与ARMAsmPrinter::printARMFunctionPrologue保持一致）
    const auto& usedCalleeSaved = func->usedCalleesaved;
    int calleeSavedCount = usedCalleeSaved.size();
    int calleeSavedSpace = ((calleeSavedCount + 1) / 2) * 16; // 每对寄存器16字节，向上取整
    int callerSavedProtectionSpace = 0; // 不再为caller-saved寄存器分配额外的保护空间
    int totalStackSize = 16 + calleeSavedSpace + callerSavedProtectionSpace;

    Utils::Debug::info("函数 " + func->getName() + " 实际栈帧大小: " + std::to_string(totalStackSize) +
                      " 字节 (callee-saved寄存器: " + std::to_string(calleeSavedCount) + " 个)");

    // 遍历所有基本块和指令，查找栈参数访问
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (!inst) continue;

            // 检查指令的所有操作数
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                auto& operand = inst->getOperand(i);

                // 检查是否为栈参数内存操作数
                if (operand.isMemory() && operand.getValue() == 29) { // 基址寄存器为x29
                    int offset = operand.getOffset();

                    // 检查是否为特殊标记的栈参数偏移量
                    if (offset >= 1000 && offset < 1100) {
                        int paramIndex = offset - 1000;

                        // 计算正确的偏移量
                        int correctOffset = totalStackSize + 8 * (paramIndex - 8);

                        Utils::Debug::info("[栈参数修正] 参数索引 " + std::to_string(paramIndex) +
                                         " 偏移量: " + std::to_string(offset) +
                                         " -> " + std::to_string(correctOffset));

                        // 创建新的内存操作数
                        auto newOperand = ARMOperand::createMemory(29, correctOffset);
                        if (operand.isAlloca()) {
                            newOperand.setAlloca(true);
                        }

                        // 替换操作数
                        inst->getOperand(i) = newOperand;
                    }
                }
            }
        }
    }
}

} // namespace ARM
} // namespace Target