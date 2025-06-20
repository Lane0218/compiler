/**
 * @file ARMInstrSelect.cpp
 * @brief ARM指令选择模块实现
 * 
 * 本文件实现了ARMInstrSelect.h中定义的ARM指令选择器。
 * 它是后端代码生成的核心部分，负责将平台无关的MIR指令转换为ARM特定的指令序列。
 * 
 * 主要功能包括：
 * - 从MIR模块到ARM模块的转换
 * - 从MIR函数到ARM函数的映射
 * - 将MIR基本块转换为ARM基本块
 * - 根据指令类别（算术、内存、控制流、浮点）进行指令选择
 * - 处理特殊情况如大立即数装载
 * 
 * 该实现使编译器能够生成针对ARM架构优化的指令序列。
 */
#include "target/arm/ARMInstrSelect.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "utils/Debug.h"
#include <cassert>
#include <algorithm>

namespace Target {
namespace ARM {

ARMInstrSelect::ARMInstrSelect() {
    // 初始化指令选择器
}

std::unique_ptr<ARMModule> ARMInstrSelect::select(const MIR::MachineModule* module) {
    Utils::Debug::info("开始对模块进行ARM指令选择");
    
    // 创建ARM模块
    auto armModule = std::make_unique<ARMModule>(module->getName());
    
    // 清空映射表
    functionMap.clear();
    basicBlockMap.clear();
    
    // 处理全局变量
    for (const auto& globalVar : module->getGlobalVariables()) {
        auto armGlobalVar = std::make_unique<ARMGlobalVariable>(
            globalVar->getName(), 
            globalVar->getSize()
        );
        
        armGlobalVar->setConstant(globalVar->getConstant());
        armGlobalVar->setAlignment(globalVar->getAlignment());
        armGlobalVar->setInitialData(globalVar->getInitialData());
        
        armModule->addGlobalVariable(std::move(armGlobalVar));
    }
    
    // 处理函数
    for (const auto& func : module->getFunctions()) {
        auto armFunc = selectFunction(func.get(), armModule.get());
        if (armFunc) {
            armModule->addFunction(std::move(armFunc));
        }
    }
    
    Utils::Debug::info("ARM指令选择完成，模块包含 " + 
                      std::to_string(armModule->getFunctionCount()) + " 个函数");
    
    return armModule;
}

std::unique_ptr<ARMFunction> ARMInstrSelect::selectFunction(
    const MIR::MachineFunction* mirFunc, ARMModule* module) {
    
    Utils::Debug::info("对函数 " + mirFunc->getName() + " 进行ARM指令选择");
    
    // 创建ARM函数
    auto armFunc = std::make_unique<ARMFunction>(mirFunc->getName());
    armFunc->setParent(module);
    armFunc->setExternal(mirFunc->getExternal());
    armFunc->setStackFrameSize(mirFunc->getStackFrameSize());
    
    // 将函数添加到映射表
    functionMap[mirFunc] = armFunc.get();
    
    // 如果是外部函数，不需要进一步处理
    if (mirFunc->getExternal()) {
        Utils::Debug::info("函数 " + mirFunc->getName() + " 是外部函数，跳过处理");
        return armFunc;
    }
    
    // 创建所有基本块，建立映射关系
    for (const auto& mirBB : mirFunc->getBasicBlocks()) {
        auto armBB = std::make_unique<ARMBasicBlock>(mirBB->getName());
        armBB->setParent(armFunc.get());
        // 先保存指针，再添加到函数中
        auto* armBBPtr = armBB.get();
        basicBlockMap[mirBB.get()] = armBBPtr;
        armFunc->addBasicBlock(std::move(armBB));
    }
    
    // 处理每个基本块的指令
    for (const auto& mirBB : mirFunc->getBasicBlocks()) {
        auto armBB = basicBlockMap[mirBB.get()];
        
        // 处理所有指令
        for (const auto& mirInst : mirBB->getInstructions()) {
            auto armInsts = selectInstruction(mirInst.get());
            
            // 将生成的ARM指令添加到ARM基本块
            for (auto& armInst : armInsts) {
                armBB->addInstruction(std::move(armInst));
            }
        }
    }
    
    // 建立控制流图
    for (const auto& mirBB : mirFunc->getBasicBlocks()) {
        auto armBB = basicBlockMap[mirBB.get()];
        
        // 添加后继
        for (auto* succBB : mirBB->getSuccessors()) {
            auto it = basicBlockMap.find(succBB);
            if (it != basicBlockMap.end()) {
                armBB->addSuccessor(it->second);
                it->second->addPredecessor(armBB);
            }
        }
    }
    
    Utils::Debug::info("函数 " + mirFunc->getName() + " ARM指令选择完成，包含 " + 
                      std::to_string(armFunc->getBasicBlockCount()) + " 个基本块");
    
    return armFunc;
}

std::unique_ptr<ARMBasicBlock> ARMInstrSelect::selectBasicBlock(
    const MIR::MachineBasicBlock* mirBB, ARMFunction* function) {
    
    Utils::Debug::info("处理基本块: " + mirBB->getName());
    
    auto armBB = std::make_unique<ARMBasicBlock>(mirBB->getName());
    armBB->setParent(function);
    
    // 将所有指令转换为ARM指令
    for (const auto& mirInst : mirBB->getInstructions()) {
        auto armInsts = selectInstruction(mirInst.get());
        
        // 添加到ARM基本块
        for (auto& armInst : armInsts) {
            armBB->addInstruction(std::move(armInst));
        }
    }
    
    return armBB;
}

ARMOperand ARMInstrSelect::convertOperand(const MIR::MachineOperand& mirOp) {
    switch (mirOp.getType()) {
        case MIR::OperandType::VirtualRegister:
        case MIR::OperandType::PhysicalRegister: {
            int regNum = mirOp.isVirtualRegister() ? mirOp.getVirtualReg() : mirOp.getPhysicalReg();
            return ARMOperand::createRegister(regNum);
        }
        case MIR::OperandType::Immediate:
            return ARMOperand::createImmediate(mirOp.getImmediate());
        case MIR::OperandType::MemoryAddress:
            return ARMOperand::createMemory(0, mirOp.getMemoryOffset()); // 基址寄存器设为0，后续可能需要修改
        case MIR::OperandType::BasicBlockLabel:
        case MIR::OperandType::BasicBlock: {
            if (mirOp.getBasicBlock()) {
                auto it = basicBlockMap.find(mirOp.getBasicBlock());
                if (it != basicBlockMap.end() && it->second) {
                    // 使用ARM基本块的名字作为标签
                    return ARMOperand::createLabel(it->second->getName());
                }
            }
            return ARMOperand::createLabel(".L_unknown");
        }
        case MIR::OperandType::GlobalSymbol:
            return ARMOperand::createSymbol(mirOp.getSymbolName());
        default:
            Utils::Debug::warn("未处理的MIR操作数类型: " + MIR::operandTypeToString(mirOp.getType()));
            return ARMOperand(); // 返回空操作数
    }
}

ARMInstrSelect::InstructionCategory ARMInstrSelect::getInstructionCategory(MIR::MachineOpcode opcode) {
    switch (opcode) {
        case MIR::MachineOpcode::ADD:
        case MIR::MachineOpcode::SUB:
        case MIR::MachineOpcode::MUL:
        case MIR::MachineOpcode::DIV:
        case MIR::MachineOpcode::MOD:
        case MIR::MachineOpcode::CMP:
        case MIR::MachineOpcode::MOVE:
            return InstructionCategory::Arithmetic;

        case MIR::MachineOpcode::LOAD:
        case MIR::MachineOpcode::STORE:
        case MIR::MachineOpcode::ALLOCA:
            return InstructionCategory::Memory;

        case MIR::MachineOpcode::JUMP:
        case MIR::MachineOpcode::BRANCH:
        case MIR::MachineOpcode::CALL:
        case MIR::MachineOpcode::RETURN:
        case MIR::MachineOpcode::BRANCH_COND:
        case MIR::MachineOpcode::BRANCH_EQ:
        case MIR::MachineOpcode::BRANCH_NE:
        case MIR::MachineOpcode::BRANCH_LT:
        case MIR::MachineOpcode::BRANCH_GT:
        case MIR::MachineOpcode::BRANCH_LE:
        case MIR::MachineOpcode::BRANCH_GE:
            return InstructionCategory::ControlFlow;

        case MIR::MachineOpcode::FADD:
        case MIR::MachineOpcode::FSUB:
        case MIR::MachineOpcode::FMUL:
        case MIR::MachineOpcode::FDIV:
        case MIR::MachineOpcode::FCMP:
        case MIR::MachineOpcode::FMOV:
        case MIR::MachineOpcode::FCVT:
        case MIR::MachineOpcode::FCVTZS:
        case MIR::MachineOpcode::FABS:
        case MIR::MachineOpcode::FNEG:
            return InstructionCategory::Float;

        default:
            return InstructionCategory::Other;
    }
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectInstruction(const MIR::MachineInstruction* mirInst) {
    // 根据指令类型选择不同的处理函数
    auto category = getInstructionCategory(mirInst->getOpcode());
    
    switch (category) {
        case InstructionCategory::Arithmetic:
            return selectArithmeticInst(mirInst);
        case InstructionCategory::Memory:
            return selectMemoryInst(mirInst);
        case InstructionCategory::ControlFlow:
            return selectControlFlowInst(mirInst);
        case InstructionCategory::Float:
            return selectFloatInst(mirInst);
        default:
            // 对于未处理的指令类型，创建一条注释指令
            Utils::Debug::warn("未处理的指令类型: " + MIR::opcodeToString(mirInst->getOpcode()));
            std::vector<std::unique_ptr<ARMInstruction>> result;
            auto commentInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            // 添加注释
            result.push_back(std::move(commentInst));
            return result;
    }
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectArithmeticInst(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ADD: {
            // 创建ADD指令
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                addInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                addInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                addInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2或立即数
            }
            
            armInsts.push_back(std::move(addInst));
            break;
        }
        case MIR::MachineOpcode::SUB: {
            // 创建SUB指令
            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                subInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                subInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                subInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2或立即数
            }
            
            armInsts.push_back(std::move(subInst));
            break;
        }
        case MIR::MachineOpcode::MUL: {
            // 创建MUL指令
            auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                mulInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                mulInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                mulInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(mulInst));
            break;
        }
        case MIR::MachineOpcode::DIV: {
            // 创建DIV指令 (SDIV for signed division)
            auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                divInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                divInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                divInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(divInst));
            break;
        }
        case MIR::MachineOpcode::MOD: {
            // ARM没有直接的MOD指令，需要使用SDIV和MUL+SUB实现
            // 计算 dst = src1 % src2 等价于:
            // 1. tmp = src1 / src2 (SDIV)
            // 2. tmp = tmp * src2 (MUL)
            // 3. dst = src1 - tmp (SUB)
            
            if (mirInst->getNumOperands() >= 3) {
                const auto& dst = convertOperand(mirInst->getOperand(0));  // 目标寄存器
                const auto& src1 = convertOperand(mirInst->getOperand(1)); // 被除数
                const auto& src2 = convertOperand(mirInst->getOperand(2)); // 除数
                
                // 步骤1：tmp = src1 / src2
                auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
                divInst->addOperand(dst);  // dst作为临时结果
                divInst->addOperand(src1);
                divInst->addOperand(src2);
                armInsts.push_back(std::move(divInst));
                
                // 步骤2：tmp = tmp * src2
                auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
                mulInst->addOperand(dst);   // dst作为临时结果
                mulInst->addOperand(dst);   // 乘数1 (临时值)
                mulInst->addOperand(src2);  // 乘数2
                armInsts.push_back(std::move(mulInst));
                
                // 步骤3：dst = src1 - tmp
                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subInst->addOperand(dst);   // 结果
                subInst->addOperand(src1);  // 被减数
                subInst->addOperand(dst);   // 减数 (临时值)
                armInsts.push_back(std::move(subInst));
            }
            break;
        }
        case MIR::MachineOpcode::MOVE: {
            // 创建MOV指令
            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                movInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                
                // 检查第二个操作数，如果是立即数，可能需要特殊处理
                const auto& srcOp = mirInst->getOperand(1);
                if (srcOp.isImmediate()) {
                    int64_t imm = srcOp.getImmediate();
                    
                    // 检查立即数是否合法
                    if (isLegalImmediate(imm, 0)) {
                        movInst->addOperand(convertOperand(srcOp));
                        armInsts.push_back(std::move(movInst));
                    } else {
                        // 立即数不合法，需要使用加载序列
                        int dstReg = mirInst->getOperand(0).getVirtualReg();
                        auto loadSeq = loadImmediate(imm, dstReg);
                        
                        for (auto& inst : loadSeq) {
                            armInsts.push_back(std::move(inst));
                        }
                    }
                } else {
                    // 源操作数是寄存器，直接生成MOV指令
                    movInst->addOperand(convertOperand(srcOp));
                    armInsts.push_back(std::move(movInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::CMP: {
            // 生成ARM的CMP指令
            auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);
            if (mirInst->getNumOperands() >= 2) {
                cmpInst->addOperand(convertOperand(mirInst->getOperand(0)));
                cmpInst->addOperand(convertOperand(mirInst->getOperand(1)));
            }
            armInsts.push_back(std::move(cmpInst));
            break;
        }
        default:
            Utils::Debug::warn("未处理的算术指令: " + MIR::opcodeToString(mirInst->getOpcode()));
            // 添加NOP指令作为占位符
            auto nopInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            armInsts.push_back(std::move(nopInst));
    }
    
    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectMemoryInst(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ALLOCA: {
            // ALLOCA指令：在栈上分配内存
            // 在ARM中，这通常通过调整sp（31号寄存器）实现
            if (mirInst->getNumOperands() >= 2) {
                // 目标寄存器（存储分配的内存地址）
                auto dstReg = convertOperand(mirInst->getOperand(0));
                // 分配大小
                auto size = convertOperand(mirInst->getOperand(1));
                
                // 创建SUB指令来调整sp
                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subInst->addOperand(ARMOperand::createStackPointer()); // sp寄存器
                subInst->addOperand(ARMOperand::createStackPointer()); // sp寄存器
                subInst->addOperand(size); // 减去分配的大小
                armInsts.push_back(std::move(subInst));
                
                // 创建MOV指令将sp的值复制到目标寄存器
                // 注意：如果dstReg已经是sp，则不需要MOV指令
                if (!dstReg.isRegister() || dstReg.getValue() != 31 || !dstReg.isStackPointer()) {
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(dstReg);
                    movInst->addOperand(ARMOperand::createStackPointer()); // sp寄存器
                    armInsts.push_back(std::move(movInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::LOAD: {
            // 创建LDR指令
            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                // 目标寄存器
                ldrInst->addOperand(convertOperand(mirInst->getOperand(0)));
                
                // 内存地址操作数
                const auto& srcOp = mirInst->getOperand(1);
                if (srcOp.isMemory()) {
                    ldrInst->addOperand(convertOperand(srcOp));
                } else if (srcOp.isVirtualRegister() || srcOp.isPhysicalRegister()) {
                    // 如果源操作数是寄存器，创建内存操作数
                    auto memOp = ARMOperand::createMemory(srcOp.getVirtualReg(), 0);
                    ldrInst->addOperand(memOp);
                } else {
                    // 如果不是内存操作数，可能需要计算地址
                    Utils::Debug::warn("LOAD指令的源操作数不是内存地址");
                    ldrInst->addOperand(ARMOperand::createMemory(0, 0)); // 使用默认内存操作数
                }
            }
            
            armInsts.push_back(std::move(ldrInst));
            break;
        }
        case MIR::MachineOpcode::STORE: {
            // 创建STR指令
            auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                // 检查源操作数
                const auto& srcOp = mirInst->getOperand(0);
                
                if (srcOp.isImmediate()) {
                    // 源操作数是立即数，需要先加载到寄存器
                    int64_t imm = srcOp.getImmediate();
                    
                    // 分配一个临时寄存器来存储立即数
                    // 由于还没有实现寄存器分配，我们使用一个固定的临时寄存器
                    int tempReg = 16; // 使用x16作为临时寄存器
                    
                    // 生成MOV指令将立即数加载到临时寄存器
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(ARMOperand::createRegister(tempReg));
                    movInst->addOperand(ARMOperand::createImmediate(imm));
                    armInsts.push_back(std::move(movInst));
                    
                    // 生成STR指令，使用临时寄存器作为源
                    strInst->addOperand(ARMOperand::createRegister(tempReg));
                } else {
                    // 源操作数是寄存器，直接使用
                    strInst->addOperand(convertOperand(srcOp));
                }
                
                // 内存地址操作数
                const auto& dstOp = mirInst->getOperand(1);
                if (dstOp.isMemory()) {
                    strInst->addOperand(convertOperand(dstOp));
                } else if (dstOp.isVirtualRegister() || dstOp.isPhysicalRegister()) {
                    // 如果目标操作数是寄存器，创建内存操作数
                    auto memOp = ARMOperand::createMemory(dstOp.getVirtualReg(), 0);
                    strInst->addOperand(memOp);
                } else {
                    // 如果不是内存操作数，可能需要计算地址
                    Utils::Debug::warn("STORE指令的目标操作数不是内存地址");
                    strInst->addOperand(ARMOperand::createMemory(0, 0)); // 使用默认内存操作数
                }
            }
            
            armInsts.push_back(std::move(strInst));
            break;
        }
        default:
            Utils::Debug::warn("未处理的内存指令: " + MIR::opcodeToString(mirInst->getOpcode()));
            // 添加NOP指令作为占位符
            auto nopInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            armInsts.push_back(std::move(nopInst));
    }
    
    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectControlFlowInst(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::BRANCH_COND: {
            // 条件分支指令：需要先比较，然后根据条件跳转
            if (mirInst->getNumOperands() >= 3) {
                // 条件操作数
                auto condition = convertOperand(mirInst->getOperand(0));
                // 真分支目标
                auto trueTarget = convertOperand(mirInst->getOperand(1));
                // 假分支目标
                auto falseTarget = convertOperand(mirInst->getOperand(2));
                
                // 创建条件分支指令（假设条件已经通过CMP设置）
                auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                condBranchInst->addOperand(trueTarget);
                condBranchInst->setCondition(ARMCondition::NE); // 假设非零为真
                armInsts.push_back(std::move(condBranchInst));
                
                // 创建无条件分支到假分支
                auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                uncondBranchInst->addOperand(falseTarget);
                armInsts.push_back(std::move(uncondBranchInst));
            }
            break;
        }
        case MIR::MachineOpcode::BRANCH: {
            // 无条件分支
            auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                bInst->addOperand(convertOperand(mirInst->getOperand(0)));
            }
            
            armInsts.push_back(std::move(bInst));
            break;
        }
        case MIR::MachineOpcode::JUMP: {
            // JUMP与BRANCH在ARM中实现相同，都是使用B指令
            auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                bInst->addOperand(convertOperand(mirInst->getOperand(0)));
            }
            
            armInsts.push_back(std::move(bInst));
            break;
        }
        case MIR::MachineOpcode::CALL: {
            // 函数调用
            auto blInst = std::make_unique<ARMInstruction>(ARMInstrType::BL);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                blInst->addOperand(convertOperand(mirInst->getOperand(0)));
            }
            
            armInsts.push_back(std::move(blInst));
            break;
        }
        case MIR::MachineOpcode::RETURN: {
            // 返回指令
            
            // 首先检查是否有返回值
            if (mirInst->getNumOperands() >= 1) {
                // 处理返回值情况，需要将返回值移动到x0寄存器
                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                
                // x0是ARM架构的整数返回值寄存器
                movInst->addOperand(ARMOperand::createRegister(0)); // x0寄存器
                movInst->addOperand(convertOperand(mirInst->getOperand(0))); // 源操作数（返回值）
                
                armInsts.push_back(std::move(movInst));
            }
            
            // 然后添加ret指令，不携带任何操作数（ARM64中ret不需要参数）
            auto retInst = std::make_unique<ARMInstruction>(ARMInstrType::RET);
            armInsts.push_back(std::move(retInst));
            
            break;
        }
        case MIR::MachineOpcode::CMP: {
            // 比较指令
            auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                cmpInst->addOperand(convertOperand(mirInst->getOperand(0)));
                cmpInst->addOperand(convertOperand(mirInst->getOperand(1)));
            }
            
            armInsts.push_back(std::move(cmpInst));
            break;
        }
        default:
            Utils::Debug::warn("未处理的控制流指令: " + MIR::opcodeToString(mirInst->getOpcode()));
            // 添加NOP指令作为占位符
            auto nopInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            armInsts.push_back(std::move(nopInst));
    }
    
    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectFloatInst(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::FADD: {
            // 浮点加法
            auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                faddInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                faddInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                faddInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(faddInst));
            break;
        }
        case MIR::MachineOpcode::FSUB: {
            // 浮点减法
            auto fsubInst = std::make_unique<ARMInstruction>(ARMInstrType::FSUB);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fsubInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                fsubInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                fsubInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fsubInst));
            break;
        }
        case MIR::MachineOpcode::FMUL: {
            // 浮点乘法
            auto fmulInst = std::make_unique<ARMInstruction>(ARMInstrType::FMUL);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fmulInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                fmulInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                fmulInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fmulInst));
            break;
        }
        case MIR::MachineOpcode::FDIV: {
            // 浮点除法
            auto fdivInst = std::make_unique<ARMInstruction>(ARMInstrType::FDIV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fdivInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                fdivInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器1
                fdivInst->addOperand(convertOperand(mirInst->getOperand(2))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fdivInst));
            break;
        }
        case MIR::MachineOpcode::FCMP: {
            // 浮点比较
            auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fcmpInst->addOperand(convertOperand(mirInst->getOperand(0))); // 源寄存器1
                fcmpInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fcmpInst));
            break;
        }
        case MIR::MachineOpcode::FMOV: {
            // 浮点移动
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fmovInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                fmovInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器或立即数
            }
            
            armInsts.push_back(std::move(fmovInst));
            break;
        }
        case MIR::MachineOpcode::FCVT: {
            // 整数转浮点
            auto vcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVT);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器
            }
            
            armInsts.push_back(std::move(vcvtInst));
            break;
        }
        case MIR::MachineOpcode::FCVTZS: {
            // 浮点转整数
            auto vcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVTZS);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(0))); // 目标寄存器
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(1))); // 源寄存器
            }
            
            armInsts.push_back(std::move(vcvtInst));
            break;
        }
        default:
            Utils::Debug::warn("未处理的浮点指令: " + MIR::opcodeToString(mirInst->getOpcode()));
            // 添加NOP指令作为占位符
            auto nopInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            armInsts.push_back(std::move(nopInst));
    }
    
    return armInsts;
}

bool ARMInstrSelect::isLegalImmediate(int64_t imm, int type) const {
    // 检查立即数是否可以用于ARM指令
    if (type == 0) {
        // 对于整数
        // ARM可以表示的是8位立即数，可以循环右移偶数位
        uint32_t value = static_cast<uint32_t>(imm);
        
        // 检查是否为0-255范围内的数
        if (value <= 0xFF) {
            return true;
        }
        
        // 检查是否为可以通过循环移位得到的8位数
        for (int i = 2; i < 32; i += 2) {
            uint32_t rotated = (value << (32 - i)) | (value >> i);
            if (rotated <= 0xFF) {
                return true;
            }
        }
        
        return false;
    } else {
        // 对于浮点数
        // ARM VFP立即数必须满足特定格式
        // 简单实现：只允许0.0, 1.0, 2.0等少量常用值
        return (imm == 0 || imm == 1 || imm == 2 || imm == 4 || imm == 8);
    }
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::loadImmediate(int64_t imm, int destReg) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    // 将大立即数分解为多条指令加载
    // 例如，使用MOVW/MOVT加载32位立即数
    if (imm >= 0 && imm < 0x10000) {
        // 可以用一条MOVW指令加载
        auto movwInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movwInst->addOperand(ARMOperand::createRegister(destReg));
        movwInst->addOperand(ARMOperand::createImmediate(imm));
        armInsts.push_back(std::move(movwInst));
    } else {
        // 需要MOVW和MOVT组合
        uint32_t value = static_cast<uint32_t>(imm);
        uint16_t low = value & 0xFFFF;
        uint16_t high = (value >> 16) & 0xFFFF;
        
        // 加载低16位
        auto movwInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movwInst->addOperand(ARMOperand::createRegister(destReg));
        movwInst->addOperand(ARMOperand::createImmediate(low));
        armInsts.push_back(std::move(movwInst));
        
        // 加载高16位
        if (high != 0) {
            auto movtInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
            movtInst->addOperand(ARMOperand::createRegister(destReg));
            movtInst->addOperand(ARMOperand::createImmediate(high));
            armInsts.push_back(std::move(movtInst));
        }
    }
    
    return armInsts;
}

} // namespace ARM
} // namespace Target