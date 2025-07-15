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
#include "ARMInstrSelect.h"
#include "ARMInstructionSet.h"
#include "ARMRegisterInfo.h"
#include "Debug.h"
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
    armFunc->argsNum=mirFunc->irArgs.size();
    // 将函数添加到映射表
    functionMap[mirFunc] = armFunc.get();
    
    // 如果是外部函数，不需要进一步处理
    if (mirFunc->getExternal()) {
        Utils::Debug::info("函数 " + mirFunc->getName() + " 是外部函数，跳过处理");
        return armFunc;
    }
    
    // 创建所有基本块，建立映射关系
    for (const auto& mirBB : mirFunc->getBasicBlocks()) {
        auto armBB = std::make_unique<ARMBasicBlock>(mirFunc->getName()+"_"+mirBB->getName());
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
            auto armInsts = selectInstruction(mirInst.get(),armFunc.get());
            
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
        auto armInsts = selectInstruction(mirInst.get(),function);
        
        // 添加到ARM基本块
        for (auto& armInst : armInsts) {
            armBB->addInstruction(std::move(armInst));
        }
    }
    
    return armBB;
}

ARMOperand ARMInstrSelect::convertOperand(const MIR::MachineOperand& mirOp,ARMFunction* func,bool alloca) {
    switch (mirOp.getType()) {
        case MIR::OperandType::VirtualRegister: {
            // 虚拟寄存器编号从100开始，以便与物理寄存器区分
            int regNum = mirOp.getVirtualReg() + 100;
            auto armOpr=ARMOperand::createRegister(regNum);
            if(func)
            {
                if(alloca)
                {
                    func->allocas[regNum]=1;
                    Utils::Debug::debug("record alloca: "+std::to_string(func->allocas[regNum]));
                }
                else
                    if(func->allocas.find(regNum)!=func->allocas.end())
                        armOpr.setAlloca(true);
            }
            return armOpr;
        }
        case MIR::OperandType::PhysicalRegister: {
            // 物理寄存器直接使用其编号（应该小于100）
            int regNum = mirOp.getPhysicalReg();
            //if(regNum<=7 || regNum==32)
                return ARMOperand::createRegister(regNum);
            /*else
            {
                return ARMOperand::createMemory(29,8+8*(func->argsNum-regNum),0);
            }*/
        }
        case MIR::OperandType::Immediate:
            return ARMOperand::createImmediate(mirOp.getImmediate());
        case MIR::OperandType::MemoryAddress: {
            return ARMOperand::createMemory(mirOp.getMemoryBaseReg(), mirOp.getMemoryOffset());
        }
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
            // 全局变量符号，不做特殊处理，留给指令生成阶段处理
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

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectInstruction(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    // 根据指令类型选择不同的处理函数
    auto category = getInstructionCategory(mirInst->getOpcode());
    
    switch (category) {
        case InstructionCategory::Arithmetic:
            return selectArithmeticInst(mirInst,func);
        case InstructionCategory::Memory:
            return selectMemoryInst(mirInst,func);
        case InstructionCategory::ControlFlow:
            return selectControlFlowInst(mirInst,func);
        case InstructionCategory::Float:
            return selectFloatInst(mirInst,func);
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

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectArithmeticInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ADD: {
            // 创建ADD指令
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                auto src1 = convertOperand(mirInst->getOperand(1),func); // 源寄存器1
                auto src2 = convertOperand(mirInst->getOperand(2),func); // 源寄存器2或立即数
                
                // 检查是否为 "dst = 0 + immediate" 形式，可以优化为直接加载立即数
                if (src1.isImmediate() && src1.getValue() == 0 && src2.isImmediate()) {
                    // 直接加载立即数到目标寄存器
                    int64_t imm = src2.getValue();
                    auto loadSeq = loadImmediate(imm, dst.getValue());
                    for (auto& inst : loadSeq) {
                        armInsts.push_back(std::move(inst));
                    }
                    return armInsts;
                }
                
                // 检查是否为 "dst = reg + 0" 形式，可以优化为直接移动寄存器
                if (src2.isImmediate() && src2.getValue() == 0) {
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(dst);
                    movInst->addOperand(src1);
                    armInsts.push_back(std::move(movInst));
                    return armInsts;
                }
                
                // 检查是否为 "dst = immediate + reg" 形式，调整操作数顺序
                if (src1.isImmediate() && !src2.isImmediate()) {
                    // ARM允许将立即数作为第二个操作数，所以交换操作数顺序
                    addInst->addOperand(dst);
                    addInst->addOperand(src2); // 寄存器作为第一个源操作数
                    addInst->addOperand(src1); // 立即数作为第二个源操作数
                } else {
                    // 正常的ADD指令
                    addInst->addOperand(dst);
                    addInst->addOperand(src1);
                    addInst->addOperand(src2);
                }
            }
            
            armInsts.push_back(std::move(addInst));
            break;
        }
        case MIR::MachineOpcode::SUB: {
            // 创建SUB指令
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                const auto& dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                const auto& op1 = mirInst->getOperand(1);
                const auto& op2 = mirInst->getOperand(2);
                
                // 检查是否为 "dst = 0 - immediate" 形式，即负立即数
                if (op1.isImmediate() && op1.getImmediate() == 0 && op2.isImmediate()) {
                    // 对于形如 "dst = -imm" 的情况，使用MOVN指令直接加载负数
                    int64_t imm = op2.getImmediate();
                    
                    // 使用loadImmediate函数处理负数值
                    auto loadSeq = loadImmediate(-imm, dst.getValue());
                    for (auto& inst : loadSeq) {
                        armInsts.push_back(std::move(inst));
                    }
                }
                // 检查是否为 "dst = 0 - reg" 形式，即对寄存器取负
                else if (op1.isImmediate() && op1.getImmediate() == 0 && (op2.isVirtualRegister() || op2.isPhysicalRegister())) {
                    // 对于形如 "dst = -reg" 的情况，直接使用 sub dst, xzr, reg 指令
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(dst);
                    subInst->addOperand(ARMOperand::createZeroRegister());
                    subInst->addOperand(convertOperand(op2,func));
                    armInsts.push_back(std::move(subInst));
                }
                else {
                    // 正常的 SUB 指令
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(dst); // 目标寄存器
                    
                    // 检查第二操作数是否为立即数0，如果是则用xzr
                    if (op1.isImmediate() && op1.getImmediate() == 0) {
                        subInst->addOperand(ARMOperand::createZeroRegister());
                    } else {
                        subInst->addOperand(convertOperand(op1,func));
                    }
                    subInst->addOperand(convertOperand(op2,func)); // 源寄存器2或立即数
                    armInsts.push_back(std::move(subInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::MUL: {
            // 创建MUL指令
            auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                mulInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                mulInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                mulInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(mulInst));
            break;
        }
        case MIR::MachineOpcode::DIV: {
            // 创建DIV指令 (SDIV for signed division)
            auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                divInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                divInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                divInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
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
                const auto& dst = convertOperand(mirInst->getOperand(0),func);  // 目标寄存器
                const auto& src1 = convertOperand(mirInst->getOperand(1),func); // 被除数
                const auto& src2 = convertOperand(mirInst->getOperand(2),func); // 除数
                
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
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                
                // 检查第二个操作数，如果是立即数，可能需要特殊处理
                const auto& srcOp = mirInst->getOperand(1);
                if (srcOp.isImmediate()) {
                    int64_t imm = srcOp.getImmediate();
                    
                    // 检查立即数是否合法
                    if (isLegalImmediate(imm, 0)) {
                        movInst->addOperand(dst);
                        movInst->addOperand(convertOperand(srcOp,func));
                        armInsts.push_back(std::move(movInst));
                    } else {
                        // 立即数不合法，需要使用加载序列
                        // 注意：使用dst中的寄存器值作为目标寄存器
                        auto loadSeq = loadImmediate(imm, dst.getValue());
                        
                        for (auto& inst : loadSeq) {
                            armInsts.push_back(std::move(inst));
                        }
                    }
                } else {
                    // 源操作数是寄存器，直接生成MOV指令
                    movInst->addOperand(dst);
                    movInst->addOperand(convertOperand(srcOp,func));
                    armInsts.push_back(std::move(movInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::CMP: {
            // 生成ARM的CMP指令
            auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);
            if (mirInst->getNumOperands() >= 2) {
                cmpInst->addOperand(convertOperand(mirInst->getOperand(0),func));
                cmpInst->addOperand(convertOperand(mirInst->getOperand(1),func));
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

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectMemoryInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ALLOCA: {
            // ALLOCA指令：在栈上分配内存
            // 在ARM中，不再单独调整SP，而是使用函数序言统一分配栈空间
            if (mirInst->getNumOperands() >= 2) {
                // 目标操作数 - 存储分配内存的地址
                auto dstOp = convertOperand(mirInst->getOperand(0),func,1);
                int VirReg=dstOp.getValue();
                
                // *** 重要修复 - 栈对齐管理 ***
                // 为每个变量使用固定的寄存器，不再依赖传入的目标寄存器
                // 我们使用x19和x20作为变量地址寄存器，不使用x0-x7
                
                // 根据变量的序号决定使用哪个寄存器
                
                // 第二个操作数是分配的大小
                int allocSize = 4; // 默认大小为4字节（int）
                if (mirInst->getNumOperands() >= 2 && mirInst->getOperand(1).isImmediate()) {
                    allocSize = mirInst->getOperand(1).getImmediate();
                }
                
                // *** 重要修复：确保8字节对齐 ***
                // AArch64要求访问64位数据时地址必须8字节对齐
                allocSize = (allocSize + 7) & ~7; // 向上取整到8的倍数
                
                // 为每个变量设置唯一偏移 - 现在由ARMFunction统一管理
                // 这里只记录变量到寄存器的映射
                // 实际的栈偏移将在ARMAsmPrinter中设置
                
                // 1. 设置变量地址基址 = FP + 偏移（将在最终代码生成时确定）
                // 1.1 设置变量基址寄存器，但暂不添加偏移量
                /*
                auto movSP = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                movSP->addOperand(ARMOperand::createRegister(varReg)); // x19/x20
                movSP->addOperand(ARMOperand::createRegister(static_cast<int>(::ARM::Register::FP))); // 使用FP而不是SP
                armInsts.push_back(std::move(movSP));*/
                
                // 现在不添加偏移量，偏移量将在最终的栈布局计算后添加
                // 记录这个ALLOCA指令使用的寄存器和大小，供后续栈布局使用
                MIR::MachineFunction* mirFunc = mirInst->getParent()->getParent();
                ARMFunction* armFunc = functionMap[mirFunc]; 
                ARMModule* module = static_cast<ARMModule*>(armFunc->getParent());
                if (module) {
                    module->recordVarAllocation(armFunc, VirReg, allocSize);
                }
            }
            break;
        }
        case MIR::MachineOpcode::LOAD: {
            // 创建LDR指令
            auto &resultOp = mirInst->getOperand(0);
            auto &srcOp = mirInst->getOperand(1);
            
            // 如果源操作数是全局变量，需要特殊处理
            if (srcOp.isGlobal()) {
                std::vector<std::unique_ptr<ARMInstruction>> instructions;
                
                // 获取全局变量名称
                std::string globalName = srcOp.getGlobalName();
                
                // 1. 使用ADRP获取全局变量页地址到x8寄存器
                auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
                adrpInst->addOperand(ARMOperand::createRegister(8)); // x8作为临时寄存器
                adrpInst->addOperand(ARMOperand::createSymbol(globalName));
                instructions.push_back(std::move(adrpInst));
                
                // 2. 使用ADD获取完整地址
                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addInst->addOperand(ARMOperand::createRegister(8)); // 目标寄存器x8
                addInst->addOperand(ARMOperand::createRegister(8)); // 源寄存器x8
                addInst->addOperand(ARMOperand::createSymbol(":lo12:" + globalName)); // 低12位偏移
                instructions.push_back(std::move(addInst));
                
                // 3. 从计算出的地址加载值
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                ldrInst->addOperand(convertOperand(resultOp, func)); // 目标寄存器
                ldrInst->addOperand(ARMOperand::createMemory(8, 0)); // [x8]
                instructions.push_back(std::move(ldrInst));
                
                return instructions;
            }
            
            // 创建LDR指令
            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                // 目标寄存器
                ldrInst->addOperand(convertOperand(mirInst->getOperand(0),func));
                
                // 处理内存源地址操作数
                const auto& srcOp = mirInst->getOperand(1);
                
                // 修复: 统一处理所有可能的内存基址寄存器
                if (srcOp.isPhysicalRegister()) {
                    int physReg = srcOp.getPhysicalReg();
                    // 如果是x0-x7，我们强制使用变量地址寄存器x19/x20
                    if (physReg >= 0 && physReg <= 7) {
                        int varReg = 19 + (physReg % 2); // x19或x20
                        Utils::Debug::debug("内存加载: 将参数寄存器x" + std::to_string(physReg) + 
                                       " 映射到变量寄存器x" + std::to_string(varReg));
                        ldrInst->addOperand(ARMOperand::createMemory(varReg, 0));
                    } else {
                        // 为其他物理寄存器创建内存操作数
                        ldrInst->addOperand(ARMOperand::createMemory(physReg, 0));
                    }
                } else if (srcOp.isVirtualRegister()) {
                    // 检查虚拟寄存器是否映射到参数寄存器
                    int vReg = srcOp.getVirtualReg();
                    if(func->allocas.find(vReg+100)!=func->allocas.end())
                    {
                        Utils::Debug::debug("L: Alloca!");
                        auto  memOp = convertOperand(srcOp,func);
                        if(!memOp.isAlloca())
                            Utils::Debug::debug("L: not Alloca!");
                        ldrInst->addOperand(memOp);
                    }
                    else
                    {
                        if (vReg >= 0 && vReg <= 7) {
                            // 直接映射到参数寄存器的虚拟寄存器，强制使用x19/x20

                            int varReg = 19 + (vReg % 2);
                            Utils::Debug::debug("内存加载: 将虚拟参数寄存器v" + std::to_string(vReg) + 
                                        " 映射到变量寄存器x" + std::to_string(varReg));
                            ldrInst->addOperand(ARMOperand::createMemory(varReg, 0));
                        } else if (vReg >= 100 && vReg <= 107) {
                            // v100-v107特殊处理，直接映射到x19/x20
                            int varReg = 19 + ((vReg - 100) % 2);
                            Utils::Debug::debug("内存加载: 将虚拟寄存器v" + std::to_string(vReg - 100) + 
                                        " 映射到变量寄存器x" + std::to_string(varReg));
                            ldrInst->addOperand(ARMOperand::createMemory(varReg, 0));
                        } else {
                            // 其他虚拟寄存器
                            auto memOp = ARMOperand::createMemory(vReg, 0);
                            ldrInst->addOperand(memOp);
                        }
                    }
                } else if (srcOp.isMemory()) {
                    // 原始操作数已经是内存类型
                    ldrInst->addOperand(convertOperand(srcOp,func));
                } else if (srcOp.isSymbol()) {
                    // 原始操作数已经是内存类型
                    ldrInst->addOperand(convertOperand(srcOp,func));
                } 
                else {
                    // 未知类型，使用默认的x19作为变量寄存器
                    Utils::Debug::warn("LOAD指令的源操作数类型未知，使用默认变量寄存器x19");
                    ldrInst->addOperand(ARMOperand::createMemory(19, 0));
                }
            }
            
            armInsts.push_back(std::move(ldrInst));
            break;
        }
        case MIR::MachineOpcode::STORE: {
            // 创建STR指令
            auto &valueOp = mirInst->getOperand(0);
            auto &destOp = mirInst->getOperand(1);
            
            // 如果目标操作数是全局变量，需要特殊处理
            if (destOp.isGlobal()) {
                std::vector<std::unique_ptr<ARMInstruction>> instructions;
                
                // 获取全局变量名称
                std::string globalName = destOp.getGlobalName();
                
                // 1. 使用ADRP获取全局变量页地址到x8寄存器
                auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
                adrpInst->addOperand(ARMOperand::createRegister(8)); // x8作为临时寄存器
                adrpInst->addOperand(ARMOperand::createSymbol(globalName));
                instructions.push_back(std::move(adrpInst));
                
                // 2. 使用ADD获取完整地址
                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addInst->addOperand(ARMOperand::createRegister(8)); // 目标寄存器x8
                addInst->addOperand(ARMOperand::createRegister(8)); // 源寄存器x8
                addInst->addOperand(ARMOperand::createSymbol(":lo12:" + globalName)); // 低12位偏移
                instructions.push_back(std::move(addInst));
                
                // 检查源操作数是否为立即数
                if (valueOp.isImmediate()) {
                    // 如果是立即数，先加载到x9寄存器
                    int64_t imm = valueOp.getImmediate();
                    int tempReg = 9; // 使用x9作为临时寄存器
                    
                    // 生成加载立即数到寄存器的指令
                    auto loadImmInsts = loadImmediate(imm, tempReg);
                    instructions.insert(instructions.end(), 
                                      std::make_move_iterator(loadImmInsts.begin()),
                                      std::make_move_iterator(loadImmInsts.end()));
                    
                    // 3. 将临时寄存器的值存储到计算出的地址
                    auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                    strInst->addOperand(ARMOperand::createRegister(tempReg)); // x9寄存器
                    strInst->addOperand(ARMOperand::createMemory(8, 0)); // [x8]
                    instructions.push_back(std::move(strInst));
                } else {
                    // 3. 将值存储到计算出的地址
                    auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                    strInst->addOperand(convertOperand(valueOp, func)); // 源值寄存器
                    strInst->addOperand(ARMOperand::createMemory(8, 0)); // [x8]
                    instructions.push_back(std::move(strInst));
                }
                
                return instructions;
            }
            
            // 创建STR指令
            auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                // 源操作数（要存储的值）
                strInst->addOperand(convertOperand(mirInst->getOperand(0), func));
                
                // 目标内存操作数
                strInst->addOperand(convertOperand(mirInst->getOperand(1), func));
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

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectControlFlowInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::BRANCH_COND: {
            // 条件分支指令：需要先比较，然后根据条件跳转
            if (mirInst->getNumOperands() >= 3) {
                // 条件操作数
                auto condition = mirInst->getOperand(0);
                // 真分支目标
                auto trueTarget = mirInst->getOperand(1);
                // 假分支目标
                auto falseTarget = mirInst->getOperand(2);
                
                // 判断是否是特殊的逻辑分支
                bool isLogicalOrBranch = false;
                bool isLogicalAndBranch = false;
                
                // 检查基本块名称以确定分支类型
                if (falseTarget.getBasicBlock() && trueTarget.getBasicBlock()) {
                    std::string falseName = falseTarget.getBasicBlock()->getName(); 
                    std::string trueName = trueTarget.getBasicBlock()->getName();
                    
                    // 逻辑或(||)节点的右侧分支表示为falseTarget
                    if (falseName.find("lor.rhs") != std::string::npos) {
                        isLogicalOrBranch = true;
                    }
                    // 逻辑与(&&)节点的右侧分支表示为trueTarget
                    else if (trueName.find("land.rhs") != std::string::npos) {
                        isLogicalAndBranch = true;
                    }
                }
                
                // 根据比较类型确定使用什么条件码
                ARMCondition armCond = ARMCondition::EQ; // 默认条件是相等
                
                // 如果条件操作数有额外信息描述比较类型
                if (condition.isImmediate()) {
                    int condType = condition.getImmediate();
                    switch (condType) {
                        case 0: // 等于 - 相等时跳转到真分支
                            armCond = ARMCondition::EQ;
                            break;
                        case 1: // 不等于 - 不等时跳转到真分支
                            armCond = ARMCondition::NE;
                            break;
                        case 2: // 大于 - 大于时跳转到真分支
                            armCond = ARMCondition::GT;
                            break;
                        case 3: // 大于等于 - 大于等于时跳转到真分支
                            armCond = ARMCondition::GE;
                            break;
                        case 4: // 小于 - 小于时跳转到真分支
                            armCond = ARMCondition::LT;
                            break;
                        case 5: // 小于等于 - 小于等于时跳转到真分支
                            armCond = ARMCondition::LE;
                            break;
                        default:
                            armCond = ARMCondition::NE; // 默认非零为真
                            break;
                    }
                } else {
                    // 非立即数条件（如寄存器），使用NE跳转，即非零值跳转
                    armCond = ARMCondition::NE;
                }
                
                // 转换为ARM操作数
                auto armTrueTarget = convertOperand(trueTarget,func);
                auto armFalseTarget = convertOperand(falseTarget,func);
                
                if (isLogicalOrBranch) {
                    // 逻辑或运算符(||)的控制流:
                    // 在MIR中：
                    // - 如果左侧条件为真，跳转到trueTarget (if.then)
                    // - 如果左侧条件为假，跳转到falseTarget (lor.rhs)
                    //
                    // 但在ARM生成时存在问题，MIR中的条件判断方式与我们实际需要的不符
                    // 需要交换条件判断的结果，使其与期望相符
                    //
                    // 在逻辑或(||)的情况下，对于 a==6 || b==11:
                    // - 如果a==6为真，应跳转到if.then
                    // - 如果a==6为假，应跳转到lor.rhs
                    
                    // 交换逻辑或条件的判断方向
                    switch (armCond) {
                        case ARMCondition::EQ: armCond = ARMCondition::NE; break;
                        case ARMCondition::NE: armCond = ARMCondition::EQ; break;
                        case ARMCondition::GT: armCond = ARMCondition::LE; break;
                        case ARMCondition::GE: armCond = ARMCondition::LT; break;
                        case ARMCondition::LT: armCond = ARMCondition::GE; break;
                        case ARMCondition::LE: armCond = ARMCondition::GT; break;
                        default: break;
                    }
                    
                    // 条件判断
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);  // 跳到if.then
                    condBranchInst->setCondition(armCond);
                    armInsts.push_back(std::move(condBranchInst));
                    
                    // 无条件跳转（当条件不满足）
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget); // 跳到lor.rhs
                    armInsts.push_back(std::move(uncondBranchInst));
                } else if (isLogicalAndBranch) {
                    // 逻辑与运算符(&&)的控制流:
                    // 在MIR中：
                    // - 如果左侧条件为真，跳转到trueTarget (land.rhs)
                    // - 如果左侧条件为假，跳转到falseTarget (if.else)
                    //
                    // 对于逻辑与(&&)的情况下，对于 b==10 && a==1:
                    // - 如果b==10为真，应跳转到land.rhs检查a==1
                    // - 如果b==10为假，应跳转到if.else
                    
                    // 交换逻辑与条件的判断方向
                    switch (armCond) {
                        case ARMCondition::EQ: armCond = ARMCondition::NE; break;
                        case ARMCondition::NE: armCond = ARMCondition::EQ; break;
                        case ARMCondition::GT: armCond = ARMCondition::LE; break;
                        case ARMCondition::GE: armCond = ARMCondition::LT; break;
                        case ARMCondition::LT: armCond = ARMCondition::GE; break;
                        case ARMCondition::LE: armCond = ARMCondition::GT; break;
                        default: break;
                    }
                    
                    // 条件判断
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);  // 跳到land.rhs
                    condBranchInst->setCondition(armCond);
                    armInsts.push_back(std::move(condBranchInst));
                    
                    // 无条件跳转（当条件不满足）
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget); // 跳到if.else
                    armInsts.push_back(std::move(uncondBranchInst));
                } else {
                    // 普通条件分支处理
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);  // 条件满足时跳转到真分支
                    condBranchInst->setCondition(armCond);
                    armInsts.push_back(std::move(condBranchInst));
                    
                    // 创建无条件分支到假分支
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget);
                    armInsts.push_back(std::move(uncondBranchInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::BRANCH: {
            // 无条件分支
            auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                bInst->addOperand(convertOperand(mirInst->getOperand(0),func));
            }
            
            armInsts.push_back(std::move(bInst));
            break;
        }
        case MIR::MachineOpcode::JUMP: {
            // JUMP与BRANCH在ARM中实现相同，都是使用B指令
            auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                bInst->addOperand(convertOperand(mirInst->getOperand(0),func));
            }
            
            armInsts.push_back(std::move(bInst));
            break;
        }
        case MIR::MachineOpcode::CALL: {
            // 函数调用
            auto blInst = std::make_unique<ARMInstruction>(ARMInstrType::BL);
            
            // 添加目标操作数
            if (mirInst->getNumOperands() >= 1) {
                blInst->addOperand(convertOperand(mirInst->getOperand(0),func));
            }
            
            armInsts.push_back(std::move(blInst));
            break;
        }
        case MIR::MachineOpcode::RETURN: {
            // 返回指令
            
            // 首先检查是否有返回值
            if (mirInst->getNumOperands() >= 1) {
                // 处理返回值情况，需要将返回值移动到x0寄存器
                auto operand = mirInst->getOperand(0);
                
                // 必须确保返回前将正确的值加载到x0中
                
                // 内存值（变量引用）处理
                if (operand.isMemory()) {
                    // 变量地址可能在x19中（通过我们的ALLOCA处理）
                    // 或者在其他寄存器中
                    
                    // 总是使用x8作为临时寄存器，避免与返回值寄存器x0冲突
                    int tempReg = 8;
                    
                    // 获取内存地址寄存器
                    int baseReg = 19; // 默认变量地址在x19
                    if (operand.isVirtualRegister() || operand.isPhysicalRegister()) {
                        // 如果明确指定了寄存器，则使用它
                        baseReg = operand.isVirtualRegister() ? operand.getVirtualReg() : operand.getPhysicalReg();
                        
                        // 重要修复: 检查是否为参数寄存器，确保一致映射
                        if (baseReg >= 0 && baseReg <= 7) {
                            // 将x0-x7映射到变量寄存器x19/x20
                            baseReg = 19 + (baseReg % 2);
                            Utils::Debug::debug("返回值处理: 将参数寄存器映射到变量寄存器x" + std::to_string(baseReg));
                        } else if (baseReg >= 100 && baseReg <= 107) {
                            // 将虚拟寄存器v100-v107映射到x19/x20
                            baseReg = 19 + ((baseReg - 100) % 2);
                            Utils::Debug::debug("返回值处理: 将虚拟寄存器映射到变量寄存器x" + std::to_string(baseReg));
                        }
                    }
                    
                    // 从内存加载到x8
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(tempReg)); // x8
                    
                    // 直接使用计算好的baseReg，不再需要特殊处理
                    ldrInst->addOperand(ARMOperand::createMemory(baseReg, 0));
                    armInsts.push_back(std::move(ldrInst));
                    
                    // 从x8移动到x0
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(ARMOperand::createRegister(0)); // x0
                    movInst->addOperand(ARMOperand::createRegister(tempReg)); // x8
                    armInsts.push_back(std::move(movInst));
                } else if (operand.isVirtualRegister() || operand.isPhysicalRegister()) {
                    // 如果是寄存器，先复制到临时寄存器再到x0
                    int tempReg = 8;
                    auto movTmp = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movTmp->addOperand(ARMOperand::createRegister(tempReg)); // x8
                    movTmp->addOperand(convertOperand(operand,func));
                    armInsts.push_back(std::move(movTmp));
                    
                    auto movRet = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movRet->addOperand(ARMOperand::createRegister(0)); // x0
                    movRet->addOperand(ARMOperand::createRegister(tempReg)); // x8
                    armInsts.push_back(std::move(movRet));
                } else {
                    // 直接移动立即数或其他非寄存器、非内存值到x0
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(ARMOperand::createRegister(0)); // x0
                    movInst->addOperand(convertOperand(operand,func));
                    armInsts.push_back(std::move(movInst));
                }
            }
            
            // 添加ret指令
            auto retInst = std::make_unique<ARMInstruction>(ARMInstrType::RET);
            armInsts.push_back(std::move(retInst));
            
            break;
        }
        case MIR::MachineOpcode::CMP: {
            // 比较指令
            auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                cmpInst->addOperand(convertOperand(mirInst->getOperand(0),func));
                cmpInst->addOperand(convertOperand(mirInst->getOperand(1),func));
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

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectFloatInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::FADD: {
            // 浮点加法
            auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                faddInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                faddInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                faddInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(faddInst));
            break;
        }
        case MIR::MachineOpcode::FSUB: {
            // 浮点减法
            auto fsubInst = std::make_unique<ARMInstruction>(ARMInstrType::FSUB);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fsubInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fsubInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                fsubInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fsubInst));
            break;
        }
        case MIR::MachineOpcode::FMUL: {
            // 浮点乘法
            auto fmulInst = std::make_unique<ARMInstruction>(ARMInstrType::FMUL);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fmulInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fmulInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                fmulInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fmulInst));
            break;
        }
        case MIR::MachineOpcode::FDIV: {
            // 浮点除法
            auto fdivInst = std::make_unique<ARMInstruction>(ARMInstrType::FDIV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                fdivInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fdivInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器1
                fdivInst->addOperand(convertOperand(mirInst->getOperand(2),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fdivInst));
            break;
        }
        case MIR::MachineOpcode::FCMP: {
            // 浮点比较
            auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fcmpInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 源寄存器1
                fcmpInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器2
            }
            
            armInsts.push_back(std::move(fcmpInst));
            break;
        }
        case MIR::MachineOpcode::FMOV: {
            // 浮点移动
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fmovInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fmovInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器或立即数
            }
            
            armInsts.push_back(std::move(fmovInst));
            break;
        }
        case MIR::MachineOpcode::FCVT: {
            // 整数转浮点
            auto vcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVT);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器
            }
            
            armInsts.push_back(std::move(vcvtInst));
            break;
        }
        case MIR::MachineOpcode::FCVTZS: {
            // 浮点转整数
            auto vcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVTZS);
            
            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                vcvtInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器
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
    
    // 特殊处理常见的负数值
    if (imm == -1) {
        // 对于-1，使用MVN指令（ARM64中为MOVN）
        auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
        movnInst->addOperand(ARMOperand::createRegister(destReg));
        movnInst->addOperand(ARMOperand::createImmediate(0)); // ~0 = -1
        armInsts.push_back(std::move(movnInst));
        return armInsts;
    } 
    // 处理其他负数
    else if (imm < 0) {
        // 对于其他负数，可以使用MOVN指令加载取反后的值
        uint64_t abs_val = static_cast<uint64_t>(-imm - 1); // 取反后的值
        
        if (abs_val < 0x10000) {
            // 可以用一条MOVN指令加载
            auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
            movnInst->addOperand(ARMOperand::createRegister(destReg));
            movnInst->addOperand(ARMOperand::createImmediate(abs_val));
            armInsts.push_back(std::move(movnInst));
    } else {
            // 需要MOVN和MOVK组合
            uint32_t value = static_cast<uint32_t>(abs_val);
            uint16_t low = value & 0xFFFF;
            uint16_t high = (value >> 16) & 0xFFFF;
            
            // 加载低16位取反
            auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
            movnInst->addOperand(ARMOperand::createRegister(destReg));
            movnInst->addOperand(ARMOperand::createImmediate(low));
            armInsts.push_back(std::move(movnInst));
            
            // 如果高16位非零，加载高16位
            if (high != 0xFFFF) { // 注意：对于负数，未设置的位应该是1
                auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
                movkInst->addOperand(ARMOperand::createRegister(destReg));
                movkInst->addOperand(ARMOperand::createImmediate(high));
                // 设置移位值为16，表示高16位
                movkInst->setShift(16);
                armInsts.push_back(std::move(movkInst));
            }
        }
        return armInsts;
    }
    // 处理正数和零
    else if (imm >= 0 && imm < 0x10000) {
        // 可以用一条MOVZ指令加载
        auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg));
        movzInst->addOperand(ARMOperand::createImmediate(imm));
        armInsts.push_back(std::move(movzInst));
    } else {
        // 需要MOVZ和MOVK组合
        uint32_t value = static_cast<uint32_t>(imm);
        uint16_t low = value & 0xFFFF;
        uint16_t high = (value >> 16) & 0xFFFF;
        
        // 加载低16位
        auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg));
        movzInst->addOperand(ARMOperand::createImmediate(low));
        armInsts.push_back(std::move(movzInst));
        
        // 加载高16位
        if (high != 0) {
            auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(destReg));
            movkInst->addOperand(ARMOperand::createImmediate(high));
            // 设置移位值为16，表示高16位
            movkInst->setShift(16);
            armInsts.push_back(std::move(movkInst));
        }
    }
    
    return armInsts;
}

} // namespace ARM
} // namespace Target