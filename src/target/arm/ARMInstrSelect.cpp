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
#include "VirtualRegister.h"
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
        curBasicBlock=armBB;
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
    curBasicBlock=armBB.get();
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
            // 直接使用虚拟寄存器ID，不需要额外偏移
            int regNum = mirOp.getVirtualReg();
            
            // 记录原始寄存器类型
            std::string originalType;
            
            // 根据MIR寄存器类型选择ARMRegType
            ARMRegType regType = ARMRegType::ADDR; // 默认为地址类型
            switch (mirOp.getRegType()) {
                case MIR::VRegType::Integer:
                    regType = ARMRegType::INT;
                    originalType = "Integer";
                    break;
                case MIR::VRegType::Float:
                    regType = ARMRegType::FLOAT;
                    originalType = "Float";
                    break;
                case MIR::VRegType::Pointer:
                    regType = ARMRegType::ADDR;
                    originalType = "Pointer";
                    break;
                default:
                    originalType = "Unknown";
                    break;
            }
            
            Utils::Debug::info("[寄存器类型跟踪] 虚拟寄存器 v" + std::to_string(mirOp.getVirtualReg()) + 
                            " 类型=" + originalType + " 转换为 ARM类型=" + 
                            (regType == ARMRegType::INT ? "INT(w)" : 
                             regType == ARMRegType::FLOAT ? "FLOAT(s)" : "ADDR(x)"));
            
            auto armOpr = ARMOperand::createRegister(regNum, false, regType);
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
            
            // 记录原始寄存器类型
            std::string originalType;
            
            // 同样为物理寄存器设置类型
            ARMRegType regType = ARMRegType::ADDR; // 默认为地址类型
            switch (mirOp.getRegType()) {
                case MIR::VRegType::Integer:
                    regType = ARMRegType::INT;
                    originalType = "Integer";
                    break;
                case MIR::VRegType::Float:
                    regType = ARMRegType::FLOAT;
                    originalType = "Float";
                    break;
                case MIR::VRegType::Pointer:
                    regType = ARMRegType::ADDR;
                    originalType = "Pointer";
                    break;
                default:
                    originalType = "Unknown";
                    break;
            }
            
            Utils::Debug::info("[寄存器类型跟踪] 物理寄存器 " + std::to_string(regNum) + 
                            " 类型=" + originalType + " 转换为 ARM类型=" + 
                            (regType == ARMRegType::INT ? "INT(w)" : 
                             regType == ARMRegType::FLOAT ? "FLOAT(s)" : "ADDR(x)"));
            
            return ARMOperand::createRegister(regNum, false, regType);
        }
        case MIR::OperandType::Immediate:
        {
            long imm=mirOp.getImmediate();

            Utils::Debug::info("[立即数处理] 处理整数立即数: " + std::to_string(imm));

            // 🔥 优化：对于小立即数，直接返回立即数操作数，避免创建虚拟寄存器
            if(imm>=0&&imm<=0x0FFF)
                return ARMOperand::createImmediate(imm);
            else if(imm>0x0FFF&&imm<=0x0FFFF)
            {
                // 🔥 优化：对于中等大小的立即数，也直接返回立即数操作数
                // 让指令选择阶段决定如何处理，避免提前创建虚拟寄存器
                return ARMOperand::createImmediate(imm);
            }
            else
            {
                // 🔥 优化：对于大立即数，也直接返回立即数操作数
                // 让指令选择阶段决定如何处理，避免提前创建虚拟寄存器
                return ARMOperand::createImmediate(imm);
            }
        }
        case MIR::OperandType::FloatImmediate:
        {
            long imm=mirOp.getImmediate();

            Utils::Debug::info("[立即数处理] 处理浮点立即数: " + std::to_string(imm));

            // 处理浮点立即数：先加载到整数寄存器，然后转移到浮点寄存器
            Utils::Debug::info("[立即数处理] 生成浮点立即数加载序列");

            int tempIntRegNum = func->createTempVirtualRegister();
            int tempFloatRegNum = func->createTempVirtualRegister();

            // 先将浮点数位模式加载到整数寄存器
            auto loadSeq = loadFloatBitPattern(static_cast<uint32_t>(imm), tempIntRegNum);
            for (auto& inst : loadSeq) {
                curBasicBlock->addInstruction(std::move(inst));
            }

            // 然后使用fmov指令将整数寄存器内容移动到浮点寄存器
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            auto floatReg = ARMOperand::createRegister(tempFloatRegNum, false, ARMRegType::FLOAT);
            auto intReg = ARMOperand::createRegister(tempIntRegNum, false, ARMRegType::INT);
            fmovInst->addOperand(floatReg);
            fmovInst->addOperand(intReg);
            curBasicBlock->addInstruction(std::move(fmovInst));

            return floatReg;
        }
        case MIR::OperandType::MemoryAddress: {
            int regNum=mirOp.getMemoryBaseReg();
            int offset = mirOp.getMemoryOffset();

            // 检查是否为栈参数访问（基址寄存器为29即帧指针，且偏移量为特殊标记）
            if (regNum == 29 && offset >= 1000 && offset < 1100) {
                // 栈参数访问，保持特殊标记，在寄存器分配后的修正阶段处理
                // 这样可以使用准确的callee-saved寄存器信息

                Utils::Debug::info("[栈参数] 栈参数访问标记: 偏移量 " + std::to_string(offset) +
                                 " (将在寄存器分配后修正)");

                auto armOpr = ARMOperand::createMemory(regNum, offset);
                if(func->allocas.find(regNum)!=func->allocas.end())
                    armOpr.setAlloca(true);
                return armOpr;
            }

            auto armOpr= ARMOperand::createMemory(regNum, offset);
            if(func->allocas.find(regNum)!=func->allocas.end())
                armOpr.setAlloca(true);
            return armOpr;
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
        case MIR::OperandType::GlobalSymbol: {
            // 全局变量符号，根据变量类型确定寄存器类型
            ARMRegType regType = ARMRegType::ADDR; // 默认为地址类型
            
            // 尝试获取全局变量的类型信息
            if (func && func->getParent()) {
                ARMModule* module = func->getParent();
                ARMGlobalVariable* globalVar = module->getGlobalVariable(mirOp.getSymbolName());
                if (globalVar) {
                    // 根据全局变量的类型设置寄存器类型
                    // 这里需要根据实际情况判断全局变量类型
                    // 暂时使用一个简单的判断方法：如果名称包含"float"则认为是浮点类型
                    if (mirOp.getSymbolName().find("float") != std::string::npos) {
                        regType = ARMRegType::FLOAT;
                    } else {
                        // 默认为整型，除非明确是指针/数组
                        regType = ARMRegType::INT;
                    }
                }
            }
            
            return ARMOperand::createSymbol(mirOp.getSymbolName(), regType);
        }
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
        case MIR::MachineOpcode::MOVE:
        case MIR::MachineOpcode::COPY:
            return InstructionCategory::Arithmetic;

        // NEG和CMP需要特殊处理，因为它们可能是浮点或整数操作
        case MIR::MachineOpcode::NEG:
        case MIR::MachineOpcode::CMP:
            return InstructionCategory::Arithmetic;

        case MIR::MachineOpcode::LOAD:
        case MIR::MachineOpcode::STORE:
        case MIR::MachineOpcode::ALLOCA:
        case MIR::MachineOpcode::ADRP:
        case MIR::MachineOpcode::ADRPL:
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

        // 特殊指令（暂时归类为Other，需要特殊处理）
        case MIR::MachineOpcode::PHI:
        case MIR::MachineOpcode::SELECT:
            return InstructionCategory::Other;

        default:
            Utils::Debug::error("未分类的MIR指令: " + MIR::opcodeToString(opcode) +
                               " (需要在getInstructionCategory中添加对应的分类)");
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
            Utils::Debug::error("未处理的指令类型: " + MIR::opcodeToString(mirInst->getOpcode()) +
                               " (指令分类为Other，需要添加具体的处理逻辑)");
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
                    // 检查立即数是否超出ADD指令范围
                    int64_t imm = src1.getValue();
                    if ((imm >= 0 && imm <= 4095) || (imm < 0 && imm >= -4095)) {
                        // 立即数在范围内，直接使用ADD指令
                        addInst->addOperand(dst);
                        addInst->addOperand(src2); // 寄存器作为第一个源操作数
                        addInst->addOperand(src1); // 立即数作为第二个源操作数
                        armInsts.push_back(std::move(addInst));
                    } else {
                        // 立即数超出范围，分解为MOV+ADD指令
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        movInst->addOperand(ARMOperand::createImmediate(imm));
                        armInsts.push_back(std::move(movInst));

                        addInst->addOperand(dst);
                        addInst->addOperand(src2);
                        addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        armInsts.push_back(std::move(addInst));
                    }
                } else if (!src1.isImmediate() && src2.isImmediate()) {
                    // 检查立即数是否超出ADD指令范围
                    int64_t imm = src2.getValue();
                    if ((imm >= 0 && imm <= 4095) || (imm < 0 && imm >= -4095)) {
                        // 立即数在范围内，直接使用ADD指令
                        addInst->addOperand(dst);
                        addInst->addOperand(src1);
                        addInst->addOperand(src2);
                        armInsts.push_back(std::move(addInst));
                    } else {
                        // 立即数超出范围，分解为MOV+ADD指令
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        movInst->addOperand(ARMOperand::createImmediate(imm));
                        armInsts.push_back(std::move(movInst));

                        addInst->addOperand(dst);
                        addInst->addOperand(src1);
                        addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        armInsts.push_back(std::move(addInst));
                    }
                } else {
                    // 正常的ADD指令（两个寄存器）
                    addInst->addOperand(dst);
                    addInst->addOperand(src1);
                    addInst->addOperand(src2);
                    armInsts.push_back(std::move(addInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::SUB: {
            // 获取操作数
            if (mirInst->getNumOperands() >= 3) {
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                const auto& op1 = mirInst->getOperand(1); // 源寄存器1
                const auto& op2 = mirInst->getOperand(2); // 源寄存器2或立即数
                
                // 检查是否为整数操作，如果是，强制使用32位寄存器
                bool isIntegerOp = false;
                if (op1.getRegType() == MIR::VRegType::Integer || 
                    op2.getRegType() == MIR::VRegType::Integer) {
                    isIntegerOp = true;
                    Utils::Debug::info("[SUB指令] 检测到整数操作，将使用32位寄存器(w)");
                }
                
                // 对于整数操作，强制使用INT类型(w寄存器)
                if (isIntegerOp && dst.getRegType() != ARMRegType::INT) {
                    Utils::Debug::warn("[SUB指令] 目标寄存器类型不是INT，将强制转换为32位寄存器");
                    dst = ARMOperand::createRegister(dst.getValue(), dst.isStackPointer(), ARMRegType::INT);
                }

                // 处理负数情形: "dst = 0 - src"，使用NEG指令
                if (op1.isImmediate() && op1.getImmediate() == 0) {
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(dst);

                    // 根据操作类型创建正确的零寄存器
                    if (isIntegerOp) {
                        // 创建INT类型的零寄存器(wzr)
                        ARMOperand wzrOp = ARMOperand::createRegister(31, false, ARMRegType::INT);
                        subInst->addOperand(wzrOp);

                        // 确保第三个操作数也是INT类型
                        auto src2 = convertOperand(op2, func);
                        if (src2.getRegType() != ARMRegType::INT) {
                            src2 = ARMOperand::createRegister(src2.getValue(), src2.isStackPointer(), ARMRegType::INT);
                        }
                        subInst->addOperand(src2);
                    } else {
                        // 创建ADDR类型的零寄存器(xzr)
                        subInst->addOperand(ARMOperand::createZeroRegister());
                        subInst->addOperand(convertOperand(op2,func));
                    }

                    Utils::Debug::info("[SUB指令] 生成负数形式: " + subInst->toString());
                    armInsts.push_back(std::move(subInst));
                }
                // 处理寄存器减立即数形式: "dst = reg - immediate"
                else if (op2.isImmediate()) {
                    int64_t imm = op2.getImmediate();

                    // 检查立即数是否超出SUB指令范围
                    if (imm >= 0 && imm <= 4095) {
                        // 立即数在范围内，直接使用SUB指令
                        auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                        subInst->addOperand(dst); // 目标寄存器

                        // 将源寄存器1转换为ARM操作数
                        auto src1 = convertOperand(op1, func);
                        if (isIntegerOp && src1.getRegType() != ARMRegType::INT) {
                            src1 = ARMOperand::createRegister(src1.getValue(), src1.isStackPointer(), ARMRegType::INT);
                        }
                        subInst->addOperand(src1);

                        // 直接添加立即数操作数
                        subInst->addOperand(ARMOperand::createImmediate(imm));

                        Utils::Debug::info("[SUB指令] 生成立即数形式: " + subInst->toString());
                        armInsts.push_back(std::move(subInst));
                    } else {
                        // 立即数超出范围，分解为MOV+ADD指令
                        // SUB dst, src1, #large_imm 等价于 ADD dst, src1, #(-large_imm)
                        auto src1 = convertOperand(op1, func);
                        if (isIntegerOp && src1.getRegType() != ARMRegType::INT) {
                            src1 = ARMOperand::createRegister(src1.getValue(), src1.isStackPointer(), ARMRegType::INT);
                        }

                        // MOV x17, #(-imm)
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        movInst->addOperand(ARMOperand::createImmediate(-imm));
                        armInsts.push_back(std::move(movInst));

                        // ADD dst, src1, x17
                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(dst);
                        addInst->addOperand(src1);
                        addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR)); // x17
                        armInsts.push_back(std::move(addInst));

                        Utils::Debug::info("[SUB指令] 立即数超出范围，转换为MOV+ADD指令: " + std::to_string(imm));
                    }
                }
                else {
                    // 正常的 SUB 指令
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(dst); // 目标寄存器
                    
                    // 确保操作数类型一致，特别是对于整数操作
                    if (isIntegerOp) {
                        // 检查第二操作数是否为立即数0，如果是则用wzr
                        if (op1.isImmediate() && op1.getImmediate() == 0) {
                            // 直接创建INT类型的零寄存器(wzr)
                            ARMOperand wzrOp = ARMOperand::createRegister(31, false, ARMRegType::INT);
                            subInst->addOperand(wzrOp);
                        } else {
                            auto src1 = convertOperand(op1, func);
                            if (src1.getRegType() != ARMRegType::INT) {
                                src1 = ARMOperand::createRegister(src1.getValue(), src1.isStackPointer(), ARMRegType::INT);
                            }
                            subInst->addOperand(src1);
                        }
                        
                        // 同样处理第三个操作数
                        auto src2 = convertOperand(op2, func);
                        if (src2.getRegType() != ARMRegType::INT) {
                            src2 = ARMOperand::createRegister(src2.getValue(), src2.isStackPointer(), ARMRegType::INT);
                        }
                        subInst->addOperand(src2);
                    } else {
                        // 检查第二操作数是否为立即数0，如果是则用xzr
                        if (op1.isImmediate() && op1.getImmediate() == 0) {
                            // 创建ADDR类型的零寄存器(xzr)
                            subInst->addOperand(ARMOperand::createZeroRegister());
                        } else {
                            subInst->addOperand(convertOperand(op1,func));
                        }
                        subInst->addOperand(convertOperand(op2,func)); // 源寄存器2或立即数
                    }
                    
                    Utils::Debug::info("[SUB指令] 生成: " + subInst->toString());
                    armInsts.push_back(std::move(subInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::MUL: {
            // 创建MUL指令
            auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
        
            if (mirInst->getNumOperands() >= 3) {
                // 目标寄存器
                auto dst = convertOperand(mirInst->getOperand(0), func);
                // 第一个源寄存器
                auto src1 = convertOperand(mirInst->getOperand(1), func);
                // 第三个操作数
                const auto& op2 = mirInst->getOperand(2);
        
                mulInst->addOperand(dst);
                mulInst->addOperand(src1);
        
                // 如果是立即数
                if (op2.isImmediate()) {
                    int64_t immValue = op2.getImmediate();
                    ARMRegType regType = dst.getRegType(); // 保留目标寄存器类型 (INT / ADDR / FLOAT)
        
                    // 对于小立即数，直接 MOV，不用存栈
                    if (immValue >= 0 && immValue <= 0xFFF) {
                        std::cout<<"对于小立即数，直接 MOV，不用存栈"<<std::endl;
                        int tempReg = func->createTempVirtualRegister();
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(tempReg, false, regType));
                        movInst->addOperand(ARMOperand::createImmediate(immValue));
                        armInsts.push_back(std::move(movInst));
        
                        mulInst->addOperand(ARMOperand::createRegister(tempReg, false, regType));
                    }
                    else {
                        // 大立即数才用 loadImmediate
                        int tempReg = func->createTempVirtualRegister();
                        auto loadSeq = loadImmediate(immValue, tempReg, regType);
                        for (auto& inst : loadSeq) {
                            armInsts.push_back(std::move(inst));
                        }
                        mulInst->addOperand(ARMOperand::createRegister(tempReg, false, regType));
                    }
                }
                else {
                    // 不是立即数，直接转换
                    mulInst->addOperand(convertOperand(op2, func));
                }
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
        case MIR::MachineOpcode::NEG: {
            // 取负指令 - 需要区分整数取负和浮点取负
            if (mirInst->getNumOperands() >= 2) {
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                const auto& srcOp = mirInst->getOperand(1); // 源操作数

                // 检查是否为浮点取负
                bool isFloatNeg = (dst.getRegType() == ARMRegType::FLOAT) ||
                                 (srcOp.getRegType() == MIR::VRegType::Float);

                if (isFloatNeg) {
                    // 浮点取负，使用FNEG指令
                    auto fnegInst = std::make_unique<ARMInstruction>(ARMInstrType::FNEG);
                    fnegInst->addOperand(dst);
                    fnegInst->addOperand(convertOperand(srcOp,func));
                    armInsts.push_back(std::move(fnegInst));
                } else {
                    // 整数取负，使用NEG指令
                    auto negInst = std::make_unique<ARMInstruction>(ARMInstrType::NEG);
                    negInst->addOperand(dst);
                    negInst->addOperand(convertOperand(srcOp,func));
                    armInsts.push_back(std::move(negInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::MOVE:
        case MIR::MachineOpcode::COPY: {
            // 检查是否是来自比较结果的零扩展
            std::string comment = mirInst->getComment();
            if (comment.find("needs CSET in ARM") != std::string::npos) {
                // 这是一个需要CSET指令的零扩展
                // 但是CSET指令已经在比较指令中生成了，这里只需要普通的MOV
                // 继续执行普通的MOV指令处理
            }

            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                const auto& srcOp = mirInst->getOperand(1);

                // 检查移动类型
                bool dstIsFloat = (dst.getRegType() == ARMRegType::FLOAT);
                bool srcIsFloat = (srcOp.isVirtualRegister() && srcOp.getRegType() == MIR::VRegType::Float);
                bool isFloatMove = dstIsFloat || srcIsFloat;

                if (isFloatMove) {
                    // 涉及浮点寄存器的移动
                    if (srcOp.isImmediate()) {
                        // 立即数到浮点寄存器：类似FCVT的处理
                        int64_t immValue = srcOp.getImmediate();
                        Utils::Debug::info("[MOVE浮点] 处理立即数到浮点寄存器: " + std::to_string(immValue));

                        // 基于MIR操作数类型判断是否为浮点常量，而不是硬编码数值
                        bool isFloatConstant = (mirInst->getOperand(1).getType() == MIR::OperandType::FloatImmediate);

                        if (immValue == 0) {
                            // 特殊处理：0使用wzr寄存器转换
                            Utils::Debug::info("[MOVE浮点] 立即数0，使用wzr寄存器转换");
                            auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                            scvtfInst->addOperand(dst);
                            scvtfInst->addOperand(ARMOperand::createRegister(31, false, ARMRegType::INT)); // wzr
                            armInsts.push_back(std::move(scvtfInst));
                        } else if (isFloatConstant) {
                            // 浮点常量：将位模式直接解释为浮点数，使用fmov指令
                            Utils::Debug::info("[MOVE浮点] 浮点常量，使用fmov指令直接传输位模式");

                            // 创建临时整数寄存器
                            int tempReg = func->createTempVirtualRegister();

                            // 加载浮点数位模式到临时整数寄存器
                            auto loadSeq = loadFloatBitPattern(static_cast<uint32_t>(immValue), tempReg);
                            for (auto& inst : loadSeq) {
                                armInsts.push_back(std::move(inst));
                            }

                            // 使用fmov指令将整数寄存器的位模式直接传输到浮点寄存器
                            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                            fmovInst->addOperand(dst);
                            fmovInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::INT));
                            armInsts.push_back(std::move(fmovInst));
                        } else {
                            // 普通整数立即数：转换为浮点数
                            Utils::Debug::info("[MOVE浮点] 普通整数立即数，使用scvtf转换");

                            // 创建临时整数寄存器
                            int tempReg = func->createTempVirtualRegister();

                            // 加载立即数到临时整数寄存器
                            auto loadSeq = loadImmediate(immValue, tempReg);
                            for (auto& inst : loadSeq) {
                                armInsts.push_back(std::move(inst));
                            }

                            // 转换整数寄存器到浮点寄存器
                            auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                            scvtfInst->addOperand(dst);
                            scvtfInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::INT));
                            armInsts.push_back(std::move(scvtfInst));
                        }
                    } else if (dstIsFloat && srcIsFloat) {
                        // 浮点寄存器到浮点寄存器的移动，使用FMOV指令
                        Utils::Debug::info("[MOVE浮点] 浮点寄存器到浮点寄存器移动");
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        fmovInst->addOperand(dst);
                        fmovInst->addOperand(convertOperand(srcOp,func));
                        armInsts.push_back(std::move(fmovInst));
                    } else if (dstIsFloat && !srcIsFloat) {
                        // 整数寄存器到浮点寄存器的移动，使用FMOV指令
                        Utils::Debug::info("[MOVE浮点] 整数寄存器到浮点寄存器移动");
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        fmovInst->addOperand(dst);
                        fmovInst->addOperand(convertOperand(srcOp,func));
                        armInsts.push_back(std::move(fmovInst));
                    } else if (!dstIsFloat && srcIsFloat) {
                        // 浮点寄存器到整数寄存器的移动，使用FMOV指令
                        Utils::Debug::info("[MOVE浮点] 浮点寄存器到整数寄存器移动");
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        fmovInst->addOperand(dst);
                        fmovInst->addOperand(convertOperand(srcOp,func));
                        armInsts.push_back(std::move(fmovInst));
                    }
                } else {
                    // 整数寄存器移动，但需要检查是否为浮点常量
                    if (srcOp.isImmediate()) {
                        int64_t imm = srcOp.getImmediate();

                        // 基于MIR操作数类型判断是否为浮点常量，而不是硬编码数值
                        bool isFloatConstant = (mirInst->getOperand(1).getType() == MIR::OperandType::FloatImmediate);

                        if (isFloatConstant) {
                            // 这是浮点常量，需要特殊处理
                            // 先加载到整数寄存器，然后使用fmov移动到浮点寄存器
                            Utils::Debug::info("[MOVE] 处理浮点常量到物理寄存器的移动");

                            // 创建临时整数寄存器
                            int tempReg = func->createTempVirtualRegister();

                            // 加载立即数到临时整数寄存器
                            auto loadSeq = loadImmediate(imm, tempReg);
                            for (auto& inst : loadSeq) {
                                armInsts.push_back(std::move(inst));
                            }

                            // 使用fmov指令将整数寄存器内容移动到浮点寄存器
                            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                            // 目标应该是浮点寄存器（s0而不是w0）
                            auto floatDst = ARMOperand::createRegister(dst.getValue(), false, ARMRegType::FLOAT);
                            auto intSrc = ARMOperand::createRegister(tempReg, false, ARMRegType::INT);
                            fmovInst->addOperand(floatDst);
                            fmovInst->addOperand(intSrc);
                            armInsts.push_back(std::move(fmovInst));
                        } else {
                            // 普通整数立即数，使用MOV指令
                            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);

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
                        }
                    } else {
                        // 源操作数是寄存器或内存，需要检查类型
                        // 特殊处理：如果源操作数是alloca寄存器，需要生成获取其地址的指令
                        if (srcOp.isVirtualRegister() && func &&
                            func->allocas.find(srcOp.getVirtualReg()) != func->allocas.end()) {
                            // 这是一个alloca寄存器，需要生成获取其地址的指令
                            Utils::Debug::info("[MOVE] 处理alloca寄存器 " + std::to_string(srcOp.getVirtualReg()) + " 的地址获取");

                            // 生成SUB指令：dst = x29 - offset
                            // 这里我们暂时使用一个占位符，实际的偏移量会在ReplaceAllocas阶段计算
                            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                            subInst->addOperand(dst);
                            subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR)); // x29 (frame pointer)
                            // 使用alloca寄存器作为占位符，稍后在ReplaceAllocas中替换
                            auto src = convertOperand(srcOp, func);
                            subInst->addOperand(src);
                            armInsts.push_back(std::move(subInst));
                        } else {
                            auto src = convertOperand(srcOp,func);
                            if (src.isMemory()) {
                                // 源操作数是内存地址，需要使用LDR指令而不是MOV
                                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                                ldrInst->addOperand(dst);
                                ldrInst->addOperand(src);
                                armInsts.push_back(std::move(ldrInst));
                            } else {
                                // 源操作数是寄存器，直接生成MOV指令
                                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                                movInst->addOperand(dst);
                                movInst->addOperand(src);
                                armInsts.push_back(std::move(movInst));
                            }
                        }
                    }
                }
            }
            break;
        }
        case MIR::MachineOpcode::CMP: {
            // 比较指令 - 需要区分整数比较和浮点比较
            if (mirInst->getNumOperands() >= 2) {
                const auto& op1 = mirInst->getOperand(0);
                const auto& op2 = mirInst->getOperand(1);

                // 检查注释中的比较类型信息
                std::string comment = mirInst->getComment();
                bool isFloatCmp = false;

                Utils::Debug::info("[浮点比较检测] 比较指令注释: '" + comment + "'");

                // 从注释中检测浮点比较类型
                if (comment.find("Compare type: flt") != std::string::npos ||
                    comment.find("Compare type: fgt") != std::string::npos ||
                    comment.find("Compare type: fle") != std::string::npos ||
                    comment.find("Compare type: fge") != std::string::npos ||
                    comment.find("Compare type: feq") != std::string::npos ||
                    comment.find("Compare type: fne") != std::string::npos) {
                    isFloatCmp = true;
                    Utils::Debug::info("[浮点比较检测] 检测到浮点比较，将使用FCMP指令");
                }

                // 如果注释检测失败，回退到操作数类型检测
                if (!isFloatCmp) {
                    isFloatCmp = (op1.getRegType() == MIR::VRegType::Float) ||
                                (op2.getRegType() == MIR::VRegType::Float);
                }

                if (isFloatCmp) {
                    // 浮点比较，使用FCMP指令
                    auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);
                    fcmpInst->addOperand(convertFloatOperand(op1,func,armInsts));
                    fcmpInst->addOperand(convertFloatOperand(op2,func,armInsts));
                    armInsts.push_back(std::move(fcmpInst));
                } else {
                    // 整数比较，使用CMP指令
                    auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);

                    // 获取操作数
                    auto armOp1 = convertOperand(op1, func);
                    auto armOp2 = convertOperand(op2, func);

                    // ARM CMP指令要求第一个操作数必须是寄存器
                    if (armOp1.isImmediate() && !armOp2.isImmediate()) {
                        // 情况1：第一个是立即数，第二个是寄存器 -> 交换顺序
                        cmpInst->addOperand(armOp2);
                        cmpInst->addOperand(armOp1);
                    } else if (armOp1.isImmediate() && armOp2.isImmediate()) {
                        // 情况2：两个都是立即数 -> 第一个加载到寄存器
                        int tempReg = func->createTempVirtualRegister();
                        int64_t immValue = armOp1.getValue();

                        auto loadSeq = loadImmediate(immValue, tempReg);
                        for (auto& inst : loadSeq) {
                            armInsts.push_back(std::move(inst));
                        }

                        auto tempRegOp = ARMOperand::createRegister(tempReg, false, ARMRegType::INT);
                        cmpInst->addOperand(tempRegOp);
                        cmpInst->addOperand(armOp2);
                    } else {
                        // 情况3：第一个是寄存器，第二个可能是立即数
                        if (armOp2.isImmediate()) {
                            // 检查立即数是否超出范围
                            int64_t immValue = armOp2.getValue();
                            if (!isLegalImmediate(immValue, 0)) {
                                // 立即数超出范围，需要先加载到寄存器
                                int tempReg = func->createTempVirtualRegister();
                                auto loadSeq = loadImmediate(immValue, tempReg);
                                for (auto& inst : loadSeq) {
                                    armInsts.push_back(std::move(inst));
                                }
                                
                                auto tempRegOp = ARMOperand::createRegister(tempReg, false, ARMRegType::INT);
                                cmpInst->addOperand(armOp1);
                                cmpInst->addOperand(tempRegOp);
                            } else {
                                // 立即数在范围内，直接使用
                                cmpInst->addOperand(armOp1);
                                cmpInst->addOperand(armOp2);
                            }
                        } else {
                            // 两个都是寄存器，正常顺序
                            cmpInst->addOperand(armOp1);
                            cmpInst->addOperand(armOp2);
                        }
                    }

                    armInsts.push_back(std::move(cmpInst));
                }
            }

            // 检查是否需要生成CSET指令（有结果寄存器的情况）
            if (mirInst->getNumOperands() >= 3) {
                auto resultReg = convertOperand(mirInst->getOperand(2), func);

                // 从注释中提取比较类型
                ARMCondition condCode = ARMCondition::LT; // 默认为小于
                std::string comment = mirInst->getComment();
                if (comment.find("Compare type: ") != std::string::npos) {
                    if (comment.find("eq") != std::string::npos) {
                        condCode = ARMCondition::EQ;
                    } else if (comment.find("ne") != std::string::npos) {
                        condCode = ARMCondition::NE;
                    } else if (comment.find("gt") != std::string::npos) {
                        condCode = ARMCondition::GT;
                    } else if (comment.find("ge") != std::string::npos) {
                        condCode = ARMCondition::GE;
                    } else if (comment.find("lt") != std::string::npos) {
                        condCode = ARMCondition::LT;
                    } else if (comment.find("le") != std::string::npos) {
                        condCode = ARMCondition::LE;
                    }
                }

                auto csetInst = std::make_unique<ARMInstruction>(ARMInstrType::CSET);
                csetInst->addOperand(resultReg);
                csetInst->addOperand(ARMOperand::createCondition(condCode));
                armInsts.push_back(std::move(csetInst));
            }
            break;
        }
        default:
            Utils::Debug::error("未处理的算术指令: " + MIR::opcodeToString(mirInst->getOpcode()) +
                               " (指令应该在getInstructionCategory中被正确分类)");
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
                if (mirInst->getOperand(1).isImmediate()) {
                    allocSize = mirInst->getOperand(1).getImmediate();
                }
                
                // 保存栈帧中变量的偏移量
                if (func) {
                    // 记录到module的变量分配系统中，而不是直接使用func的成员变量
                    // 获取ARMModule实例
                    MIR::MachineFunction* mirFunc = mirInst->getParent()->getParent();
                    ARMFunction* armFunc = functionMap[mirFunc]; 
                    ARMModule* module = static_cast<ARMModule*>(armFunc->getParent());
                    if (module) {
                        module->recordVarAllocation(armFunc, VirReg, allocSize);
                        Utils::Debug::verbose("为变量" + VRegPrinter::formatVReg(VirReg) +
                                           "分配栈空间，大小: " + std::to_string(allocSize) + "字节");
                    }
                }
                
                // 我们不再需要生成实际的栈分配指令，因为我们在函数序言中一次性分配所有栈空间
                // 并且我们将直接使用帧指针相对偏移来访问栈变量
                
                // 代替addInst方法，我们不生成指令，只记录栈变量信息
                Utils::Debug::verbose("记录栈变量: " + VRegPrinter::formatVReg(VirReg));
            }
            break;
        }
        case MIR::MachineOpcode::LOAD: {
            // 检查是否是从全局变量加载
            bool isGlobalVarLoad = false;
            if (mirInst->getNumOperands() >= 2 && mirInst->getOperand(1).isGlobal()) {
                isGlobalVarLoad = true;
                
                // 获取目标寄存器和全局变量信息
                auto dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
                auto globalVar = convertOperand(mirInst->getOperand(1), func); // 全局变量符号
                
                // 确定正确的寄存器类型
                ARMRegType dstRegType = ARMRegType::INT; // 默认为整型
                
                // 根据全局变量名称或其他信息确定类型
                if (globalVar.getSymbolName().find("float") != std::string::npos) {
                    dstRegType = ARMRegType::FLOAT;
                } else if (globalVar.getSymbolName().find("array") != std::string::npos ||
                           globalVar.getSymbolName().find("ptr") != std::string::npos) {
                    dstRegType = ARMRegType::ADDR;
                }
                
                // 更新目标寄存器的类型
                dst.setRegType(dstRegType);
                
                // 1. 先加载全局变量地址到临时寄存器 - 页面地址
                int tempReg = func->createTempVirtualRegister(); // 创建临时虚拟寄存器
                
                // 创建ADRP指令加载页地址
                auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
                auto tempRegOp = ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR);
                adrpInst->addOperand(tempRegOp);
                adrpInst->addOperand(ARMOperand::createSymbol(globalVar.getSymbolName()));
                armInsts.push_back(std::move(adrpInst));
                
                // 2. 添加ADD指令处理页内偏移
                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addInst->addOperand(tempRegOp); // 目标寄存器与源寄存器相同
                addInst->addOperand(tempRegOp); // 源寄存器
                addInst->addOperand(ARMOperand::createLo12Symbol(globalVar.getSymbolName())); // 页内偏移
                armInsts.push_back(std::move(addInst));
                
                // 3. 然后从地址加载值到目标寄存器
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                ldrInst->addOperand(dst);
                
                // 创建内存操作数 [tempReg]
                auto memOp = ARMOperand::createMemory(tempReg);
                ldrInst->addOperand(memOp);
                
                armInsts.push_back(std::move(ldrInst));
            } else {
                // 普通内存加载
                auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);

                // 添加目标寄存器和内存操作数
                if (mirInst->getNumOperands() >= 2) {
                    auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                    auto src = convertOperand(mirInst->getOperand(1),func); // 内存地址

                    // 检查内存操作数的偏移量是否超出ARM64立即数范围
                    if (src.isMemory()) {
                        int offset = src.getOffset();
                        int baseReg = src.getValue();

                        // 检查是否为栈参数访问（基址寄存器为29且偏移量为特殊标记）
                        bool isStackParam = (baseReg == 29 && offset >= 1000 && offset < 1100);

                        // ARM64 LDR指令的偏移量范围：-256到+252（4字节对齐）
                        // 对于栈参数，暂时跳过大偏移量处理，在后续阶段修正
                        if (!isStackParam && (offset < -256 || offset > 252 || (offset % 4 != 0))) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            int baseReg = src.getValue();
                            int tempReg = func->createTempVirtualRegister();

                            // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                            if (offset >= -4095 && offset <= 4095) {
                                if (offset >= 0) {
                                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createImmediate(offset));
                                    armInsts.push_back(std::move(addInst));
                                } else {
                                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createImmediate(-offset));
                                    armInsts.push_back(std::move(subInst));
                                }
                            } else {
                                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                                movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                movInst->addOperand(ARMOperand::createImmediate(offset));
                                armInsts.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                armInsts.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            src = ARMOperand::createMemory(tempReg, 0);

                            Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(offset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        }
                    }

                    ldrInst->addOperand(dst);
                    ldrInst->addOperand(src);
                }

                armInsts.push_back(std::move(ldrInst));
            }
            break;
        }
        case MIR::MachineOpcode::STORE: {
            bool isGlobalVarStore = false;
            if (mirInst->getNumOperands() >= 2 && mirInst->getOperand(1).isGlobal()) {
                isGlobalVarStore = true;
                
                auto src = convertOperand(mirInst->getOperand(0), func); 
                auto globalVar = convertOperand(mirInst->getOperand(1), func); 
                
                int tempReg = func->createTempVirtualRegister();
                auto tempRegOp = ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR);
        
                auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
                adrpInst->addOperand(tempRegOp);
                adrpInst->addOperand(ARMOperand::createSymbol(globalVar.getSymbolName()));
                armInsts.push_back(std::move(adrpInst));
        
                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addInst->addOperand(tempRegOp);
                addInst->addOperand(tempRegOp);
                addInst->addOperand(ARMOperand::createLo12Symbol(globalVar.getSymbolName()));
                armInsts.push_back(std::move(addInst));
        
                auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
        
                // 立即数优化
                if (src.isImmediate()) {
                    int64_t immValue = src.getValue();
                    int immTempReg = func->createTempVirtualRegister();
                    if (immValue >= 0 && immValue <= 0xFFFF) {
                        // 小立即数，直接 MOV
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(immTempReg, false, ARMRegType::INT));
                        movInst->addOperand(ARMOperand::createImmediate(immValue));
                        armInsts.push_back(std::move(movInst));
                    } else {
                        // 大立即数才用 loadImmediate
                        auto loadSeq = loadImmediate(immValue, immTempReg, ARMRegType::INT);
                        for (auto &inst : loadSeq) armInsts.push_back(std::move(inst));
                    }
                    strInst->addOperand(ARMOperand::createRegister(immTempReg, false, ARMRegType::INT));
                } else if (src.isMemory()) {
                    // 内存 → 寄存器 → STR
                    int tempValReg = func->createTempVirtualRegister();
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(tempValReg, false, ARMRegType::INT));
                    ldrInst->addOperand(src);
                    armInsts.push_back(std::move(ldrInst));
                    strInst->addOperand(ARMOperand::createRegister(tempValReg, false, ARMRegType::INT));
                } else {
                    // 普通寄存器
                    strInst->addOperand(src);
                }
        
                strInst->addOperand(ARMOperand::createMemory(tempReg));
                armInsts.push_back(std::move(strInst));
            } else {
                // 普通内存存储，逻辑同上（立即数优化 + 内存源优化）
                auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
        
                if (mirInst->getNumOperands() >= 2) {
                    auto src = convertOperand(mirInst->getOperand(0),func); // 源寄存器
                    auto dst = convertOperand(mirInst->getOperand(1),func); // 目标内存地址

                    // 检查目标内存操作数的偏移量是否超出ARM64立即数范围
                    if (dst.isMemory()) {
                        int offset = dst.getOffset();
                        int baseReg = dst.getValue();

                        // 检查是否为栈参数访问（基址寄存器为29且偏移量为特殊标记）
                        bool isStackParam = (baseReg == 29 && offset >= 1000 && offset < 1100);

                        // ARM64 STR指令的偏移量范围：-256到+252（4字节对齐）
                        // 对于栈参数，暂时跳过大偏移量处理，在后续阶段修正
                        if (!isStackParam && (offset < -256 || offset > 252 || (offset % 4 != 0))) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            int tempReg = func->createTempVirtualRegister();

                            // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                            if (offset >= -4095 && offset <= 4095) {
                                if (offset >= 0) {
                                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createImmediate(offset));
                                    armInsts.push_back(std::move(addInst));
                                } else {
                                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createImmediate(-offset));
                                    armInsts.push_back(std::move(subInst));
                                }
                            } else {
                                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                                movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                movInst->addOperand(ARMOperand::createImmediate(offset));
                                armInsts.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, baseReg == 31, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                armInsts.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            dst = ARMOperand::createMemory(tempReg, 0);

                            Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(offset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        }
                    }

                    if(src.isImmediate())
                    {
                        int immTempReg = func->createTempVirtualRegister(); // 创建临时虚拟寄存器
                        int64_t immValue = src.getValue();
                        int immTempReg = func->createTempVirtualRegister();
                        if (immValue >= 0 && immValue <= 0xFFFF) {
                            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                            movInst->addOperand(ARMOperand::createRegister(immTempReg, false, ARMRegType::INT));
                            movInst->addOperand(ARMOperand::createImmediate(immValue));
                            armInsts.push_back(std::move(movInst));
                        } else {
                            auto loadSeq = loadImmediate(immValue, immTempReg, ARMRegType::INT);
                            for (auto &inst : loadSeq) armInsts.push_back(std::move(inst));
                        }
                        strInst->addOperand(ARMOperand::createRegister(immTempReg, false, ARMRegType::INT));
                    } else if (src.isMemory()) {
                        int tempValReg = func->createTempVirtualRegister();
                        auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                        ldrInst->addOperand(ARMOperand::createRegister(tempValReg, false, ARMRegType::INT));
                        ldrInst->addOperand(src);
                        armInsts.push_back(std::move(ldrInst));
                        strInst->addOperand(ARMOperand::createRegister(tempValReg, false, ARMRegType::INT));
                    } else {
                        strInst->addOperand(src);
                    }
        
                    strInst->addOperand(dst);
                }
        
                armInsts.push_back(std::move(strInst));
            }
            break;
        }        
        case MIR::MachineOpcode::ADRP: {
            auto src = convertOperand(mirInst->getOperand(0), func); // 源操作数
            auto globalVar = convertOperand(mirInst->getOperand(1), func); // 全局变量符号
            auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
            adrpInst->addOperand(src);
            adrpInst->addOperand(ARMOperand::createSymbol(globalVar.getSymbolName()));
            armInsts.push_back(std::move(adrpInst));
            break;
        }
        case MIR::MachineOpcode::ADRPL: {
            auto src = convertOperand(mirInst->getOperand(0), func); // 源操作数
            auto globalVar = convertOperand(mirInst->getOperand(2), func); // 全局变量符号
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            addInst->addOperand(src); // 目标寄存器与源寄存器相同
            addInst->addOperand(src); // 源寄存器
            addInst->addOperand(ARMOperand::createLo12Symbol(globalVar.getSymbolName())); // 页内偏移
            armInsts.push_back(std::move(addInst));
            break;
        }
        default:
            // 对于其他内存相关指令，生成注释指令
            Utils::Debug::error("未处理的内存指令类型: " + MIR::opcodeToString(mirInst->getOpcode()) +
                               " (指令应该在getInstructionCategory中被正确分类)");
            break;
    }
    
    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectControlFlowInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;
    
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::BRANCH_COND: {
            // 条件分支指令：需要先比较，然后根据条件跳转
            if (mirInst->getNumOperands() >= 4) { // 现在至少有4个操作数：条件类型、条件值、真分支、假分支
                // 条件类型操作数（我们修改后的第一个操作数）
                auto condTypeOp = mirInst->getOperand(0);
                // 条件值操作数（现在是第二个操作数）
                auto condition = mirInst->getOperand(1);
                // 真分支目标
                auto trueTarget = mirInst->getOperand(2);
                // 假分支目标
                auto falseTarget = mirInst->getOperand(3);
                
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
                
                // 获取条件类型（现在条件类型总是立即数）
                if (condTypeOp.isImmediate()) {
                    int condType = condTypeOp.getImmediate();
                    Utils::Debug::info("条件分支类型: " + std::to_string(condType));
                    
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
                            Utils::Debug::warn("未知的条件类型: " + std::to_string(condType) + "，使用默认的NE条件码");
                            armCond = ARMCondition::NE; // 默认非零为真
                            break;
                    }
                } else {
                    // 条件类型应该总是立即数，如果不是，这是一个错误
                    Utils::Debug::error("条件类型不是立即数！使用默认的NE条件码");
                    armCond = ARMCondition::NE;
                }

                // 检查条件值是否为常量
                if (condition.isImmediate()) {
                    int condValue = condition.getImmediate();
                    Utils::Debug::info("条件值为常量: " + std::to_string(condValue));

                    // 转换为ARM操作数
                    auto armTrueTarget = convertOperand(trueTarget,func);
                    auto armFalseTarget = convertOperand(falseTarget,func);

                    // 如果条件值为常量，直接生成无条件跳转
                    if (condValue != 0) {
                        // 条件为真，直接跳转到真分支
                        auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                        uncondBranchInst->addOperand(armTrueTarget);
                        armInsts.push_back(std::move(uncondBranchInst));
                        Utils::Debug::info("生成无条件跳转到真分支（条件值非零）");
                    } else {
                        // 条件为假，直接跳转到假分支
                        auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                        uncondBranchInst->addOperand(armFalseTarget);
                        armInsts.push_back(std::move(uncondBranchInst));
                        Utils::Debug::info("生成无条件跳转到假分支（条件值为零）");
                    }
                    break; // 处理完成，退出
                }

                // 转换为ARM操作数
                auto armTrueTarget = convertOperand(trueTarget,func);
                auto armFalseTarget = convertOperand(falseTarget,func);
                
                if (isLogicalOrBranch) {
                    // 逻辑或运算符(||)的控制流:
                    // - 如果左侧条件为真，跳转到trueTarget (if.then)
                    // - 如果左侧条件为假，跳转到falseTarget (lor.rhs)

                    Utils::Debug::info("生成逻辑或(||)分支，条件：" + std::to_string(static_cast<int>(armCond)));

                    // 条件判断 - 条件成立时跳到真分支(if.then)
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);
                    condBranchInst->setCondition(armCond);
                    armInsts.push_back(std::move(condBranchInst));

                    // 无条件跳转到假分支(lor.rhs)
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget);
                    armInsts.push_back(std::move(uncondBranchInst));
                } else if (isLogicalAndBranch) {
                    // 逻辑与运算符(&&)的控制流:
                    // - 如果左侧条件为真，跳转到trueTarget (land.rhs)继续检查右侧
                    // - 如果左侧条件为假，跳转到falseTarget (if.else)直接结束

                    Utils::Debug::info("生成逻辑与(&&)分支，条件：" + std::to_string(static_cast<int>(armCond)));

                    // 条件判断 - 条件成立时跳到真分支(land.rhs)
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);
                    condBranchInst->setCondition(armCond);
                    armInsts.push_back(std::move(condBranchInst));

                    // 无条件跳转到假分支(if.else)
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget);
                    armInsts.push_back(std::move(uncondBranchInst));
                } else {
                    // 普通条件分支处理
                    auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::BCOND);
                    condBranchInst->addOperand(armTrueTarget);  // 条件满足时跳转到真分支
                    condBranchInst->setCondition(armCond);

                    // 添加详细的注释，包括条件类型
                    std::string condName;
                    switch (armCond) {
                        case ARMCondition::EQ: condName = "等于(EQ)"; break;
                        case ARMCondition::NE: condName = "不等于(NE)"; break;
                        case ARMCondition::GT: condName = "大于(GT)"; break;
                        case ARMCondition::GE: condName = "大于等于(GE)"; break;
                        case ARMCondition::LT: condName = "小于(LT)"; break;
                        case ARMCondition::LE: condName = "小于等于(LE)"; break;
                        default: condName = "未知"; break;
                    }
                    // Utils::Debug::info可以用来输出调试信息，而不是使用setComment
                    Utils::Debug::info("生成条件分支指令，条件: " + condName);

                    armInsts.push_back(std::move(condBranchInst));

                    // 创建无条件分支到假分支
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget);
                    armInsts.push_back(std::move(uncondBranchInst));
                }
            } else {
                Utils::Debug::error("条件分支指令的操作数数量不足，需要至少4个操作数");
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
            // 参数个数（第一个是函数名，所以-1）
            size_t numParams = mirInst->getNumOperands() - 1;
            size_t numStackParams = (numParams > 8) ? (numParams - 8) : 0;
        
            // 如果有栈上传参，先分配栈空间（16字节对齐）
            if (numStackParams > 0) {
                int stackArgsSize = numStackParams * 8;
                if (stackArgsSize % 16 != 0)
                    stackArgsSize = (stackArgsSize + 15) & ~15;
        
                auto subSp = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subSp->addOperand(ARMOperand::createRegister(31, true)); // sp
                subSp->addOperand(ARMOperand::createRegister(31, true)); // sp
                subSp->addOperand(ARMOperand::createImmediate(stackArgsSize));
                armInsts.push_back(std::move(subSp));
            }
        
            // 前 8 个参数用寄存器传递
            for (size_t i = 1; i < mirInst->getNumOperands(); i++) {
                const auto& paramOp = mirInst->getOperand(i);
                int paramRegIndex = i - 1; // 从 0 开始编号
        
                bool isFloatConstant = (paramOp.getType() == MIR::OperandType::FloatImmediate);
        
                if (paramRegIndex < 8) {
                    // 1. 指针类型（xN）
                    if (paramOp.getRegType() == MIR::VRegType::Pointer) {
                        Utils::Debug::info("[CALL] Pointer param #" + std::to_string(paramRegIndex));
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        auto dstReg = ARMOperand::createRegister(paramRegIndex, false, ARMRegType::ADDR);
                        auto srcOp = convertOperand(paramOp, func);
                        if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::ADDR) {
                            srcOp = ARMOperand::createRegister(srcOp.getValue(), srcOp.isStackPointer(), ARMRegType::ADDR);
                        }
                        movInst->addOperand(dstReg);
                        movInst->addOperand(srcOp);
                        armInsts.push_back(std::move(movInst));
                    }
                    // 2. 整数类型（wN）
                    else if (paramOp.getRegType() == MIR::VRegType::Integer && !isFloatConstant) {
                        Utils::Debug::info("[CALL] Integer param #" + std::to_string(paramRegIndex));
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        auto dstReg = ARMOperand::createRegister(paramRegIndex, false, ARMRegType::INT);
                        auto srcOp = convertOperand(paramOp, func);
                        if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::INT) {
                            srcOp = ARMOperand::createRegister(srcOp.getValue(), srcOp.isStackPointer(), ARMRegType::INT);
                        }
                        movInst->addOperand(dstReg);
                        movInst->addOperand(srcOp);
                        armInsts.push_back(std::move(movInst));
                    }
                    // 3. 浮点类型（sN）
                    else if (paramOp.getRegType() == MIR::VRegType::Float || isFloatConstant) {
                        Utils::Debug::info("[CALL] Float param #" + std::to_string(paramRegIndex));
                        if (isFloatConstant) {
                            // 浮点立即数先放临时整数寄存器
                            long imm = paramOp.getImmediate();
                            int tempRegNum = func->createTempVirtualRegister();
                            auto loadSeq = loadImmediate(imm, tempRegNum);
                            for (auto& inst : loadSeq) armInsts.push_back(std::move(inst));
        
                            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                            auto dstReg = ARMOperand::createRegister(paramRegIndex, false, ARMRegType::FLOAT);
                            auto srcReg = ARMOperand::createRegister(tempRegNum, false, ARMRegType::INT);
                            fmovInst->addOperand(dstReg);
                            fmovInst->addOperand(srcReg);
                            armInsts.push_back(std::move(fmovInst));
                        } else {
                            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                            auto dstReg = ARMOperand::createRegister(paramRegIndex, false, ARMRegType::FLOAT);
                            auto srcOp = convertOperand(paramOp, func);
                            if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::FLOAT) {
                                srcOp = ARMOperand::createRegister(srcOp.getValue(), srcOp.isStackPointer(), ARMRegType::FLOAT);
                            }
                            fmovInst->addOperand(dstReg);
                            fmovInst->addOperand(srcOp);
                            armInsts.push_back(std::move(fmovInst));
                        }
                    }
                }
            }
        
            // 超过 8 个的参数用栈传递
            for (size_t i = 9; i < mirInst->getNumOperands(); i++) {
                const auto& paramOp = mirInst->getOperand(i);
                int stackParamIndex = i - 9;
                int stackOffset = stackParamIndex * 8;
        
                Utils::Debug::info("[CALL] Stack param #" + std::to_string(i) +
                                   " -> SP+" + std::to_string(stackOffset));
        
                auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                auto srcOp = convertOperand(paramOp, func);
        
                // 保证类型匹配：Pointer 用 x 寄存器，Integer 用 w 寄存器
                if (paramOp.getRegType() == MIR::VRegType::Pointer &&
                    srcOp.isRegister() && srcOp.getRegType() != ARMRegType::ADDR) {
                    srcOp = ARMOperand::createRegister(srcOp.getValue(), srcOp.isStackPointer(), ARMRegType::ADDR);
                }
                else if (paramOp.getRegType() == MIR::VRegType::Integer &&
                         srcOp.isRegister() && srcOp.getRegType() != ARMRegType::INT) {
                    srcOp = ARMOperand::createRegister(srcOp.getValue(), srcOp.isStackPointer(), ARMRegType::INT);
                }
        
                auto dstMem = ARMOperand::createMemory(31, stackOffset);
                strInst->addOperand(srcOp);
                strInst->addOperand(dstMem);
                armInsts.push_back(std::move(strInst));
            }
        
            // BL 调用
            Utils::Debug::info("[CALL] Stack must be 16-byte aligned (ARM64 ABI)");
            auto blInst = std::make_unique<ARMInstruction>(ARMInstrType::BL);
            blInst->addOperand(convertOperand(mirInst->getOperand(0), func));
            armInsts.push_back(std::move(blInst));
        
            // 调用后回收栈空间
            if (numStackParams > 0) {
                int stackArgsSize = numStackParams * 8;
                if (stackArgsSize % 16 != 0)
                    stackArgsSize = (stackArgsSize + 15) & ~15;
        
                auto addSp = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addSp->addOperand(ARMOperand::createRegister(31, true)); // sp
                addSp->addOperand(ARMOperand::createRegister(31, true)); // sp
                addSp->addOperand(ARMOperand::createImmediate(stackArgsSize));
                armInsts.push_back(std::move(addSp));
            }
        
            break;
        }
        
        case MIR::MachineOpcode::RETURN: {
            // 返回指令
            
            // 首先检查是否有返回值
            if (mirInst->getNumOperands() >= 1) {
                // 处理返回值情况，需要将返回值移动到x0寄存器
                auto operand = mirInst->getOperand(0);
                
                // 确定返回值类型，以选择正确的寄存器宽度
                bool isIntegerReturn = (operand.getRegType() == MIR::VRegType::Integer);
                bool isFloatReturn = (operand.getRegType() == MIR::VRegType::Float);
                ARMRegType returnRegType = isIntegerReturn ? ARMRegType::INT : ARMRegType::ADDR;

                Utils::Debug::info(std::string("[RETURN] 返回值类型: ") +
                               (isIntegerReturn ? "整数(w0)" :
                                isFloatReturn ? "浮点(s->x0)" : "地址/其他(x0)"));
                
                // 内存值（变量引用）处理
                if (operand.isMemory()) {
                    // 变量地址可能在x19中（通过我们的ALLOCA处理）
                    // 或者在其他寄存器中
                    
                    // 创建临时虚拟寄存器，避免与返回值寄存器x0冲突
                    int tempReg = func->createTempVirtualRegister();
                    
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
                        } else if (VirtualRegisterManager::isMIRRegister(baseReg)) {
                            // 对于MIR虚拟寄存器，使用简单的映射策略
                            int relativeId = baseReg - VRegID::MIR_BASE;
                            baseReg = 19 + (relativeId % 2);
                            Utils::Debug::debug("返回值处理: 将虚拟寄存器" + VRegPrinter::formatVReg(baseReg) + "映射到变量寄存器x" + std::to_string(baseReg));
                        }
                    }
                    
                    // 从内存加载到x8，使用与返回值类型匹配的临时寄存器
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ARMOperand tempRegOp = ARMOperand::createRegister(tempReg, false, returnRegType);
                    ldrInst->addOperand(tempRegOp);
                    
                    // 直接使用计算好的baseReg，不再需要特殊处理
                    ldrInst->addOperand(ARMOperand::createMemory(baseReg, 0));
                    armInsts.push_back(std::move(ldrInst));
                    
                    // 从x8/w8移动到x0/w0，使用正确的寄存器类型
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    ARMOperand returnRegOp = ARMOperand::createRegister(0, false, returnRegType);
                    movInst->addOperand(returnRegOp); // x0/w0
                    movInst->addOperand(tempRegOp); // x8/w8
                    armInsts.push_back(std::move(movInst));
                } else if (operand.isVirtualRegister() || operand.isPhysicalRegister()) {
                    // 如果是寄存器，需要根据类型选择正确的移动指令
                    auto srcOp = convertOperand(operand, func);

                    if (isFloatReturn) {
                        // 浮点返回值：使用FMOV指令移动到浮点返回寄存器s0
                        Utils::Debug::info("[RETURN] 浮点寄存器到浮点返回寄存器s0移动");
                        auto fmovRet = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        ARMOperand returnRegOp = ARMOperand::createRegister(0, false, ARMRegType::FLOAT); // s0
                        fmovRet->addOperand(returnRegOp); // s0
                        fmovRet->addOperand(srcOp); // 浮点寄存器
                        armInsts.push_back(std::move(fmovRet));
                    } else {
                        // 整数或地址返回值：使用MOV指令
                        auto movRet = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        ARMOperand returnRegOp = ARMOperand::createRegister(0, false, returnRegType);
                        movRet->addOperand(returnRegOp); // x0/w0

                        // 确保源寄存器类型与返回类型匹配
                        if (srcOp.isRegister() && srcOp.getRegType() != returnRegType) {
                            srcOp = ARMOperand::createRegister(
                                srcOp.getValue(),
                                srcOp.isStackPointer(),
                                returnRegType
                            );
                        }
                        movRet->addOperand(srcOp);
                        armInsts.push_back(std::move(movRet));
                    }
                } else {
                    // 直接移动立即数或其他非寄存器、非内存值到x0/w0
                    if (isFloatReturn) {
                        // 浮点返回值：需要特殊处理，不能直接使用MOV指令
                        Utils::Debug::info("[RETURN] 浮点返回值，使用FMOV指令");

                        // 如果是浮点立即数，先转换为浮点寄存器
                        ARMOperand srcOp;
                        if (operand.isImmediate()) {
                            // 使用convertFloatOperand处理浮点立即数
                            srcOp = convertFloatOperand(operand, func, armInsts);
                        } else {
                            srcOp = convertOperand(operand, func);
                        }

                        // 使用FMOV指令将浮点值移动到s0寄存器
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        ARMOperand returnRegOp = ARMOperand::createRegister(0, false, ARMRegType::FLOAT); // s0
                        fmovInst->addOperand(returnRegOp); // s0
                        fmovInst->addOperand(srcOp);
                        armInsts.push_back(std::move(fmovInst));
                    } else {
                        // 整数或地址返回值：使用MOV指令
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        ARMOperand returnRegOp = ARMOperand::createRegister(0, false, returnRegType);
                        movInst->addOperand(returnRegOp); // x0/w0
                        movInst->addOperand(convertOperand(operand, func));
                        armInsts.push_back(std::move(movInst));
                    }
                }
            }
            
            // 添加ret指令
            auto retInst = std::make_unique<ARMInstruction>(ARMInstrType::RET);
            armInsts.push_back(std::move(retInst));
            
            break;
        }

        default:
            Utils::Debug::error("未处理的控制流指令: " + MIR::opcodeToString(mirInst->getOpcode()) +
                               " (指令应该在getInstructionCategory中被正确分类)");
            // 添加NOP指令作为占位符
            auto nopInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            armInsts.push_back(std::move(nopInst));
    }
    
    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectFloatInst(const MIR::MachineInstruction* mirInst,ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    Utils::Debug::info("[浮点指令选择] 处理浮点指令: " + MIR::opcodeToString(mirInst->getOpcode()));

    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::FADD: {
            // 浮点加法
            auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);

            // 添加操作数
            if (mirInst->getNumOperands() >= 3) {
                faddInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                faddInst->addOperand(convertFloatOperand(mirInst->getOperand(1),func,armInsts)); // 源寄存器1
                faddInst->addOperand(convertFloatOperand(mirInst->getOperand(2),func,armInsts)); // 源寄存器2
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
                fsubInst->addOperand(convertFloatOperand(mirInst->getOperand(1),func,armInsts)); // 源寄存器1
                fsubInst->addOperand(convertFloatOperand(mirInst->getOperand(2),func,armInsts)); // 源寄存器2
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
                fmulInst->addOperand(convertFloatOperand(mirInst->getOperand(1),func,armInsts)); // 源寄存器1
                fmulInst->addOperand(convertFloatOperand(mirInst->getOperand(2),func,armInsts)); // 源寄存器2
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
                fdivInst->addOperand(convertFloatOperand(mirInst->getOperand(1),func,armInsts)); // 源寄存器1
                fdivInst->addOperand(convertFloatOperand(mirInst->getOperand(2),func,armInsts)); // 源寄存器2
            }

            armInsts.push_back(std::move(fdivInst));
            break;
        }
        case MIR::MachineOpcode::FCMP: {
            // 浮点比较
            auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);

            // 添加操作数 - 使用convertFloatOperand正确处理浮点立即数
            if (mirInst->getNumOperands() >= 2) {
                fcmpInst->addOperand(convertFloatOperand(mirInst->getOperand(0),func,armInsts)); // 源寄存器1
                fcmpInst->addOperand(convertFloatOperand(mirInst->getOperand(1),func,armInsts)); // 源寄存器2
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
            // 整数转浮点 - 使用SCVTF指令
            Utils::Debug::info("[FCVT处理] 处理FCVT指令");
            if (mirInst->getNumOperands() >= 2) {
                auto dst = convertOperand(mirInst->getOperand(0),func); // 目标寄存器(浮点)
                const auto& srcOp = mirInst->getOperand(1); // 源操作数

                if (srcOp.isImmediate()) {
                    // 立即数转浮点：先加载立即数到整数寄存器，再转换
                    int64_t immValue = srcOp.getImmediate();
                    Utils::Debug::info("[FCVT处理] 处理立即数: " + std::to_string(immValue));

                    if (immValue == 0) {
                        // 特殊处理：0使用wzr寄存器转换
                        Utils::Debug::info("[FCVT处理] 立即数0，使用wzr寄存器转换");
                        auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                        scvtfInst->addOperand(dst);
                        scvtfInst->addOperand(ARMOperand::createRegister(31, false, ARMRegType::INT)); // wzr
                        armInsts.push_back(std::move(scvtfInst));
                    } else {
                        // 创建临时整数寄存器
                        int tempReg = func->createTempVirtualRegister();

                        // 加载立即数到临时整数寄存器
                        auto loadSeq = loadImmediate(immValue, tempReg);
                        for (auto& inst : loadSeq) {
                            armInsts.push_back(std::move(inst));
                        }

                        // 转换整数寄存器到浮点寄存器
                        auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                        scvtfInst->addOperand(dst);
                        scvtfInst->addOperand(ARMOperand::createRegister(tempReg, false, ARMRegType::INT));
                        armInsts.push_back(std::move(scvtfInst));
                    }
                } else {
                    // 寄存器转换
                    auto srcArmOp = convertOperand(srcOp,func);

                    // 如果源操作数是内存地址，需要先加载到临时整数寄存器
                    if (srcArmOp.isMemory()) {
                        Utils::Debug::info("[SCVTF] 源操作数是内存地址，先加载到临时整数寄存器");

                        // 创建临时整数寄存器
                        int tempIntReg = func->createTempVirtualRegister();

                        // 生成LDR指令加载整数值到临时寄存器
                        auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                        ldrInst->addOperand(ARMOperand::createRegister(tempIntReg, false, ARMRegType::INT));
                        ldrInst->addOperand(srcArmOp);
                        armInsts.push_back(std::move(ldrInst));

                        // 使用临时寄存器作为SCVTF的源操作数
                        srcArmOp = ARMOperand::createRegister(tempIntReg, false, ARMRegType::INT);
                    }

                    auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                    scvtfInst->addOperand(dst);
                    scvtfInst->addOperand(srcArmOp);
                    armInsts.push_back(std::move(scvtfInst));
                }
            }
            break;
        }
        case MIR::MachineOpcode::FCVTZS: {
            // 浮点转整数
            if (mirInst->getNumOperands() >= 2) {
                auto dstOp = convertOperand(mirInst->getOperand(0),func); // 目标寄存器
                auto srcOp = convertOperand(mirInst->getOperand(1),func); // 源操作数

                // 如果源操作数是内存地址，需要先加载到临时浮点寄存器
                if (srcOp.isMemory()) {
                    Utils::Debug::info("[FCVTZS] 源操作数是内存地址，先加载到临时浮点寄存器");

                    // 创建临时浮点寄存器
                    int tempFloatReg = func->createTempVirtualRegister();

                    // 生成LDR指令加载浮点值到临时寄存器
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT));
                    ldrInst->addOperand(srcOp);
                    armInsts.push_back(std::move(ldrInst));

                    // 使用临时寄存器作为FCVTZS的源操作数
                    srcOp = ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT);
                }

                auto vcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVTZS);
                vcvtInst->addOperand(dstOp);
                vcvtInst->addOperand(srcOp);
                armInsts.push_back(std::move(vcvtInst));
            }
            break;
        }
        case MIR::MachineOpcode::FABS: {
            // 浮点绝对值
            auto fabsInst = std::make_unique<ARMInstruction>(ARMInstrType::FABS);

            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fabsInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fabsInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器
            }

            armInsts.push_back(std::move(fabsInst));
            break;
        }
        case MIR::MachineOpcode::FNEG: {
            // 浮点取负
            auto fnegInst = std::make_unique<ARMInstruction>(ARMInstrType::FNEG);

            // 添加操作数
            if (mirInst->getNumOperands() >= 2) {
                fnegInst->addOperand(convertOperand(mirInst->getOperand(0),func)); // 目标寄存器
                fnegInst->addOperand(convertOperand(mirInst->getOperand(1),func)); // 源寄存器
            }

            armInsts.push_back(std::move(fnegInst));
            break;
        }
        default:
            Utils::Debug::error("未处理的浮点指令: " + MIR::opcodeToString(mirInst->getOpcode()) +
                               " (指令应该在getInstructionCategory中被正确分类)");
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

std::vector<std::unique_ptr<ARMInstruction>> 
ARMInstrSelect::loadImmediate(int64_t imm, int destReg, ARMRegType regType /* 新增参数 */) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    // 负数特殊处理
    if (imm == -1) {
        auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
        movnInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
        movnInst->addOperand(ARMOperand::createImmediate(0));
        armInsts.push_back(std::move(movnInst));
        return armInsts;
    }
    else if (imm < 0) {
        uint64_t abs_val = static_cast<uint64_t>(-imm - 1);
        if (abs_val < 0x10000) {
            auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
            movnInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
            movnInst->addOperand(ARMOperand::createImmediate(abs_val));
            armInsts.push_back(std::move(movnInst));
        } else {
            uint32_t value = static_cast<uint32_t>(abs_val);
            uint16_t low = value & 0xFFFF;
            uint16_t high = (value >> 16) & 0xFFFF;

            auto movnInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVN);
            movnInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
            movnInst->addOperand(ARMOperand::createImmediate(low));
            armInsts.push_back(std::move(movnInst));

            if (high != 0xFFFF) {
                auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
                movkInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
                movkInst->addOperand(ARMOperand::createImmediate(high));
                movkInst->setShift(16);
                armInsts.push_back(std::move(movkInst));
            }
        }
        return armInsts;
    }

    // 正数或零
    if (imm >= 0 && imm < 0x10000) {
        auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
        movzInst->addOperand(ARMOperand::createImmediate(imm));
        armInsts.push_back(std::move(movzInst));
    } else {
        uint32_t value = static_cast<uint32_t>(imm);
        uint16_t low = value & 0xFFFF;
        uint16_t high = (value >> 16) & 0xFFFF;

        auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
        movzInst->addOperand(ARMOperand::createImmediate(low));
        armInsts.push_back(std::move(movzInst));

        if (high != 0) {
            auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(destReg, false, regType));
            movkInst->addOperand(ARMOperand::createImmediate(high));
            movkInst->addOperand(ARMOperand::createImmediate(16));
            armInsts.push_back(std::move(movkInst));
        }
    }

    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::loadFloatBitPattern(uint32_t bitPattern, int destReg) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    Utils::Debug::info("[浮点位模式加载] 加载位模式: 0x" + std::to_string(bitPattern) + " 到寄存器 " + std::to_string(destReg));

    // 将32位位模式分解为两个16位部分
    uint16_t low16 = bitPattern & 0xFFFF;
    uint16_t high16 = (bitPattern >> 16) & 0xFFFF;

    // 使用MOVZ指令加载低16位
    auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
    movzInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::INT));
    movzInst->addOperand(ARMOperand::createImmediate(low16));
    armInsts.push_back(std::move(movzInst));

    // 如果高16位非零，使用MOVK指令加载高16位
    if (high16 != 0) {
        auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
        movkInst->addOperand(ARMOperand::createRegister(destReg, false, ARMRegType::INT));
        movkInst->addOperand(ARMOperand::createImmediate(high16));
        movkInst->addOperand(ARMOperand::createImmediate(16)); // 移位值
        armInsts.push_back(std::move(movkInst));
    }

    return armInsts;
}

ARMOperand ARMInstrSelect::convertFloatOperand(const MIR::MachineOperand& mirOp, ARMFunction* func, std::vector<std::unique_ptr<ARMInstruction>>& armInsts) {
    if (mirOp.isImmediate()) {
        // 浮点立即数需要特殊处理
        int64_t immValue = mirOp.getImmediate();

        Utils::Debug::info("[浮点立即数处理] 处理浮点立即数: " + std::to_string(immValue));

        if (immValue == 0) {
            // 特殊处理：浮点立即数0，生成临时浮点寄存器并使用scvtf转换
            Utils::Debug::info("[浮点立即数处理] 立即数0，生成浮点零寄存器");

            // 创建临时浮点寄存器
            int tempFloatReg = func->createTempVirtualRegister();

            // 使用scvtf指令将wzr转换为浮点0
            auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
            scvtfInst->addOperand(ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT));
            scvtfInst->addOperand(ARMOperand::createRegister(31, false, ARMRegType::INT)); // wzr
            armInsts.push_back(std::move(scvtfInst));

            return ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT);
        } else if (immValue >= 1 && immValue <= 0x0FFF) {
            // 小立即数，可以直接使用（但需要验证ARM64 FMOV是否支持）
            Utils::Debug::info("[浮点立即数处理] 小立即数，直接使用");
            return ARMOperand::createImmediate(immValue);
        } else {
            // 大立即数，需要通过整数寄存器加载
            Utils::Debug::info("[浮点立即数处理] 大立即数，通过整数寄存器加载");

            // 创建临时整数寄存器
            int tempIntReg = func->createTempVirtualRegister();

            // 加载浮点数位模式到临时整数寄存器
            auto loadSeq = loadFloatBitPattern(static_cast<uint32_t>(immValue), tempIntReg);
            for (auto& inst : loadSeq) {
                armInsts.push_back(std::move(inst));
            }

            // 创建临时浮点寄存器
            int tempFloatReg = func->createTempVirtualRegister();

            // 使用FMOV指令从整数寄存器移动到浮点寄存器
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            fmovInst->addOperand(ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT));
            fmovInst->addOperand(ARMOperand::createRegister(tempIntReg, false, ARMRegType::INT));
            armInsts.push_back(std::move(fmovInst));

            Utils::Debug::info("[浮点立即数处理] 生成临时浮点寄存器: " + std::to_string(tempFloatReg));
            return ARMOperand::createRegister(tempFloatReg, false, ARMRegType::FLOAT);
        }
    } else {
        // 非立即数，检查是否为虚拟寄存器
        if (mirOp.isVirtualRegister()) {
            // 直接转换虚拟寄存器，不会触发立即数加载
            int regNum = mirOp.getVirtualReg();
            ARMRegType regType = ARMRegType::FLOAT; // 浮点操作数应该是浮点寄存器
            if (mirOp.getRegType() == MIR::VRegType::Float) {
                regType = ARMRegType::FLOAT;
            } else if (mirOp.getRegType() == MIR::VRegType::Integer) {
                regType = ARMRegType::INT;
            }
            return ARMOperand::createRegister(regNum, false, regType);
        } else {
            // 其他类型，使用普通转换
            return convertOperand(mirOp, func);
        }
    }
}

} // namespace ARM
} // namespace Target