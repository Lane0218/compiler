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
#include "ARM.h"
#include "ARMInstructionSet.h"
#include "Debug.h"
#include "Register.h"
#include <algorithm>
#include <cassert>
#include <stdexcept>

namespace Target
{
namespace ARM
{
    ARMCondition ARMInstrSelect::getConditionFromOpcode(MIR::MachineOpcode opcode)
    {
        switch (opcode) {
            case MIR::MachineOpcode::CMP_EQ:
            case MIR::MachineOpcode::FCMP_EQ:
                return ARMCondition::EQ;
            case MIR::MachineOpcode::CMP_NE:
            case MIR::MachineOpcode::FCMP_NE:
                return ARMCondition::NE;
            case MIR::MachineOpcode::CMP_LT:
            case MIR::MachineOpcode::FCMP_LT:
                return ARMCondition::LT;
            case MIR::MachineOpcode::CMP_GT:
            case MIR::MachineOpcode::FCMP_GT:
                return ARMCondition::GT;
            case MIR::MachineOpcode::CMP_LE:
            case MIR::MachineOpcode::FCMP_LE:
                return ARMCondition::LE;
            case MIR::MachineOpcode::CMP_GE:
            case MIR::MachineOpcode::FCMP_GE:
                return ARMCondition::GE;
            default:
                return ARMCondition::LT; // 默认值
        }
    }

    std::unique_ptr<ARMModule> ARMInstrSelect::select(const MIR::MachineModule *module)
    {

        // 创建ARM模块
        auto armModule = std::make_unique<ARMModule>(module->getName());

        // 设置当前模块引用
        currentModule = armModule.get();

        // 清空映射表
        functionMap.clear();
        basicBlockMap.clear();

        // 处理全局变量
        for (const auto &globalVar : module->getGlobalVariables())
        {
            // 将MIR的VRegType转换为RegisterType
            RegisterType regType = static_cast<RegisterType>(globalVar->getRegType());

            auto armGlobalVar = std::make_unique<ARMGlobalVariable>(globalVar->getName(), globalVar->getSize(), regType);

            armGlobalVar->setConstant(globalVar->getConstant());
            armGlobalVar->setAlignment(globalVar->getAlignment());
            armGlobalVar->setInitialData(globalVar->getInitialData());

            armModule->addGlobalVariable(std::move(armGlobalVar));
        }

        // 处理函数
        for (const auto &func : module->getFunctions())
        {
            auto armFunc = selectFunction(func.get(), armModule.get());
            if (armFunc)
            {
                armModule->addFunction(std::move(armFunc));
            }
        }


        return armModule;
    }

    std::unique_ptr<ARMFunction> ARMInstrSelect::selectFunction(const MIR::MachineFunction *mirFunc, ARMModule *module)
    {


        // 创建ARM函数
        auto armFunc = std::make_unique<ARMFunction>(mirFunc->getName());
        armFunc->setParent(module);
        armFunc->setExternal(mirFunc->getExternal());
        armFunc->setStackFrameSize(mirFunc->getStackFrameSize());
        armFunc->argsNum = mirFunc->irArgs.size();

        // *** 新增：保存MIR函数引用供寄存器分配器使用 ***
        armFunc->setMIRFunction(mirFunc);

        // 将函数添加到映射表
        functionMap[mirFunc] = armFunc.get();

        // 如果是外部函数，不需要进一步处理
        if (mirFunc->getExternal())
        {
            return armFunc;
        }

        // 创建所有基本块，建立映射关系
        for (const auto &mirBB : mirFunc->getBasicBlocks())
        {
            auto armBB = std::make_unique<ARMBasicBlock>(mirFunc->getName() + "_" + mirBB->getName());
            armBB->setParent(armFunc.get());
            // 先保存指针，再添加到函数中
            auto *armBBPtr = armBB.get();
            basicBlockMap[mirBB.get()] = armBBPtr;
            armFunc->addBasicBlock(std::move(armBB));
        }

        // 处理每个基本块的指令
        for (const auto &mirBB : mirFunc->getBasicBlocks())
        {
            auto armBB = basicBlockMap[mirBB.get()];
            curBasicBlock = armBB;
            // 处理所有指令
            for (const auto &mirInst : mirBB->getInstructions())
            {
                auto armInsts = selectInstruction(mirInst.get(), armFunc.get());

                // 将生成的ARM指令添加到ARM基本块
                for (auto &armInst : armInsts)
                {
                    armBB->addInstruction(std::move(armInst));
                }
            }
        }

        // 建立控制流图
        for (const auto &mirBB : mirFunc->getBasicBlocks())
        {
            auto armBB = basicBlockMap[mirBB.get()];

            // 添加后继
            for (auto *succBB : mirBB->getSuccessors())
            {
                auto it = basicBlockMap.find(succBB);
                if (it != basicBlockMap.end())
                {
                    armBB->addSuccessor(it->second);
                    it->second->addPredecessor(armBB);
                }
            }
        }


        return armFunc;
    }

    ARMOperand ARMInstrSelect::convertOperand(const MIR::MachineOperand &mirOp, ARMFunction *func, bool alloca)
    {
    switch (mirOp.getType())
        {
        case MIR::OperandType::Register:
        {
            // 直接使用虚拟寄存器ID，不需要额外偏移
            int regNum = mirOp.getRegister();

            // 直接转换寄存器类型（MIR::VRegType 和 ARMRegType 都是 RegisterType 的别名）
            ARMRegType regType = static_cast<ARMRegType>(mirOp.getRegType());

            // 这样寄存器分配器就能直接查询到正确的类型
            if (RegisterManager::isMIRRegister(regNum))
            {
                // 对于MIR寄存器，需要在RegisterManager中记录ARM类型映射
                // 注意：这里我们需要扩展RegisterManager来支持MIR寄存器的ARM类型映射
                RegisterManager::setRegisterType(regNum, regType);
            }

            // 直接创建ARM操作数，栈指针的特殊处理由ARMOperand::createRegister内部完成
            auto armOpr = ARMOperand::createRegister(regNum, regType);
                        // auto armOpr = ARMOperand::createRegister(regNum, regType);
            if (func)
            {
                if (alloca)
                {
                    // 使用FrameIndex系统，这里只是标记为alloca
                    armOpr.setAlloca(true);
                }
                else if (func->isAllocaVReg(regNum))
                    armOpr.setAlloca(true);
            }
            return armOpr;
        }

        case MIR::OperandType::Immediate:
        {
            int64_t imm = mirOp.getImmediate();
            if (imm >= 0 && imm <= 4095)
                return ARMOperand::createImmediate(imm);
            else  // imm > 4095 或 imm < 0 (所有需要多指令加载的立即数)
            {
                // 处理所有大立即数（包括负数和超过12位的正数）
                int  tempRegNum = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(imm, tempRegNum, ARMRegType::INTEGER);
                for (auto &inst : loadSeq) {
                    curBasicBlock->addInstruction(std::move(inst));
                }
                return *tempRegOp;  // 返回共享的寄存器操作数
            }
            break;
        }
        case MIR::OperandType::FloatImmediate:
        {
            int64_t imm = mirOp.getImmediate();

            // 处理浮点立即数：先加载到整数寄存器，然后转移到浮点寄存器

            int tempIntRegNum = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER); // 32位整数寄存器
            int tempFloatRegNum = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::FLOAT); // 浮点寄存器

            // 先将浮点数位模式加载到整数寄存器
            auto [loadSeq, tempIntRegOp] = currentModule->loadLargeImmediate(static_cast<uint32_t>(imm), tempIntRegNum, ARMRegType::INTEGER);
            for (auto &inst : loadSeq)
            {
                curBasicBlock->addInstruction(std::move(inst));
            }

            // 然后使用fmov指令将整数寄存器内容移动到浮点寄存器
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            auto floatReg = ARMOperand::createRegister(tempFloatRegNum, ARMRegType::FLOAT);
            fmovInst->addOperand(floatReg);
            fmovInst->addOperand(*tempIntRegOp);  // 使用返回的寄存器操作数
            curBasicBlock->addInstruction(std::move(fmovInst));

            return floatReg;
        }
        case MIR::OperandType::MemoryAddress:
        {
            int regNum = mirOp.getMemoryBaseReg();
            int offset = mirOp.getMemoryOffset();

            auto armOpr = ARMOperand::createMemory(regNum, offset);
            if (func->isAllocaVReg(regNum))
                armOpr.setAlloca(true);
            return armOpr;
        }
        case MIR::OperandType::BasicBlockLabel:
        case MIR::OperandType::BasicBlock:
        {
            if (mirOp.getBasicBlock())
            {
                auto it = basicBlockMap.find(mirOp.getBasicBlock());
                if (it != basicBlockMap.end() && it->second)
                {
                    // 使用ARM基本块的名字作为标签
                    return ARMOperand::createLabel(it->second->getName());
                }
            }
            return ARMOperand::createLabel(".L_unknown");
        }
        case MIR::OperandType::GlobalSymbol:
        {
            // 全局符号，可能是全局变量或函数
            if (func && func->getParent())
            {
                ARMModule         *module = func->getParent();
                ARMGlobalVariable *globalVar = module->getGlobalVariable(mirOp.getSymbolName());
                if (globalVar)
                {
                    // 是全局变量，使用保存的类型信息
                    RegisterType regType = globalVar->getRegType();
                    ARMRegType armRegType = static_cast<ARMRegType>(regType);
                    return ARMOperand::createSymbol(mirOp.getSymbolName(), armRegType);
                }
            }

            // 不是全局变量，可能是函数符号，使用指针类型
            return ARMOperand::createSymbol(mirOp.getSymbolName(), ARMRegType::POINTER);
        }
        default:
            Utils::Debug::warn("未处理的MIR操作数类型: " + MIR::operandTypeToString(mirOp.getType()));
            return ARMOperand(); // 返回空操作数
        }
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectInstruction(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    switch (mirInst->getOpcode())
    {
    // 整数算术指令
    case MIR::MachineOpcode::ADD:
    case MIR::MachineOpcode::SUB:
    case MIR::MachineOpcode::MUL:
    case MIR::MachineOpcode::DIV:
    case MIR::MachineOpcode::MOD:
    case MIR::MachineOpcode::NEG:
    case MIR::MachineOpcode::NEGS:
    case MIR::MachineOpcode::AND:
    case MIR::MachineOpcode::OR:
    case MIR::MachineOpcode::XOR:
        return selectArithmeticInst(mirInst, func);

    // 位移指令
    case MIR::MachineOpcode::SHL:
    case MIR::MachineOpcode::SHR:
    case MIR::MachineOpcode::SAR:
        return selectShiftInst(mirInst, func);

    // 浮点算术指令
    case MIR::MachineOpcode::FADD:
    case MIR::MachineOpcode::FSUB:
    case MIR::MachineOpcode::FMUL:
    case MIR::MachineOpcode::FDIV:
        return selectFloatArithmeticInst(mirInst, func);

    // 数据移动指令
    case MIR::MachineOpcode::MOVE:
    case MIR::MachineOpcode::COPY:
    case MIR::MachineOpcode::FMOV:
        return selectMoveInst(mirInst, func);

    // 比较指令（整数和浮点）
    case MIR::MachineOpcode::CMP_EQ:
    case MIR::MachineOpcode::CMP_NE:
    case MIR::MachineOpcode::CMP_LT:
    case MIR::MachineOpcode::CMP_GT:
    case MIR::MachineOpcode::CMP_LE:
    case MIR::MachineOpcode::CMP_GE:
    case MIR::MachineOpcode::FCMP_EQ:
    case MIR::MachineOpcode::FCMP_NE:
    case MIR::MachineOpcode::FCMP_LT:
    case MIR::MachineOpcode::FCMP_GT:
    case MIR::MachineOpcode::FCMP_LE:
    case MIR::MachineOpcode::FCMP_GE:
        return selectCompareInst(mirInst, func);

    // 条件传输指令
    case MIR::MachineOpcode::CSNEG:
        return selectConditionalInst(mirInst, func);

    // 类型转换指令
    case MIR::MachineOpcode::FCVT:
    case MIR::MachineOpcode::FCVTZS:
    case MIR::MachineOpcode::FABS:
    case MIR::MachineOpcode::FNEG:
        return selectConversionInst(mirInst, func);

    // 内存指令
    case MIR::MachineOpcode::LOAD:
    case MIR::MachineOpcode::STORE:
    case MIR::MachineOpcode::ALLOCA:
    case MIR::MachineOpcode::ADRP:
    case MIR::MachineOpcode::ADRPL:
        return selectMemoryInst(mirInst, func);

    // 控制流指令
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
        return selectControlFlowInst(mirInst, func);

    // 未处理的指令
    case MIR::MachineOpcode::PHI:
    case MIR::MachineOpcode::SELECT:
    default:
        throw std::runtime_error("未处理的指令类型: " + MIR::opcodeToString(mirInst->getOpcode()));
    }
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectArithmeticInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::ADD:
    {
        // 创建ADD指令
        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            auto dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            auto src1 = convertOperand(mirInst->getOperand(1), func); // 源寄存器1
            auto src2 = convertOperand(mirInst->getOperand(2), func); // 源寄存器2或立即数

            // 检查是否为 "dst = 0 + immediate" 形式，可以优化为直接加载立即数
            if (src1.isImmediate() && src1.getValue() == 0 && src2.isImmediate())
            {
                // 直接加载立即数到目标寄存器
                int64_t imm = src2.getValue();
                auto [loadSeq, dstRegOp] = currentModule->loadLargeImmediate(imm, dst.getValue(), ARMRegType::INTEGER);
                for (auto &inst : loadSeq)
                {
                    armInsts.push_back(std::move(inst));
                }
                return armInsts;
            }

            // 检查是否为 "dst = reg + 0" 形式，可以优化为直接移动寄存器
            if (src2.isImmediate() && src2.getValue() == 0)
            {
                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                movInst->addOperand(dst);
                movInst->addOperand(src1);
                armInsts.push_back(std::move(movInst));
                return armInsts;
            }

            // 检查是否为 "dst = immediate + reg" 形式，调整操作数顺序
            if (src1.isImmediate() && !src2.isImmediate())
            {
                // 检查立即数是否超出ADD指令范围
                int64_t imm = src1.getValue();
                if ((imm >= 0 && imm <= 4095) || (imm < 0 && imm >= -4095))
                {
                    // 立即数在范围内，直接使用ADD指令
                    addInst->addOperand(dst);
                    addInst->addOperand(src2); // 寄存器作为第一个源操作数
                    addInst->addOperand(src1); // 立即数作为第二个源操作数
                    armInsts.push_back(std::move(addInst));
                }
                else
                {
                    // 立即数超出范围，使用loadLargeImmediate加载到临时寄存器
                    int tempReg = RegisterManager::allocateARMTempRegister(RegisterType::POINTER);
                    auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(imm, tempReg, ARMRegType::POINTER);
                    for (auto &inst : loadSeq) {
                        armInsts.push_back(std::move(inst));
                    }

                    addInst->addOperand(dst);
                    addInst->addOperand(src2);
                    addInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                    armInsts.push_back(std::move(addInst));
                }
            }
            else if (!src1.isImmediate() && src2.isImmediate())
            {
                // 检查立即数是否超出ADD指令范围
                int64_t imm = src2.getValue();
                if ((imm >= 0 && imm <= 4095) || (imm < 0 && imm >= -4095))
                {
                    // 立即数在范围内，直接使用ADD指令
                    addInst->addOperand(dst);
                    addInst->addOperand(src1);
                    addInst->addOperand(src2);
                    armInsts.push_back(std::move(addInst));
                }
                else
                {
                    // 立即数超出范围，使用loadLargeImmediate加载到临时寄存器
                    int tempReg = RegisterManager::allocateARMTempRegister(RegisterType::POINTER);
                    auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(imm, tempReg, ARMRegType::POINTER);
                    for (auto &inst : loadSeq) {
                        armInsts.push_back(std::move(inst));
                    }

                    addInst->addOperand(dst);
                    addInst->addOperand(src1);
                    addInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                    armInsts.push_back(std::move(addInst));
                }
            }
            else
            {
                // 正常的ADD指令（两个寄存器）
                addInst->addOperand(dst);
                addInst->addOperand(src1);
                addInst->addOperand(src2);
                armInsts.push_back(std::move(addInst));
            }
        }
        break;
    }
    case MIR::MachineOpcode::SUB:
    {
        // 获取操作数
        if (mirInst->getNumOperands() >= 3)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            const auto &op1 = mirInst->getOperand(1); // 源寄存器1
            const auto &op2 = mirInst->getOperand(2); // 源寄存器2或立即数

            // 检查是否为整数操作，如果是，强制使用32位寄存器
            bool isIntegerOp = false;
            if (op1.getRegType() == MIR::VRegType::INTEGER || op2.getRegType() == MIR::VRegType::INTEGER)
            {
                isIntegerOp = true;

            }

            // 对于整数操作，强制使用INT类型(w寄存器)
            if (isIntegerOp && dst.getRegType() != ARMRegType::INTEGER)
            {
                Utils::Debug::warn("[SUB指令] 目标寄存器类型不是INT，将强制转换为32位寄存器");
                dst = ARMOperand::createRegister(dst.getValue(), ARMRegType::INTEGER);
            }

            // 处理负数情形: "dst = 0 - src"，使用NEG指令
            if (op1.isImmediate() && op1.getImmediate() == 0)
            {
                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subInst->addOperand(dst);

                // 根据操作类型创建正确的零寄存器
                if (isIntegerOp)
                {
                    // 创建INT类型的零寄存器(wzr)
                    ARMOperand wzrOp = ARMOperand::createRegister(RegisterManager::getPhysicalRegister(31), ARMRegType::INTEGER);
                    subInst->addOperand(wzrOp);

                    // 确保第三个操作数也是INT类型
                    auto src2 = convertOperand(op2, func);
                    if (src2.getRegType() != ARMRegType::INTEGER)
                    {
                        src2 = ARMOperand::createRegister(src2.getValue(), ARMRegType::INTEGER);
                    }
                    subInst->addOperand(src2);
                }
                else
                {
                    // 创建ADDR类型的零寄存器(xzr)
                    subInst->addOperand(ARMOperand::createZeroRegister());
                    subInst->addOperand(convertOperand(op2, func));
                }


                armInsts.push_back(std::move(subInst));
            }
            // 处理寄存器减立即数形式: "dst = reg - immediate"
            else if (op2.isImmediate())
            {
                int64_t imm = op2.getImmediate();

                // 检查立即数是否超出SUB指令范围
                if (imm >= 0 && imm <= 4095)
                {
                    // 立即数在范围内，直接使用SUB指令
                    auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                    subInst->addOperand(dst); // 目标寄存器

                    // 将源寄存器1转换为ARM操作数
                    auto src1 = convertOperand(op1, func);
                    if (isIntegerOp && src1.getRegType() != ARMRegType::INTEGER)
                    {
                        src1 = ARMOperand::createRegister(src1.getValue(), ARMRegType::INTEGER);
                    }
                    subInst->addOperand(src1);

                    // 直接添加立即数操作数
                    subInst->addOperand(ARMOperand::createImmediate(imm));


                    armInsts.push_back(std::move(subInst));
                }
                else
                {
                    // 立即数超出范围，分解为MOV+ADD指令
                    // SUB dst, src1, #large_imm 等价于 ADD dst, src1, #(-large_imm)
                    auto src1 = convertOperand(op1, func);
                    if (isIntegerOp && src1.getRegType() != ARMRegType::INTEGER)
                    {
                        src1 = ARMOperand::createRegister(src1.getValue(), ARMRegType::INTEGER);
                    }

                    // 使用loadLargeImmediate加载(-imm)到临时寄存器
                    int tempReg = RegisterManager::allocateARMTempRegister(RegisterType::POINTER);
                    auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(-imm, tempReg, ARMRegType::POINTER);
                    for (auto &inst : loadSeq) {
                        armInsts.push_back(std::move(inst));
                    }

                    // ADD dst, src1, tempReg
                    auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                    addInst->addOperand(dst);
                    addInst->addOperand(src1);
                    addInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                    armInsts.push_back(std::move(addInst));


                }
            }
            else
            {
                // 正常的 SUB 指令
                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subInst->addOperand(dst); // 目标寄存器

                // 确保操作数类型一致，特别是对于整数操作
                if (isIntegerOp)
                {
                    // 检查第二操作数是否为立即数0，如果是则用wzr
                    if (op1.isImmediate() && op1.getImmediate() == 0)
                    {
                        // 直接创建INT类型的零寄存器(wzr)
                        ARMOperand wzrOp = ARMOperand::createRegister(RegisterManager::getPhysicalRegister(31), ARMRegType::INTEGER);
                        subInst->addOperand(wzrOp);
                    }
                    else
                    {
                        auto src1 = convertOperand(op1, func);
                        if (src1.getRegType() != ARMRegType::INTEGER)
                        {
                            src1 = ARMOperand::createRegister(src1.getValue(), ARMRegType::INTEGER);
                        }
                        subInst->addOperand(src1);
                    }

                    // 同样处理第三个操作数
                    auto src2 = convertOperand(op2, func);
                    if (src2.getRegType() != ARMRegType::INTEGER)
                    {
                        src2 = ARMOperand::createRegister(src2.getValue(), ARMRegType::INTEGER);
                    }
                    subInst->addOperand(src2);
                }
                else
                {
                    // 检查第二操作数是否为立即数0，如果是则用xzr
                    if (op1.isImmediate() && op1.getImmediate() == 0)
                    {
                        // 创建ADDR类型的零寄存器(xzr)
                        subInst->addOperand(ARMOperand::createZeroRegister());
                    }
                    else
                    {
                        subInst->addOperand(convertOperand(op1, func));
                    }
                    subInst->addOperand(convertOperand(op2, func)); // 源寄存器2或立即数
                }


                armInsts.push_back(std::move(subInst));
            }
        }
        break;
    }
    case MIR::MachineOpcode::MUL:
    {
        // 创建MUL指令
        auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            auto        src1 = convertOperand(mirInst->getOperand(1), func); // 源寄存器1
            const auto &op2 = mirInst->getOperand(2); // 源寄存器2或立即数

            mulInst->addOperand(dst);
            mulInst->addOperand(src1);

            // 检查第三个操作数是否为立即数
            if (op2.isImmediate())
            {
                // ARM64 MUL指令不支持立即数，需要先加载到寄存器（32位整数）
                int     tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER); // 创建临时虚拟寄存器
                int64_t immValue = op2.getImmediate();


                // 使用loadImmediate函数加载立即数到临时寄存器
                auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(immValue, tempReg, ARMRegType::INTEGER);
                for (auto &inst : loadSeq)
                {
                    armInsts.push_back(std::move(inst));
                }

                // 使用临时寄存器作为第三个操作数 - 使用返回的寄存器操作数
                mulInst->addOperand(*tempRegOp);


            }
            else
            {
                // 第三个操作数是寄存器，直接使用
                mulInst->addOperand(convertOperand(op2, func));
            }
        }

        armInsts.push_back(std::move(mulInst));
        break;
    }
    case MIR::MachineOpcode::DIV:
    {
        // 检查是否可以优化为右移指令 (除法转右移优化)
        bool optimizedToShift = false;

        if (mirInst->getNumOperands() >= 3)
        {
            const auto& divisorOp = mirInst->getOperand(2);

            // 检查除数是否是2的幂的立即数
            if (divisorOp.isImmediate())
            {
                int divisor = divisorOp.getImmediate();
                if (divisor > 0 && (divisor & (divisor - 1)) == 0) // 检查是否是2的幂
                {
                    // 计算右移位数 (log2)
                    int shiftAmount = 0;
                    int temp = divisor;
                    while (temp > 1) {
                        temp >>= 1;
                        shiftAmount++;
                    }

                    // 使用MOV指令配合算术右移 (ASR) 替代除法
                    // ARM语法: MOV dst, src, ASR #shift_amount
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    movInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
                    movInst->addOperand(ARMOperand::createShiftedRegister(
                        convertOperand(mirInst->getOperand(1), func).getValue(), // 源寄存器编号
                        shiftAmount,  // 移位量
                        1             // 移位类型：1 = ASR (算术右移)
                    ));

                    armInsts.push_back(std::move(movInst));
                    optimizedToShift = true;

                }
            }
        }

        // 如果没有优化为右移，则使用标准的除法指令
        if (!optimizedToShift)
        {
            auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);

            // 添加操作数
            if (mirInst->getNumOperands() >= 3)
            {
                divInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
                divInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器1
                divInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 源寄存器2
            }

            armInsts.push_back(std::move(divInst));
        }
        break;
    }
    case MIR::MachineOpcode::MOD:
    {
        // ARM没有直接的MOD指令，使用优化的实现避免除法指令
        // 优先使用位运算优化，回退到除法实现

        if (mirInst->getNumOperands() >= 3)
        {
            const auto &dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            const auto &src1 = convertOperand(mirInst->getOperand(1), func); // 被除数
            const auto &src2 = convertOperand(mirInst->getOperand(2), func); // 除数

            bool optimized = false;

            // 优化：对于2的幂次方，使用位运算 (x % 2^n = x & (2^n - 1))
            if (src2.isImmediate())
            {
                int divisor = src2.getValue();
                if (divisor > 0 && (divisor & (divisor - 1)) == 0) // 检查是否是2的幂
                {
                    int mask = divisor - 1;

                    // 简化实现：对于正数直接使用位运算，对于负数使用除法
                    // 这样可以避免复杂的条件逻辑，同时仍然优化了常见的正数情况

                    if (mask <= 0xFFF) // ARM64立即数限制
                    {
                        // 分配临时寄存器
                        int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                        // 检查src1是否为负数
                        auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);
                        cmpInst->addOperand(src1);
                        cmpInst->addOperand(ARMOperand::createImmediate(0));
                        armInsts.push_back(std::move(cmpInst));

                        // 如果为正数，使用位运算：temp = src1 & mask
                        auto andInst = std::make_unique<ARMInstruction>(ARMInstrType::AND);
                        andInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::INTEGER));
                        andInst->addOperand(src1);
                        andInst->addOperand(ARMOperand::createImmediate(mask));
                        armInsts.push_back(std::move(andInst));

                        // 如果为负数，使用除法：计算 src1 - (src1/divisor)*divisor
                        // 先计算除法结果
                        int tempReg2 = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);
                        auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
                        divInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER));
                        divInst->addOperand(src1);
                        divInst->addOperand(src2);
                        armInsts.push_back(std::move(divInst));

                        // 乘法：tempReg2 = tempReg2 * divisor
                        auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
                        mulInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER));
                        mulInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER));
                        mulInst->addOperand(src2);
                        armInsts.push_back(std::move(mulInst));

                        // 减法：tempReg2 = src1 - tempReg2
                        auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                        subInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER));
                        subInst->addOperand(src1);
                        subInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER));
                        armInsts.push_back(std::move(subInst));

                        // 条件选择：如果src1 >= 0，选择位运算结果，否则选择除法结果
                        auto cselInst = std::make_unique<ARMInstruction>(ARMInstrType::CSEL);
                        cselInst->addOperand(dst);
                        cselInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::INTEGER)); // 位运算结果
                        cselInst->addOperand(ARMOperand::createRegister(tempReg2, ARMRegType::INTEGER)); // 除法结果
                        cselInst->addOperand(ARMOperand::createCondition(ARMCondition::GE)); // Greater or Equal
                        armInsts.push_back(std::move(cselInst));

                        optimized = true;
                    }
                }
            }

            // 如果没有优化，使用传统的除法方法
            if (!optimized)
            {
                // 使用SDIV和MUL+SUB实现（保持原有逻辑作为回退）
                // 步骤1：tmp = src1 / src2
                auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
                divInst->addOperand(dst); // dst作为临时结果
                divInst->addOperand(src1);
                divInst->addOperand(src2);
                armInsts.push_back(std::move(divInst));

                // 步骤2：tmp = tmp * src2
                auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
                mulInst->addOperand(dst); // dst作为临时结果
                mulInst->addOperand(dst); // 乘数1 (临时值)
                mulInst->addOperand(src2); // 乘数2
                armInsts.push_back(std::move(mulInst));

                // 步骤3：dst = src1 - tmp
                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subInst->addOperand(dst); // 结果
                subInst->addOperand(src1); // 被减数
                subInst->addOperand(dst); // 减数 (临时值)
                armInsts.push_back(std::move(subInst));
            }
        }
        break;
    }
    case MIR::MachineOpcode::NEG:
    {
        // 取负指令 - 需要区分整数取负和浮点取负
        if (mirInst->getNumOperands() >= 2)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            const auto &srcOp = mirInst->getOperand(1); // 源操作数

            // 检查是否为浮点取负
            bool isFloatNeg = (dst.getRegType() == ARMRegType::FLOAT) || (srcOp.getRegType() == MIR::VRegType::FLOAT);

            if (isFloatNeg)
            {
                // 浮点取负，使用FNEG指令
                auto fnegInst = std::make_unique<ARMInstruction>(ARMInstrType::FNEG);
                fnegInst->addOperand(dst);
                fnegInst->addOperand(convertOperand(srcOp, func));
                armInsts.push_back(std::move(fnegInst));
            }
            else
            {
                // 整数取负，使用NEG指令
                auto negInst = std::make_unique<ARMInstruction>(ARMInstrType::NEG);
                negInst->addOperand(dst);
                negInst->addOperand(convertOperand(srcOp, func));
                armInsts.push_back(std::move(negInst));
            }
        }
        break;
    }
    case MIR::MachineOpcode::NEGS:
    {
        // 取负并设置标志位指令
        if (mirInst->getNumOperands() >= 2)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            const auto &srcOp = mirInst->getOperand(1); // 源操作数

            // NEGS只支持整数操作
            auto negsInst = std::make_unique<ARMInstruction>(ARMInstrType::NEGS);
            negsInst->addOperand(dst);
            negsInst->addOperand(convertOperand(srcOp, func));
            armInsts.push_back(std::move(negsInst));
        }
        break;
    }

    case MIR::MachineOpcode::AND:
    {
        if (mirInst->getNumOperands() >= 3)
        {
            const auto &dst = convertOperand(mirInst->getOperand(0), func);
            const auto &src1 = convertOperand(mirInst->getOperand(1), func);
            const auto &src2 = convertOperand(mirInst->getOperand(2), func);

            auto andInst = std::make_unique<ARMInstruction>(ARMInstrType::AND);
            andInst->addOperand(dst);
            andInst->addOperand(src1);
            andInst->addOperand(src2);
            armInsts.push_back(std::move(andInst));
        }
        break;
    }

    case MIR::MachineOpcode::OR:
    {
        if (mirInst->getNumOperands() >= 3)
        {
            const auto &dst = convertOperand(mirInst->getOperand(0), func);
            const auto &src1 = convertOperand(mirInst->getOperand(1), func);
            const auto &src2 = convertOperand(mirInst->getOperand(2), func);

            auto orInst = std::make_unique<ARMInstruction>(ARMInstrType::ORR);
            orInst->addOperand(dst);
            orInst->addOperand(src1);
            orInst->addOperand(src2);
            armInsts.push_back(std::move(orInst));
        }
        break;
    }

    case MIR::MachineOpcode::XOR:
    {
        if (mirInst->getNumOperands() >= 3)
        {
            const auto &dst = convertOperand(mirInst->getOperand(0), func);
            const auto &src1 = convertOperand(mirInst->getOperand(1), func);
            const auto &src2 = convertOperand(mirInst->getOperand(2), func);

            auto xorInst = std::make_unique<ARMInstruction>(ARMInstrType::EOR);
            xorInst->addOperand(dst);
            xorInst->addOperand(src1);
            xorInst->addOperand(src2);
            armInsts.push_back(std::move(xorInst));
        }
        break;
    }

    default:
        throw std::runtime_error("未处理的算术指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectShiftInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::SHL:
    {
        // 逻辑左移指令
        auto lslInst = std::make_unique<ARMInstruction>(ARMInstrType::LSL);

        if (mirInst->getNumOperands() >= 3) {
            lslInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            lslInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器
            lslInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 移位量
        }

        armInsts.push_back(std::move(lslInst));
        break;
    }

    case MIR::MachineOpcode::SHR:
    {
        // 逻辑右移指令
        auto lsrInst = std::make_unique<ARMInstruction>(ARMInstrType::LSR);

        if (mirInst->getNumOperands() >= 3) {
            lsrInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            lsrInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器
            lsrInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 移位量
        }

        armInsts.push_back(std::move(lsrInst));
        break;
    }

    case MIR::MachineOpcode::SAR:
    {
        // 算术右移指令
        auto asrInst = std::make_unique<ARMInstruction>(ARMInstrType::ASR);

        if (mirInst->getNumOperands() >= 3) {
            asrInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            asrInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器
            asrInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 移位量
        }

        armInsts.push_back(std::move(asrInst));
        break;
    }

    default:
        throw std::runtime_error("未处理的位移指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectMemoryInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
        case MIR::MachineOpcode::ALLOCA: {
            auto dstOp = convertOperand(mirInst->getOperand(0), func, 1);
            int vreg = dstOp.getValue();
        
            int allocSize = 4;
            if (mirInst->getOperand(1).isImmediate())
                allocSize = mirInst->getOperand(1).getImmediate();
        
            int frameIndex = func->createFrameIndex(vreg, allocSize);
            ARMModule* module = static_cast<ARMModule*>(func->getParent());
            //int estOff = module->estimateFrameIndexOffset(func, frameIndex);
        
            // 直接生成 SUB dst, x29, #offset
            //栈布局原因
            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
            subInst->addOperand(dstOp);
            auto fpOperand = ARMOperand::createRegister(
                RegisterManager::getFramePointerRegister(),
                ARMRegType::POINTER
            );
            subInst->addOperand(fpOperand); // FP
            subInst->addOperand(ARMOperand::createFIOPerand(frameIndex)); // 占位符
            armInsts.push_back(std::move(subInst));
            break;
        }
        
        
    case MIR::MachineOpcode::LOAD:
    {
        // 检查是否是从全局变量加载
        bool isGlobalVarLoad = false;
        if (mirInst->getNumOperands() >= 2 && mirInst->getOperand(1).isGlobal())
        {
            isGlobalVarLoad = true;

            // 获取目标寄存器和全局变量信息
            auto dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            auto globalVar = convertOperand(mirInst->getOperand(1), func); // 全局变量符号

            // 从全局变量信息获取正确的寄存器类型
            ARMRegType dstRegType;
            if (func && func->getParent())
            {
                ARMModule *module = func->getParent();
                ARMGlobalVariable *armGlobalVar = module->getGlobalVariable(globalVar.getSymbolName());
                if (armGlobalVar)
                {
                    RegisterType regType = armGlobalVar->getRegType();
                    dstRegType = static_cast<ARMRegType>(regType);
                }
                else
                {
                    Utils::Debug::error("无法找到全局变量的类型信息: " + globalVar.getSymbolName());
                    return {}; // 返回空的指令向量
                }
            }
            else
            {
                Utils::Debug::error("无法获取模块信息来查找全局变量类型");
                return {}; // 返回空的指令向量
            }

            // 更新目标寄存器的类型
            dst.setRegType(dstRegType);

            // 1. 先加载全局变量地址到临时寄存器 - 页面地址（64位地址）
            int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER); // 创建临时虚拟寄存器

            // 创建ADRP指令加载页地址
            auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
            auto tempRegOp = ARMOperand::createRegister(tempReg, ARMRegType::POINTER);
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
        }
        else
        {
            // 普通内存加载
            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);

            // 添加目标寄存器和内存操作数
            if (mirInst->getNumOperands() >= 2)
            {
                auto dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
                auto src = convertOperand(mirInst->getOperand(1), func); // 内存地址

                // 检查内存操作数的偏移量是否超出ARM64立即数范围
                if (src.isMemory())
                {
                    int offset = src.getOffset();
                    // ARM64 LDR指令的偏移量范围：-256到+252（4字节对齐）
                    if (offset < -256 || offset > 252 || (offset % 4 != 0))
                    {
                        // 偏移量超出范围，需要分解为基址+偏移量（64位地址计算）
                        int baseReg = src.getValue();
                        int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER);

                        // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                        if (offset >= -4095 && offset <= 4095)
                        {
                            if (offset >= 0)
                            {
                                auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createImmediate(offset));
                                armInsts.push_back(std::move(addInst));
                            }
                            else
                            {
                                auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                                subInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                                subInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                                subInst->addOperand(ARMOperand::createImmediate(-offset));
                                armInsts.push_back(std::move(subInst));
                            }
                        }
                        else
                        {
                            int offsetTempReg = RegisterManager::allocateARMTempRegister(RegisterType::POINTER);
                            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                            movInst->addOperand(ARMOperand::createRegister(offsetTempReg, ARMRegType::POINTER));
                            movInst->addOperand(ARMOperand::createImmediate(offset));
                            armInsts.push_back(std::move(movInst));

                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createRegister(offsetTempReg, ARMRegType::POINTER));
                            armInsts.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        src = ARMOperand::createMemory(tempReg, 0);

                    }
                }

                ldrInst->addOperand(dst);
                ldrInst->addOperand(src);
            }

            armInsts.push_back(std::move(ldrInst));
        }
        break;
    }
    case MIR::MachineOpcode::STORE:
    {
        // 普通内存存储
        auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);

        // 添加源寄存器和目标内存地址
        if (mirInst->getNumOperands() >= 2)
        {
            auto src = convertOperand(mirInst->getOperand(0), func); // 源寄存器
            auto dst = convertOperand(mirInst->getOperand(1), func); // 目标内存地址

            // 检查目标内存操作数的偏移量是否超出ARM64立即数范围
            if (dst.isMemory())
            {
                int offset = dst.getOffset();
                // ARM64 STR指令的偏移量范围：-256到+252（4字节对齐）
                if (offset < -256 || offset > 252 || (offset % 4 != 0))
                {
                    // 偏移量超出范围，需要分解为基址+偏移量（64位地址计算）
                    int baseReg = dst.getValue();
                    int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER);

                    // 1. 计算新的基址：ADD tempReg, baseReg, #offset
                    if (offset >= -4095 && offset <= 4095)
                    {
                        if (offset >= 0)
                        {
                            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                            addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                            addInst->addOperand(ARMOperand::createImmediate(offset));
                            armInsts.push_back(std::move(addInst));
                        }
                        else
                        {
                            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                            subInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                            subInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                            subInst->addOperand(ARMOperand::createImmediate(-offset));
                            armInsts.push_back(std::move(subInst));
                        }
                    }
                    else
                    {
                        int offsetTempReg = RegisterManager::allocateARMTempRegister(RegisterType::POINTER);
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                        movInst->addOperand(ARMOperand::createRegister(offsetTempReg, ARMRegType::POINTER));
                        movInst->addOperand(ARMOperand::createImmediate(offset));
                        armInsts.push_back(std::move(movInst));

                        auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                        addInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::POINTER));
                        addInst->addOperand(ARMOperand::createRegister(baseReg, ARMRegType::POINTER));
                        addInst->addOperand(ARMOperand::createRegister(offsetTempReg, ARMRegType::POINTER));
                        armInsts.push_back(std::move(addInst));
                    }

                    // 2. 使用新的基址寄存器，偏移量为0
                    dst = ARMOperand::createMemory(tempReg, 0);

                }
            }

            if (src.isImmediate())
            {
                // 为立即数创建临时寄存器，确保与内存地址寄存器类型不同以避免冲突
                // 立即数使用INTEGER类型，内存地址基址寄存器通常是POINTER类型
                int     immTempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);
                int64_t immValue = src.getValue();

                // 使用loadLargeImmediate加载立即数到寄存器
                auto [loadSeq, immDestRegOp] = currentModule->loadLargeImmediate(immValue, immTempReg, ARMRegType::INTEGER);
                for (auto &inst : loadSeq) {
                    armInsts.push_back(std::move(inst));
                }
                strInst->addOperand(*immDestRegOp);  // 使用返回的寄存器操作数
            }
            else
            {
                // 检查源操作数是否为内存类型，如果是则需要先加载到寄存器
                if (src.isMemory())
                {
                    // 源操作数是内存地址，需要先加载到临时寄存器（32位整数）
                    int  tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);
                    auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::INTEGER));
                    ldrInst->addOperand(src);
                    armInsts.push_back(std::move(ldrInst));

                    // 使用临时寄存器作为STR的源操作数
                    strInst->addOperand(ARMOperand::createRegister(tempReg, ARMRegType::INTEGER));
                }
                else
                {
                    strInst->addOperand(src);
                }
            }
            strInst->addOperand(dst);
        }

        armInsts.push_back(std::move(strInst));
        break;
    }
    case MIR::MachineOpcode::ADRP:
    {
        auto src = convertOperand(mirInst->getOperand(0), func); // 源操作数
        auto globalVar = convertOperand(mirInst->getOperand(1), func); // 全局变量符号
        auto adrpInst = std::make_unique<ARMInstruction>(ARMInstrType::ADRP);
        adrpInst->addOperand(src);
        adrpInst->addOperand(ARMOperand::createSymbol(globalVar.getSymbolName()));
        armInsts.push_back(std::move(adrpInst));
        break;
    }
    case MIR::MachineOpcode::ADRPL:
    {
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
        throw std::runtime_error("未处理的内存指令类型: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectControlFlowInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::BRANCH_COND:
    {
        // 条件分支指令：需要先比较，然后根据条件跳转
        if (mirInst->getNumOperands() >= 4)
        { // 现在至少有4个操作数：条件类型、条件值、真分支、假分支
            // 条件类型操作数（我们修改后的第一个操作数）
            auto condTypeOp = mirInst->getOperand(0);
            // 条件值操作数（现在是第二个操作数）
            auto condition = mirInst->getOperand(1);
            // 真分支目标
            auto trueTarget = mirInst->getOperand(2);
            // 假分支目标
            auto falseTarget = mirInst->getOperand(3);



            // 根据比较类型确定使用什么条件码
            ARMCondition armCond = ARMCondition::EQ; // 默认条件是相等

            // 获取条件类型（现在条件类型总是立即数）
            if (condTypeOp.isImmediate())
            {
                int condType = condTypeOp.getImmediate();


                switch (condType)
                {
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
            }
            else
            {
                // 条件类型应该总是立即数，如果不是，这是一个错误
                Utils::Debug::error("条件类型不是立即数！使用默认的NE条件码");
                armCond = ARMCondition::NE;
            }

            // 检查条件值是否为常量
            if (condition.isImmediate())
            {
                int condValue = condition.getImmediate();
        

                // 转换为ARM操作数
                auto armTrueTarget = convertOperand(trueTarget, func);
                auto armFalseTarget = convertOperand(falseTarget, func);

                // 如果条件值为常量，直接生成无条件跳转
                if (condValue != 0)
                {
                    // 条件为真，直接跳转到真分支
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armTrueTarget);
                    armInsts.push_back(std::move(uncondBranchInst));

                }
                else
                {
                    // 条件为假，直接跳转到假分支
                    auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
                    uncondBranchInst->addOperand(armFalseTarget);
                    armInsts.push_back(std::move(uncondBranchInst));

                }
                break; // 处理完成，退出
            }

            // 转换为ARM操作数
            auto armTrueTarget = convertOperand(trueTarget, func);
            auto armFalseTarget = convertOperand(falseTarget, func);

            // 基于寄存器值的条件分支处理
            // 使用CBNZ检查条件寄存器是否非零（即条件是否为真）
            auto armCondition = convertOperand(condition, func);

            auto condBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::CBNZ);
            condBranchInst->addOperand(armCondition);     // 条件寄存器
            condBranchInst->addOperand(armTrueTarget);    // 条件为真时跳转的目标
            armInsts.push_back(std::move(condBranchInst));

            // 创建无条件分支到假分支（条件为假时执行）
            auto uncondBranchInst = std::make_unique<ARMInstruction>(ARMInstrType::B);
            uncondBranchInst->addOperand(armFalseTarget);
            armInsts.push_back(std::move(uncondBranchInst));
        }
        else
        {
            Utils::Debug::error("条件分支指令的操作数数量不足，需要至少4个操作数");
        }
        break;
    }
    case MIR::MachineOpcode::BRANCH:
    {
        // 无条件分支
        auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);

        // 添加目标操作数
        if (mirInst->getNumOperands() >= 1)
        {
            bInst->addOperand(convertOperand(mirInst->getOperand(0), func));
        }

        armInsts.push_back(std::move(bInst));
        break;
    }
    case MIR::MachineOpcode::JUMP:
    {
        // JUMP与BRANCH在ARM中实现相同，都是使用B指令
        auto bInst = std::make_unique<ARMInstruction>(ARMInstrType::B);

        // 添加目标操作数
        if (mirInst->getNumOperands() >= 1)
        {
            bInst->addOperand(convertOperand(mirInst->getOperand(0), func));
        }

        armInsts.push_back(std::move(bInst));
        break;
    }
    case MIR::MachineOpcode::CALL:
    {
        // 预先计算需要多少栈空间
        // ARM64 ABI: 整数参数和浮点参数分别计数，各自最多8个寄存器
        int intParamCount = 0;
        int floatParamCount = 0;
        int stackParamCount = 0;

        // 统计各类型参数数量
        for (size_t i = 1; i < mirInst->getNumOperands(); i++) {
            const auto &paramOp = mirInst->getOperand(i);
            bool isFloatConstant = (paramOp.getType() == MIR::OperandType::FloatImmediate);

            if (paramOp.getRegType() == MIR::VRegType::FLOAT || isFloatConstant) {
                if (floatParamCount < 8) {
                    floatParamCount++;
                } else {
                    stackParamCount++;
                }
            } else {
                // 整数和指针参数都使用整数寄存器
                if (intParamCount < 8) {
                    intParamCount++;
                } else {
                    stackParamCount++;
                }
            }
        }

        // 如果有栈上传参，先分配栈空间（16字节对齐）
        if (stackParamCount > 0) {
            int stackArgsSize = stackParamCount * 8;//8Bytes
            if (stackArgsSize % 16 != 0)
                stackArgsSize = (stackArgsSize + 15) & ~15;

            int sp = RegisterManager::getStackPointer();

            // 检查栈大小是否超出SUB指令的立即数范围
            if (stackArgsSize >= 0 && stackArgsSize <= 4095) {
                // 栈大小在范围内，直接使用SUB指令
                auto subSp = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                subSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                subSp->addOperand(ARMOperand::createImmediate(stackArgsSize));
                armInsts.push_back(std::move(subSp));
            } else {
                // 栈大小超出范围，使用临时寄存器
                int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER);

                // 1. 加载栈大小到临时寄存器
                auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(stackArgsSize, tempReg, ARMRegType::POINTER);
                for (auto &inst : loadSeq) {
                    armInsts.push_back(std::move(inst));
                }

                // 2. SUB sp, sp, tempReg
                auto subSp = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                subSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                subSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                subSp->addOperand(*tempRegOp); // 使用返回的寄存器操作数
                armInsts.push_back(std::move(subSp));

            }
        }
        // 处理函数调用参数，确保参数使用正确的寄存器类型
        // ARM64 ABI: 整数参数和浮点参数分别计数，但栈参数按原始参数顺序排列
        int intRegIndex = 0;    // 整数参数寄存器计数器 (x0-x7)
        int floatRegIndex = 0;  // 浮点参数寄存器计数器 (s0-s7)

        // *** 调试信息：输出CALL指令的基本信息 ***
        Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
            "Processing CALL instruction with " + std::to_string(mirInst->getNumOperands()) + " operands");

        // *** 新增：为当前函数调用创建参数信息 ***
        MIR::MachineFunction::CallArgumentInfo currentCall;

        // 第一遍：处理寄存器参数
        for (size_t i = 1; i < mirInst->getNumOperands(); i++)
        {
            const auto &paramOp = mirInst->getOperand(i);
            bool isFloatConstant = (paramOp.getType() == MIR::OperandType::FloatImmediate);

            // *** 调试信息：输出每个参数的详细信息 ***
            std::string paramInfo = "Parameter " + std::to_string(i-1) + ": ";
            paramInfo += "Type=" + std::to_string(static_cast<int>(paramOp.getType()));
            paramInfo += ", RegType=" + std::to_string(static_cast<int>(paramOp.getRegType()));
            paramInfo += ", IsFloatConstant=" + std::string(isFloatConstant ? "true" : "false");
            if (paramOp.getType() == MIR::OperandType::Immediate) {
                paramInfo += ", Value=" + std::to_string(paramOp.getImmediate());
            }
            Utils::Debug::debug(Utils::DebugCategory::INST_SEL, paramInfo);

            // 检查参数是否为整数类型，需要使用w寄存器
            if (paramOp.getRegType() == MIR::VRegType::INTEGER && !isFloatConstant)
            {
                Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
                    "Parameter " + std::to_string(i-1) + " matched INTEGER branch");

                if (intRegIndex < 8) {
                    Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
                        "Creating integer parameter vreg for X" + std::to_string(intRegIndex));

                    // *** 修改：使用虚拟寄存器代替物理寄存器 ***
                    // 创建参数传递虚拟寄存器，将被预着色到对应的参数寄存器
                    int paramVReg = RegisterManager::allocateMIRRegister(RegisterType::INTEGER);

                    // 将参数传递虚拟寄存器记录到当前函数调用中（用于预着色）
                    currentCall.argumentVRegs.push_back(paramVReg);

                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    auto dstReg = ARMOperand::createRegister(paramVReg, ARMRegType::INTEGER);
                    auto srcOp = convertOperand(paramOp, func);

                    // 确保源操作数也是INT类型
                    if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::INTEGER)
                    {
                        srcOp = ARMOperand::createRegister(srcOp.getValue(), ARMRegType::INTEGER);
                    }

                    movInst->addOperand(dstReg);
                    movInst->addOperand(srcOp);
                    armInsts.push_back(std::move(movInst));

                    // *** 调试信息：确认MOV指令被添加 ***
                    Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
                        "Added MOV instruction for integer parameter: vreg" + std::to_string(paramVReg) +
                        " <- " + (srcOp.isImmediate() ? "#" + std::to_string(srcOp.getValue()) : "register"));

                    intRegIndex++;
                }
            }
            // 检查参数是否为浮点类型，需要使用s寄存器
            else if (paramOp.getRegType() == MIR::VRegType::FLOAT || isFloatConstant)
            {
                Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
                    "Parameter " + std::to_string(i-1) + " matched FLOAT branch");

                if (floatRegIndex < 8) {

                    if (isFloatConstant)
                    {
                        // 对于浮点常量，需要先将其加载到浮点寄存器
                        int64_t imm = paramOp.getImmediate();

                        // 创建临时整数寄存器来加载立即数（32位整数）
                        int  tempRegNum = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);
                        auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(imm, tempRegNum, ARMRegType::INTEGER);
                        for (auto &inst : loadSeq)
                        {
                            armInsts.push_back(std::move(inst));
                        }

                        // *** 修改：使用虚拟寄存器代替物理寄存器 ***
                        // 创建浮点参数传递虚拟寄存器，将被预着色到对应的浮点参数寄存器
                        int paramVReg = RegisterManager::allocateMIRRegister(RegisterType::FLOAT);

                        // 将参数传递虚拟寄存器记录到当前函数调用中（用于预着色）
                        currentCall.argumentVRegs.push_back(paramVReg);

                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        auto dstReg = ARMOperand::createRegister(paramVReg, ARMRegType::FLOAT);
                        fmovInst->addOperand(dstReg);
                        fmovInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                        armInsts.push_back(std::move(fmovInst));
                    }
                    else
                    {
                        // *** 修改：使用虚拟寄存器代替物理寄存器 ***
                        // 创建浮点参数传递虚拟寄存器，将被预着色到对应的浮点参数寄存器
                        int paramVReg = RegisterManager::allocateMIRRegister(RegisterType::FLOAT);

                        // 将参数传递虚拟寄存器记录到当前函数调用中（用于预着色）
                        currentCall.argumentVRegs.push_back(paramVReg);

                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        auto dstReg = ARMOperand::createRegister(paramVReg, ARMRegType::FLOAT);
                        auto srcOp = convertOperand(paramOp, func);

                        // 确保源操作数也是FLOAT类型
                        if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::FLOAT)
                        {
                            srcOp = ARMOperand::createRegister(srcOp.getValue(), ARMRegType::FLOAT);
                        }

                        fmovInst->addOperand(dstReg);
                        fmovInst->addOperand(srcOp);
                        armInsts.push_back(std::move(fmovInst));
                    }
                    floatRegIndex++;
                }
            }
            // 处理指针类型参数（数组、结构体指针等）
            else
            {
                Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
                    "Parameter " + std::to_string(i-1) + " matched POINTER branch");

                if (intRegIndex < 8) {

                    // *** 修改：使用虚拟寄存器代替物理寄存器 ***
                    // 创建指针参数传递虚拟寄存器，将被预着色到对应的指针参数寄存器
                    int paramVReg = RegisterManager::allocateMIRRegister(RegisterType::POINTER);

                    // 将参数传递虚拟寄存器记录到当前函数调用中（用于预着色）
                    currentCall.argumentVRegs.push_back(paramVReg);

                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    auto dstReg = ARMOperand::createRegister(paramVReg, ARMRegType::POINTER);
                    auto srcOp = convertOperand(paramOp, func);

                    // 确保源操作数是POINTER类型
                    if (srcOp.isRegister() && srcOp.getRegType() != ARMRegType::POINTER)
                    {
                        srcOp = ARMOperand::createRegister(srcOp.getValue(), ARMRegType::POINTER);
                    }

                    movInst->addOperand(dstReg);
                    movInst->addOperand(srcOp);
                    armInsts.push_back(std::move(movInst));
                    intRegIndex++;
                }
            }
        }

        // 第二遍：处理栈参数，按照原始参数顺序
        intRegIndex = 0;    // 重置计数器
        floatRegIndex = 0;  // 重置计数器
        int currentStackIndex = 0;  // 栈参数索引

        for (size_t i = 1; i < mirInst->getNumOperands(); i++)
        {
            const auto &paramOp = mirInst->getOperand(i);
            bool isFloatConstant = (paramOp.getType() == MIR::OperandType::FloatImmediate);
            bool needsStack = false;

            // 判断这个参数是否需要使用栈传递
            if (paramOp.getRegType() == MIR::VRegType::INTEGER && !isFloatConstant)
            {
                if (intRegIndex < 8) {
                    intRegIndex++;  // 跳过寄存器参数
                } else {
                    needsStack = true;
                }
            }
            else if (paramOp.getRegType() == MIR::VRegType::FLOAT || isFloatConstant)
            {
                if (floatRegIndex < 8) {
                    floatRegIndex++;  // 跳过寄存器参数
                } else {
                    needsStack = true;
                }
            }
            else  // 指针类型
            {
                if (intRegIndex < 8) {
                    intRegIndex++;  // 跳过寄存器参数
                } else {
                    needsStack = true;
                }
            }

            // 如果需要栈传递，生成STR指令
            if (needsStack) {
                int stackOffset = currentStackIndex * 8;


                auto strInst = std::make_unique<ARMInstruction>(ARMInstrType::STR);
                auto srcOp = convertOperand(paramOp, func);
                int sp = RegisterManager::getStackPointer();

                strInst->addOperand(srcOp);
                strInst->addOperand(ARMOperand::createMemory(sp, stackOffset));
                armInsts.push_back(std::move(strInst));
                currentStackIndex++;
            }
        }



        // 添加调试信息，提醒栈对齐要求

        auto blInst = std::make_unique<ARMInstruction>(ARMInstrType::BL);

        // 添加目标操作数
        if (mirInst->getNumOperands() >= 1)
        {
            blInst->addOperand(convertOperand(mirInst->getOperand(0), func));
        }
        
        armInsts.push_back(std::move(blInst));
        // 调用后回收栈空间
        if (stackParamCount > 0) {
            int stackArgsSize = stackParamCount * 8;
            if (stackArgsSize % 16 != 0)
                stackArgsSize = (stackArgsSize + 15) & ~15;

            int sp = RegisterManager::getStackPointer();

            // 检查栈大小是否超出ADD指令的立即数范围
            if (stackArgsSize >= 0 && stackArgsSize <= 4095) {
                // 栈大小在范围内，直接使用ADD指令
                auto addSp = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                addSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                addSp->addOperand(ARMOperand::createImmediate(stackArgsSize));
                armInsts.push_back(std::move(addSp));
            } else {
                // 栈大小超出范围，使用临时寄存器
                int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER);

                // 1. 加载栈大小到临时寄存器
                auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(stackArgsSize, tempReg, ARMRegType::POINTER);
                for (auto &inst : loadSeq) {
                    armInsts.push_back(std::move(inst));
                }

                // 2. ADD sp, sp, tempReg
                auto addSp = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
                addSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                addSp->addOperand(ARMOperand::createRegister(sp, ARMRegType::POINTER)); // sp
                addSp->addOperand(*tempRegOp); // 使用返回的寄存器操作数
                armInsts.push_back(std::move(addSp));

            }
        }

        // *** 新增：将当前函数调用的参数信息添加到函数中 ***
        func->getMIRFunction()->addFunctionCall(currentCall);
        Utils::Debug::debug(Utils::DebugCategory::INST_SEL,
            "Added function call with " + std::to_string(currentCall.argumentVRegs.size()) + " arguments");

        break;
    }
    case MIR::MachineOpcode::RETURN:
    {
        // 返回指令

        // 首先检查是否有返回值
        if (mirInst->getNumOperands() >= 1)
        {
            // 处理返回值情况，需要将返回值移动到x0寄存器
            auto operand = mirInst->getOperand(0);

            // 确定返回值类型，以选择正确的寄存器宽度
            bool       isIntegerReturn = (operand.getRegType() == MIR::VRegType::INTEGER);
            bool       isFloatReturn = (operand.getRegType() == MIR::VRegType::FLOAT);
            ARMRegType returnRegType = isIntegerReturn ? ARMRegType::INTEGER : ARMRegType::POINTER;


            // 内存值（变量引用）处理
            if (operand.isMemory())
            {
                // 变量地址可能在x19中（通过我们的ALLOCA处理）
                // 或者在其他寄存器中

                // 创建临时虚拟寄存器，避免与返回值寄存器x0冲突（64位地址）
                int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::POINTER);

                // 获取内存地址寄存器
                int baseReg = 19; // 默认变量地址在x19
                if (operand.isAllocatedRegister())
                {
                    // 如果明确指定了寄存器，则使用它
                    baseReg = operand.getRegister();

                    // 重要修复: 检查是否为参数寄存器，确保一致映射
                    if (baseReg >= 0 && baseReg <= 7)
                    {
                        // 将x0-x7映射到变量寄存器x19/x20
                        baseReg = 19 + (baseReg % 2);
                    }
                    else if (RegisterManager::isMIRRegister(baseReg))
                    {
                        // 对于MIR虚拟寄存器，使用简单的映射策略
                        int relativeId = baseReg - RegID::MIR_BASE;
                        baseReg = 19 + (relativeId % 2);
                    }
                }

                // 从内存加载到x8，使用与返回值类型匹配的临时寄存器
                auto       ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                ARMOperand tempRegOp = ARMOperand::createRegister(tempReg, returnRegType);
                ldrInst->addOperand(tempRegOp);

                // 直接使用计算好的baseReg，不再需要特殊处理
                ldrInst->addOperand(ARMOperand::createMemory(baseReg, 0));
                armInsts.push_back(std::move(ldrInst));

                // *** 修改：使用虚拟寄存器代替物理寄存器 ***
                // 创建返回值虚拟寄存器，将被预着色到x0/w0
                int returnVReg = RegisterManager::allocateMIRRegister(returnRegType == ARMRegType::FLOAT ? RegisterType::FLOAT : RegisterType::INTEGER);

                // 将返回值虚拟寄存器记录到函数中（用于预着色）
                func->getMIRFunction()->addReturnValueVReg(returnVReg);

                auto       movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                ARMOperand returnRegOp = ARMOperand::createRegister(returnVReg, returnRegType);
                movInst->addOperand(returnRegOp); // 虚拟寄存器（将被预着色到x0/w0）
                movInst->addOperand(tempRegOp); // x8/w8
                armInsts.push_back(std::move(movInst));
            }
            else if (operand.isAllocatedRegister())
            {
                // 如果是寄存器，需要根据类型选择正确的移动指令
                auto srcOp = convertOperand(operand, func);

                if (isFloatReturn)
                {
                    // *** 修改：浮点返回值使用虚拟寄存器 ***
                    // 创建浮点返回值虚拟寄存器，将被预着色到s0
                    int returnVReg = RegisterManager::allocateMIRRegister(RegisterType::FLOAT);

                    // 将返回值虚拟寄存器记录到函数中（用于预着色）
                    func->getMIRFunction()->addReturnValueVReg(returnVReg);

                    auto       fmovRet = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                    ARMOperand returnRegOp = ARMOperand::createRegister(returnVReg, ARMRegType::FLOAT);
                    fmovRet->addOperand(returnRegOp); // 虚拟寄存器（将被预着色到s0）
                    fmovRet->addOperand(srcOp); // 浮点寄存器
                    armInsts.push_back(std::move(fmovRet));
                }
                else
                {
                    // *** 修改：整数返回值使用虚拟寄存器 ***
                    // 创建返回值虚拟寄存器，将被预着色到x0/w0
                    int returnVReg = RegisterManager::allocateMIRRegister(returnRegType == ARMRegType::FLOAT ? RegisterType::FLOAT : RegisterType::INTEGER);

                    // 将返回值虚拟寄存器记录到函数中（用于预着色）
                    func->getMIRFunction()->addReturnValueVReg(returnVReg);

                    auto       movRet = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    ARMOperand returnRegOp = ARMOperand::createRegister(returnVReg, returnRegType);
                    movRet->addOperand(returnRegOp); // 虚拟寄存器（将被预着色到x0/w0）

                    // 确保源寄存器类型与返回类型匹配
                    if (srcOp.isRegister() && srcOp.getRegType() != returnRegType)
                    {
                        srcOp = ARMOperand::createRegister(srcOp.getValue(), returnRegType);
                    }
                    movRet->addOperand(srcOp);
                    armInsts.push_back(std::move(movRet));
                }
            }
            else
            {
                // 直接移动立即数或其他非寄存器、非内存值到x0/w0
                if (isFloatReturn)
                {
                    // 浮点返回值：需要特殊处理，不能直接使用MOV指令

                    // 转换操作数（convertOperand已经能正确处理浮点立即数）
                    ARMOperand srcOp = convertOperand(operand, func);

                    // *** 修改：浮点立即数返回值使用虚拟寄存器 ***
                    // 创建浮点返回值虚拟寄存器，将被预着色到s0
                    int returnVReg = RegisterManager::allocateMIRRegister(RegisterType::FLOAT);

                    // 将返回值虚拟寄存器记录到函数中（用于预着色）
                    func->getMIRFunction()->addReturnValueVReg(returnVReg);

                    auto       fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                    ARMOperand returnRegOp = ARMOperand::createRegister(returnVReg, ARMRegType::FLOAT);
                    fmovInst->addOperand(returnRegOp); // 虚拟寄存器（将被预着色到s0）
                    fmovInst->addOperand(srcOp);
                    armInsts.push_back(std::move(fmovInst));
                }
                else
                {
                    // *** 修改：整数立即数返回值使用虚拟寄存器 ***
                    // 创建返回值虚拟寄存器，将被预着色到x0/w0
                    int returnVReg = RegisterManager::allocateMIRRegister(returnRegType == ARMRegType::FLOAT ? RegisterType::FLOAT : RegisterType::INTEGER);

                    // 将返回值虚拟寄存器记录到函数中（用于预着色）
                    func->getMIRFunction()->addReturnValueVReg(returnVReg);

                    auto       movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    ARMOperand returnRegOp = ARMOperand::createRegister(returnVReg, returnRegType);
                    movInst->addOperand(returnRegOp); // 虚拟寄存器（将被预着色到x0/w0）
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
        throw std::runtime_error("未处理的控制流指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}


// 新增：比较指令处理函数
std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectCompareInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    // 整数比较指令
    case MIR::MachineOpcode::CMP_EQ:
    case MIR::MachineOpcode::CMP_NE:
    case MIR::MachineOpcode::CMP_LT:
    case MIR::MachineOpcode::CMP_GT:
    case MIR::MachineOpcode::CMP_LE:
    case MIR::MachineOpcode::CMP_GE:
    {
        if (mirInst->getNumOperands() >= 3)
        {
            // MIR操作数顺序：[result, lhs, rhs]
            const auto &op1 = mirInst->getOperand(1);  // lhs
            const auto &op2 = mirInst->getOperand(2);  // rhs

            // 整数比较，使用CMP指令
            auto cmpInst = std::make_unique<ARMInstruction>(ARMInstrType::CMP);

            // 获取操作数
            auto armOp1 = convertOperand(op1, func);
            auto armOp2 = convertOperand(op2, func);

            // ARM CMP指令要求第一个操作数必须是寄存器
            if (armOp1.isImmediate() && !armOp2.isImmediate())
            {
                // 情况1：第一个是立即数，第二个是寄存器 -> 交换顺序
                cmpInst->addOperand(armOp2);
                cmpInst->addOperand(armOp1);
            }
            else if (armOp1.isImmediate() && armOp2.isImmediate())
            {
                // 情况2：两个都是立即数 -> 第一个加载到寄存器
                int     tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);
                int64_t immValue = armOp1.getValue();

                auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(immValue, tempReg, ARMRegType::INTEGER);
                for (auto &inst : loadSeq)
                {
                    armInsts.push_back(std::move(inst));
                }

                cmpInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                cmpInst->addOperand(armOp2);
            }
            else
            {
                // 情况3：第一个是寄存器 -> 正常顺序
                cmpInst->addOperand(armOp1);
                cmpInst->addOperand(armOp2);
            }

            armInsts.push_back(std::move(cmpInst));
        }

        // 检查是否需要生成CSET指令（有结果寄存器的情况）
        if (mirInst->getNumOperands() >= 3)
        {
            auto resultReg = convertOperand(mirInst->getOperand(0), func);  // result是第0个操作数
            ARMCondition condCode = getConditionFromOpcode(mirInst->getOpcode());

            auto csetInst = std::make_unique<ARMInstruction>(ARMInstrType::CSET);
            csetInst->addOperand(resultReg);
            csetInst->addOperand(ARMOperand::createCondition(condCode));
            armInsts.push_back(std::move(csetInst));
        }
        break;
    }

    // 浮点比较指令
    case MIR::MachineOpcode::FCMP_EQ:
    case MIR::MachineOpcode::FCMP_NE:
    case MIR::MachineOpcode::FCMP_LT:
    case MIR::MachineOpcode::FCMP_GT:
    case MIR::MachineOpcode::FCMP_LE:
    case MIR::MachineOpcode::FCMP_GE:
    {
        if (mirInst->getNumOperands() >= 3)
        {
            // MIR操作数顺序：[result, lhs, rhs]
            const auto &op1 = mirInst->getOperand(1);  // lhs
            const auto &op2 = mirInst->getOperand(2);  // rhs

            // 浮点比较，使用FCMP指令
            auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);
            fcmpInst->addOperand(convertOperand(op1, func));
            fcmpInst->addOperand(convertOperand(op2, func));
            armInsts.push_back(std::move(fcmpInst));
        }

        // 检查是否需要生成CSET指令（有结果寄存器的情况）
        if (mirInst->getNumOperands() >= 3)
        {
            auto resultReg = convertOperand(mirInst->getOperand(0), func);  // result是第0个操作数
            ARMCondition condCode = getConditionFromOpcode(mirInst->getOpcode());

            auto csetInst = std::make_unique<ARMInstruction>(ARMInstrType::CSET);
            csetInst->addOperand(resultReg);
            csetInst->addOperand(ARMOperand::createCondition(condCode));
            armInsts.push_back(std::move(csetInst));
        }
        break;
    }

    default:
        throw std::runtime_error("未处理的比较指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

// 新增：数据移动指令处理函数
std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectMoveInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::MOVE:
    case MIR::MachineOpcode::COPY:
    {
        // 添加操作数
        if (mirInst->getNumOperands() >= 2)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器
            const auto &srcOp = mirInst->getOperand(1);

            // 检查移动类型
            bool dstIsFloat = (dst.getRegType() == ARMRegType::FLOAT);
            bool srcIsFloat = (srcOp.isAllocatedRegister() && srcOp.getRegType() == MIR::VRegType::FLOAT);
            bool isFloatMove = dstIsFloat || srcIsFloat;

            if (isFloatMove)
            {
                // 涉及浮点寄存器的移动
                if (srcOp.isImmediate())
                {
                    // 立即数到浮点寄存器：类似FCVT的处理
                    int64_t immValue = srcOp.getImmediate();

                    // 基于MIR操作数类型判断是否为浮点常量，而不是硬编码数值
                    bool isFloatConstant = (mirInst->getOperand(1).getType() == MIR::OperandType::FloatImmediate);

                    if (immValue == 0)
                    {
                        // 特殊处理：0使用wzr寄存器转换
                        auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                        scvtfInst->addOperand(dst);
                        scvtfInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(31), ARMRegType::INTEGER)); // wzr
                        armInsts.push_back(std::move(scvtfInst));
                    }
                    else if (isFloatConstant)
                    {
                        // 浮点常量：将位模式直接解释为浮点数，使用fmov指令
                        // 创建临时整数寄存器（32位整数）
                        int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                        // 加载浮点数位模式到临时整数寄存器
                        auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(static_cast<uint32_t>(immValue), tempReg, ARMRegType::INTEGER);
                        for (auto &inst : loadSeq)
                        {
                            armInsts.push_back(std::move(inst));
                        }

                        // 使用fmov指令将整数寄存器的位模式直接传输到浮点寄存器
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        fmovInst->addOperand(dst);
                        fmovInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                        armInsts.push_back(std::move(fmovInst));
                    }
                    else
                    {
                        // 普通整数立即数：转换为浮点数
                        // 创建临时整数寄存器（32位整数）
                        int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                        // 加载立即数到临时整数寄存器
                        auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(immValue, tempReg, ARMRegType::INTEGER);
                        for (auto &inst : loadSeq)
                        {
                            armInsts.push_back(std::move(inst));
                        }

                        // 转换整数寄存器到浮点寄存器
                        auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                        scvtfInst->addOperand(dst);
                        scvtfInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                        armInsts.push_back(std::move(scvtfInst));
                    }
                }
                else if (dstIsFloat && srcIsFloat)
                {
                    // 浮点寄存器到浮点寄存器的移动，使用FMOV指令
                    auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                    fmovInst->addOperand(dst);
                    fmovInst->addOperand(convertOperand(srcOp, func));
                    armInsts.push_back(std::move(fmovInst));
                }
                else if (dstIsFloat && !srcIsFloat)
                {
                    // 整数寄存器到浮点寄存器的移动，使用FMOV指令
                    auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                    fmovInst->addOperand(dst);
                    fmovInst->addOperand(convertOperand(srcOp, func));
                    armInsts.push_back(std::move(fmovInst));
                }
                else if (!dstIsFloat && srcIsFloat)
                {
                    // 浮点寄存器到整数寄存器的移动，使用FMOV指令
                    auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                    fmovInst->addOperand(dst);
                    fmovInst->addOperand(convertOperand(srcOp, func));
                    armInsts.push_back(std::move(fmovInst));
                }
            }
            else
            {
                // 整数寄存器移动，但需要检查是否为浮点常量
                if (srcOp.isImmediate())
                {
                    int64_t imm = srcOp.getImmediate();

                    // 基于MIR操作数类型判断是否为浮点常量，而不是硬编码数值
                    bool isFloatConstant = (mirInst->getOperand(1).getType() == MIR::OperandType::FloatImmediate);

                    if (isFloatConstant)
                    {
                        // 这是浮点常量，需要特殊处理
                        // 先加载到整数寄存器，然后使用fmov移动到浮点寄存器
                        // 创建临时整数寄存器（32位整数）
                        int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                        // 加载立即数到临时整数寄存器
                        auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(imm, tempReg, ARMRegType::INTEGER);
                        for (auto &inst : loadSeq)
                        {
                            armInsts.push_back(std::move(inst));
                        }

                        // 使用fmov指令将整数寄存器内容移动到浮点寄存器
                        auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
                        // 目标应该是浮点寄存器（s0而不是w0）
                        auto floatDst = ARMOperand::createRegister(dst.getValue(), ARMRegType::FLOAT);
                        fmovInst->addOperand(floatDst);
                        fmovInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                        armInsts.push_back(std::move(fmovInst));
                    }
                    else
                    {
                        // 普通整数立即数，使用MOV指令
                        auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);

                        // 检查立即数是否在MOV指令范围内
                        if (imm >= 0 && imm <= 65535)
                        {
                            movInst->addOperand(dst);
                            movInst->addOperand(convertOperand(srcOp, func));
                            armInsts.push_back(std::move(movInst));
                        }
                        else
                        {
                            // 立即数超出范围，使用加载序列
                            auto [loadSeq, dstRegOp] = currentModule->loadLargeImmediate(imm, dst.getValue(), ARMRegType::INTEGER);
                            for (auto &inst : loadSeq)
                            {
                                armInsts.push_back(std::move(inst));
                            }
                        }
                    }
                }
                else
                {
                    // 源操作数是寄存器或内存，需要检查类型
                    // 特殊处理：如果源操作数是alloca寄存器，需要生成获取其地址的指令
                    if (srcOp.isAllocatedRegister() && func->isAllocaVReg(srcOp.getRegister()))
                    {
                        // 这是一个alloca寄存器，需要生成获取其地址的指令
                        // 生成SUB指令：dst = x29 - offset
                        // 这里我们暂时使用一个占位符，实际的偏移量会在ReplaceAllocas阶段计算
                        auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
                        subInst->addOperand(dst);
                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER)); // x29 (frame pointer)
                        // 使用alloca寄存器作为占位符，稍后在ReplaceAllocas中替换
                        auto src = convertOperand(srcOp, func);
                        subInst->addOperand(src);
                        armInsts.push_back(std::move(subInst));
                    }
                    else
                    {
                        auto src = convertOperand(srcOp, func);
                        if (src.isMemory())
                        {
                            // 源操作数是内存地址，需要使用LDR指令而不是MOV
                            auto ldrInst = std::make_unique<ARMInstruction>(ARMInstrType::LDR);
                            ldrInst->addOperand(dst);
                            ldrInst->addOperand(src);
                            armInsts.push_back(std::move(ldrInst));
                        }
                        else
                        {
                            // 源操作数是寄存器，直接生成MOV指令
                            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                            movInst->addOperand(dst);
                            movInst->addOperand(src);

                            // *** 调试信息 ***
                            // std::cout << "[DEBUG] Generated MOV instruction: "
                            //           << "dst=" << dst.getValue() << " src=" << src.getValue() << std::endl;

                            armInsts.push_back(std::move(movInst));
                        }
                    }
                }
            }
        }
        break;
    }

    case MIR::MachineOpcode::FMOV:
    {
        // 浮点移动指令
        if (mirInst->getNumOperands() >= 2)
        {
            auto dst = convertOperand(mirInst->getOperand(0), func);
            auto src = convertOperand(mirInst->getOperand(1), func);

            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            fmovInst->addOperand(dst);
            fmovInst->addOperand(src);
            armInsts.push_back(std::move(fmovInst));
        }
        break;
    }

    default:
        throw std::runtime_error("未处理的移动指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

// 新增：浮点算术指令处理函数
std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectFloatArithmeticInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::FADD:
    {
        // 浮点加法
        auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            faddInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            faddInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器1
            faddInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 源寄存器2
        }

        armInsts.push_back(std::move(faddInst));
        break;
    }
    case MIR::MachineOpcode::FSUB:
    {
        // 浮点减法
        auto fsubInst = std::make_unique<ARMInstruction>(ARMInstrType::FSUB);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            fsubInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            fsubInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器1
            fsubInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 源寄存器2
        }

        armInsts.push_back(std::move(fsubInst));
        break;
    }
    case MIR::MachineOpcode::FMUL:
    {
        // 浮点乘法
        auto fmulInst = std::make_unique<ARMInstruction>(ARMInstrType::FMUL);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            fmulInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            fmulInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器1
            fmulInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 源寄存器2
        }

        armInsts.push_back(std::move(fmulInst));
        break;
    }
    case MIR::MachineOpcode::FDIV:
    {
        // 浮点除法
        auto fdivInst = std::make_unique<ARMInstruction>(ARMInstrType::FDIV);

        // 添加操作数
        if (mirInst->getNumOperands() >= 3)
        {
            fdivInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            fdivInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器1
            fdivInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 源寄存器2
        }

        armInsts.push_back(std::move(fdivInst));
        break;
    }

    default:
        throw std::runtime_error("未处理的浮点算术指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

// 新增：类型转换指令处理函数
std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectConversionInst(const MIR::MachineInstruction *mirInst, ARMFunction *func)
{
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode())
    {
    case MIR::MachineOpcode::FCVT:
    {
        // 整数转浮点 - 使用SCVTF指令
        if (mirInst->getNumOperands() >= 2)
        {
            auto        dst = convertOperand(mirInst->getOperand(0), func); // 目标寄存器(浮点)
            const auto &srcOp = mirInst->getOperand(1); // 源操作数

            if (srcOp.isImmediate())
            {
                // 立即数转浮点：先加载立即数到整数寄存器，再转换
                int64_t immValue = srcOp.getImmediate();

                if (immValue == 0)
                {
                    // 特殊处理：0使用wzr寄存器转换
                    auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                    scvtfInst->addOperand(dst);
                    scvtfInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(31), ARMRegType::INTEGER)); // wzr
                    armInsts.push_back(std::move(scvtfInst));
                }
                else
                {
                    // 创建临时整数寄存器（32位整数）
                    int tempReg = RegisterManager::allocateARMTempRegister(Target::ARM::ARMRegType::INTEGER);

                    // 加载立即数到临时整数寄存器
                    auto [loadSeq, tempRegOp] = currentModule->loadLargeImmediate(immValue, tempReg, ARMRegType::INTEGER);
                    for (auto &inst : loadSeq)
                    {
                        armInsts.push_back(std::move(inst));
                    }

                    // 转换整数寄存器到浮点寄存器
                    auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                    scvtfInst->addOperand(dst);
                    scvtfInst->addOperand(*tempRegOp);  // 使用返回的寄存器操作数
                    armInsts.push_back(std::move(scvtfInst));
                }
            }
            else
            {
                // 转换操作数（convertOperand已经能正确处理浮点立即数）
                ARMOperand srcOp = convertOperand(mirInst->getOperand(1), func);

                auto scvtfInst = std::make_unique<ARMInstruction>(ARMInstrType::SCVTF);
                scvtfInst->addOperand(dst);
                scvtfInst->addOperand(srcOp);
                armInsts.push_back(std::move(scvtfInst));
            }
        }
        break;
    }

    case MIR::MachineOpcode::FCVTZS:
    {
        // 浮点转整数 - 使用FCVTZS指令
        auto fcvtzsInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVTZS);

        // 添加操作数
        if (mirInst->getNumOperands() >= 2)
        {
            fcvtzsInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器(整数)
            fcvtzsInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器(浮点)
        }

        armInsts.push_back(std::move(fcvtzsInst));
        break;
    }

    case MIR::MachineOpcode::FABS:
    {
        // 浮点绝对值
        auto fabsInst = std::make_unique<ARMInstruction>(ARMInstrType::FABS);

        // 添加操作数
        if (mirInst->getNumOperands() >= 2)
        {
            fabsInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            fabsInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器
        }

        armInsts.push_back(std::move(fabsInst));
        break;
    }

    case MIR::MachineOpcode::FNEG:
    {
        // 浮点取负
        auto fnegInst = std::make_unique<ARMInstruction>(ARMInstrType::FNEG);

        // 添加操作数
        if (mirInst->getNumOperands() >= 2)
        {
            fnegInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            fnegInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 源寄存器
        }

        armInsts.push_back(std::move(fnegInst));
        break;
    }

    default:
        throw std::runtime_error("未处理的类型转换指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstrSelect::selectConditionalInst(const MIR::MachineInstruction* mirInst, ARMFunction* func) {
    std::vector<std::unique_ptr<ARMInstruction>> armInsts;

    switch (mirInst->getOpcode()) {
    case MIR::MachineOpcode::CSNEG:
    {
        // 条件选择取负指令
        if (mirInst->getNumOperands() >= 3) {
            auto csNegInst = std::make_unique<ARMInstruction>(ARMInstrType::CSNEG);

            // 添加操作数：目标寄存器，第一个源寄存器，第二个源寄存器
            csNegInst->addOperand(convertOperand(mirInst->getOperand(0), func)); // 目标寄存器
            csNegInst->addOperand(convertOperand(mirInst->getOperand(1), func)); // 第一个源寄存器
            csNegInst->addOperand(convertOperand(mirInst->getOperand(2), func)); // 第二个源寄存器

            armInsts.push_back(std::move(csNegInst));
        }
        break;
    }

    default:
        throw std::runtime_error("未处理的条件传输指令: " + MIR::opcodeToString(mirInst->getOpcode()));
    }

    return armInsts;
}

} // namespace ARM
} // namespace Target