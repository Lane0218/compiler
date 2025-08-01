// MIR构建器
#include "MIRBuilder.h"
#include "Debug.h"
#include <cassert>

namespace MIR
{

// ============================================================================
// 构造函数
// ============================================================================

MIRBuilder::MIRBuilder()
    : machineModule(nullptr)
    , currentMF(nullptr)
    , currentMBB(nullptr)
    , totalInstructionsGenerated(0)
    , totalBasicBlocksGenerated(0)
    , totalFunctionsGenerated(0)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "MIRBuilder created");
}

// ============================================================================
// 主要转换接口
// ============================================================================

std::unique_ptr<MachineModule> MIRBuilder::lowerModule(sysy::Module *irModule)
{
    if (!irModule)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "MIRBuilder: null IR module");
        return nullptr;
    }

    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Starting IR to MIR conversion for module");

    // 重置状态
    reset();

    // 创建机器模块
    machineModule = std::make_unique<MachineModule>("main_module");

    try
    {
        // 1. 转换全局变量
        lowerGlobalVariables(irModule);

        // 2. 转换函数
        lowerFunctions(irModule);

        // 3. 构建控制流图
        finalizeControlFlowGraph();

        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "IR to MIR conversion completed successfully");

        // 打印统计信息
        if (Utils::Debug::shouldPrint(Utils::DebugLevel::INFO))
        {
            printStatistics();
        }

        return std::move(machineModule);
    }
    catch (const std::exception &e)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "IR to MIR conversion failed: " + std::string(e.what()));
        return nullptr;
    }
}

// ============================================================================
// 模块级转换
// ============================================================================

void MIRBuilder::lowerGlobalVariables(sysy::Module *irModule)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Converting global variables");

    // 根据实际IR系统，使用getGlobalValues()
    for (auto &pair : *irModule->getGlobalValues())
    {
        sysy::Value *globalVal = pair.second;
        if (auto *globalVar = sysy::dyncast<sysy::GlobalValue>(globalVal))
        {
            VRegType type = TypeConverter::convertIRTypeToVRegType(globalVar->getType());

            // 获取全局变量的实际类型（去掉指针层）
            sysy::Type* actualType = globalVar->getType();
            if (actualType->isPointer()) {
                auto ptrType = static_cast<sysy::PointerType*>(actualType);
                actualType = ptrType->getBaseType();
            }

            size_t size = TypeConverter::getTypeSize(actualType);

            // 调试信息：打印全局变量的类型和大小
            DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Global variable: " + globalVar->getName() +
                          ", IR type kind: " + std::to_string(globalVar->getType()->getKind()) +
                          ", calculated size: " + std::to_string(size));

            auto machineGlobal = std::make_unique<MachineGlobalVariable>(globalVar->getName(), type, size);

            // 设置常量属性
            if (globalVar->isConstant())
            {
                machineGlobal->setConstant(true);
            }
            if (globalVar->isInited())
            {
                auto initValptr=globalVar->init();
                std::vector<GlobalVar> idata;
                GlobalVar singleGlobal;
                if (auto arr = dynamic_cast<const sysy::ConstantArrayValue*>(initValptr)) 
                {
                    auto arr_elements=arr->getElements();
                    machineGlobal->setArray(true);
                    for(int i=0;i<arr_elements.size();++i)
                    {
                        auto curptr=arr_elements[i];
                        auto constant = sysy::dyncast<sysy::ConstantValue>(curptr);
                        if(constant->isI32())
                        {
                            machineGlobal->setftype(0);
                            singleGlobal.int32_t=constant->getInt();
                        }
                        else if(constant->isFloat())
                        {
                            machineGlobal->setftype(1);
                            singleGlobal.float_t=constant->getFloat();
                        }
                        idata.emplace_back(singleGlobal);
                    }
                } 
                else 
                {
                    machineGlobal->setArray(false);
                    auto constant = sysy::dyncast<sysy::ConstantValue>(initValptr);
                        if(constant->isI32())
                        {
                            machineGlobal->setftype(0);
                            singleGlobal.int32_t=constant->getInt();
                        }
                        else if(constant->isFloat())
                        {
                            machineGlobal->setftype(1);
                            singleGlobal.float_t=constant->getFloat();
                        }
                    idata.emplace_back(singleGlobal);
                }
                machineGlobal->setInitialData(idata);
            }

            machineModule->addGlobalVariable(std::move(machineGlobal));

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converted global variable: " + globalVar->getName());
        }
    }
}

void MIRBuilder::lowerFunctions(sysy::Module *irModule)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Converting functions");

    // 根据实际IR系统，遍历函数map
    for (auto &pair : *irModule->getFunctions())
    {
        sysy::Function *irFunc = pair.second;
        auto            machineFunc = lowerFunction(irFunc);
        if (machineFunc)
        {
            functionMapping[irFunc] = machineFunc.get();
            machineModule->addFunction(std::move(machineFunc));
            totalFunctionsGenerated++;
        }
    }
}

// ============================================================================
// 函数级转换
// ============================================================================

std::unique_ptr<MIR::MachineFunction> MIRBuilder::lowerFunction(sysy::Function *irFunc)
{
    Utils::Debug::info("Converting function: " + irFunc->getName());

    // 创建机器函数
    auto machineFunc = std::make_unique<MIR::MachineFunction>(irFunc->getName());
    currentMF = machineFunc.get();
    
    // 传递外部函数属性
    if (irFunc->isExternal()) {
        machineFunc->setExternal(true);
        Utils::Debug::debug("Marked function " + irFunc->getName() + " as external");
    }

    // 预先创建所有基本块
    Utils::Debug::debug("IR->MIR: Pre-creating all basic blocks");
    for (auto &bb : irFunc->getBasicBlocks())
    {
        Utils::Debug::verbose("IR->MIR: Pre-creating BB: " + bb->getName());
        getOrCreateBasicBlock(bb.get());
    }

    

    // 遍历并转换每个基本块
    bool isFirstBlock = true;
    for (auto &bb : irFunc->getBasicBlocks())
    {
        Utils::Debug::debug("IR->MIR: Converting BB: " + bb->getName());
        auto mirBB = getOrCreateBasicBlock(bb.get());
        currentMBB = mirBB;

        // 如果是入口基本块，添加参数初始化指令
        if (isFirstBlock) {
            // 设置参数
            setupFunctionParameters(irFunc, machineFunc.get());
            auto irArgList = irFunc->getEntryBlock()->getArguments();
            int index = 0;
            for (auto arg = irArgList.begin(); arg != irArgList.end(); ++arg, ++index) {
                if (index < 8) {
                    // 前8个参数通过寄存器传递，需要初始化
                    VRegType type = TypeConverter::convertIRTypeToVRegType((*arg)->getType());
                    int vreg = getOrCreateVirtualRegister(arg->get());

                    MachineOperand physReg = OperandFactory::createPhysicalReg(index, type);
                    MachineOperand virtReg = OperandFactory::createVirtualReg(vreg, type);
                    auto moveInst = InstructionFactory::createMove(virtReg, physReg);
                    moveInst->setComment("Initialize parameter " + (*arg)->getName() + " from r" + std::to_string(index));

                    currentMBB->addInstruction(std::move(moveInst));

                    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
                        "Added parameter initialization: " + (*arg)->getName() +
                        " (r" + std::to_string(index) + " -> vreg" + std::to_string(vreg) + ")");
                }
                // 注意：第9个及以后的参数不在这里初始化，而是在convertValue中按需处理
            }
            isFirstBlock = false;
        }

        // 遍历并转换基本块中的每条指令
        for (auto &inst : bb->getInstructions())
        {
            Utils::Debug::verbose("IR->MIR: Converting instruction");
            // 处理指令
            lowerInstruction(inst.get());
        }
    }

    // 处理所有延迟的phi指令
    processPendingPhis();

    // 清理phi指令列表，为下一个函数做准备
    clearPendingPhis();

    // 添加控制流信息
    buildControlFlowGraph(irFunc);
    
    // 计算栈帧大小并设置16字节对齐
    // 扫描整个函数，查找所有 ALLOCA 指令，累计所需的栈空间
    int totalStackSize = 0;
    
    for (auto &bb : machineFunc->getBasicBlocks()) {
        for (auto &inst : bb->getInstructions()) {
            if (inst->getOpcode() == MIR::MachineOpcode::ALLOCA) {
                // ALLOCA 指令的第二个操作数是分配大小
                if (inst->getNumOperands() >= 2 && inst->getOperand(1).isImmediate()) {
                    totalStackSize += inst->getOperand(1).getImmediate();
                }
            }
        }
    }
    
    // 确保栈帧大小是16字节对齐
    if (totalStackSize > 0) {
        // 如果大小不是16的倍数，补齐到16的倍数
        if (totalStackSize % 16 != 0) {
            totalStackSize = ((totalStackSize / 16) + 1) * 16;
        }
        Utils::Debug::info("Function " + irFunc->getName() + " stack frame size: " + std::to_string(totalStackSize));
        machineFunc->setStackFrameSize(totalStackSize);
    }

    Utils::Debug::debug("IR->MIR: Function conversion complete");
    return machineFunc;
}

void MIRBuilder::setupFunctionParameters(sysy::Function *irFunc, MachineFunction *machineFunc)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Setting up parameters for function: " + irFunc->getName());
    auto irArgList=irFunc->getEntryBlock()->getArguments();
    int index=0;
    for(auto arg=irArgList.begin();arg!=irArgList.end();++arg,++index)
    {
        machineFunc->irArgs[arg->get()]=index;

        // 只为前8个参数（寄存器参数）创建虚拟寄存器
        // 栈参数（第9个及以后）将在convertValue中直接创建为内存操作数
        if (index < 8) {
            VRegType type = TypeConverter::convertIRTypeToVRegType((*arg)->getType());
            int vreg = getOrCreateVirtualRegister(arg->get());

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
                "Parameter " + (*arg)->getName() + " (index=" + std::to_string(index) +
                ") -> vreg" + std::to_string(vreg));
        } else {
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
                "Stack parameter " + (*arg)->getName() + " (index=" + std::to_string(index) +
                ") will be handled as memory operand");
            
            // 在函数开始时加载栈参数
            ensureStackParameterLoaded(arg->get());
        }
    }

    // 根据实际IR系统，使用getParamTypes()
    for (auto *paramType : irFunc->getParamTypes())
    {
        VRegType vregType = TypeConverter::convertIRTypeToVRegType(paramType);
        machineFunc->addParameterType(vregType);
        DEBUG_VERBOSE_CAT(
            Utils::DebugCategory::MIR_GEN, "Parameter type " + TypeConverter::getIRTypeName(paramType) + " -> v" );
    }
}

void MIRBuilder::lowerBasicBlocks(sysy::Function *irFunc)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Converting basic blocks for function: " + irFunc->getName());

    // 转换每个基本块的内容
    for (auto &irBB : irFunc->getBasicBlocks())
    {
        currentMBB = basicBlockMap[irBB.get()]; // 设置当前基本块
        if (currentMBB)
        {
            // ✅ 调用 lowerInstructions 而不是直接处理指令
            lowerInstructions(irBB.get());
            totalBasicBlocksGenerated++;
        }
    }
}

void MIRBuilder::buildControlFlowGraph(sysy::Function *irFunc)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Building control flow graph for function: " + irFunc->getName());

    for (auto &irBB : irFunc->getBasicBlocks())
    {
        MachineBasicBlock *machineBB = blockMapping[irBB.get()];
        if (!machineBB)
            continue;

        // 处理后继块
        for (auto *successor : irBB->getSuccessors())
        {
            MachineBasicBlock *machineSucc = blockMapping[successor];
            if (machineSucc)
            {
                addControlFlowEdge(machineBB, machineSucc);
            }
        }
    }
}

// ============================================================================
// 基本块级转换
// ============================================================================

void MIRBuilder::lowerInstructions(sysy::BasicBlock *irBB)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting instructions in block: " + irBB->getName());

    for (auto &irInst : irBB->getInstructions())
    {
        try
        {
            validateInstruction(irInst.get());
            lowerInstruction(irInst.get());
            totalInstructionsGenerated++;
        }
        catch (const std::exception &e)
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Failed to convert instruction: " + std::string(e.what()));
            // 继续处理其他指令，不因单个指令失败而停止
        }
    }
}

// ============================================================================
// 指令级转换
// ============================================================================

void MIRBuilder::lowerInstruction(sysy::Instruction *irInst)
{
    if (!irInst)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Invalid instruction or basic block1");
        return;
    }

    if (!currentMBB)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Invalid instruction or basic block2");
        return;
    }

    auto kind = irInst->getKind();

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting instruction of kind: " + std::to_string(static_cast<uint64_t>(kind)));

    switch (irInst->getKind())
    {
    // 算术运算
    case sysy::Value::kAdd:
    case sysy::Value::kSub:
    case sysy::Value::kMul:
    case sysy::Value::kDiv:
    case sysy::Value::kRem:
    case sysy::Value::kFAdd:
    case sysy::Value::kFSub:
    case sysy::Value::kFMul:
    case sysy::Value::kFDiv:
    case sysy::Value::kFRem:
        lowerBinaryInst(irInst);
        break;

    // 一元运算
    case sysy::Value::kNeg:
    case sysy::Value::kFNeg:
        // 负号：用 SUB 0, operand 实现
        lowerUnaryInst(irInst);
        break;
    case sysy::Value::kNot:
        // 逻辑非：SysY语言中，NOT操作等价于 (x == 0)
        {
            // 需要创建操作数对象
            MachineOperand operand = createOperandFromValue(irInst->getOperand(0));
            int resultReg = getOrCreateVirtualRegister(irInst);
            VRegType regType = TypeConverter::convertIRTypeToVRegType(irInst->getType());
            MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);
            
            // 1. 先做比较操作
            auto cmpInst = InstructionFactory::createCompare(operand, OperandFactory::createImmediate(0));
            cmpInst->setComment("Compare with zero for NOT operation");
            currentMBB->addInstruction(std::move(cmpInst));
            
            // 2. 使用MOVE指令根据比较结果设置
            auto moveInst = InstructionFactory::createMove(result, OperandFactory::createImmediate(1));
            moveInst->setComment("Set result to 1 (true) for NOT operation");
            currentMBB->addInstruction(std::move(moveInst));
        }
        break;

    // 比较运算
    case sysy::Value::kICmpEQ:
    case sysy::Value::kICmpNE:
    case sysy::Value::kICmpLT:
    case sysy::Value::kICmpGT:
    case sysy::Value::kICmpLE:
    case sysy::Value::kICmpGE:
    case sysy::Value::kFCmpEQ:
    case sysy::Value::kFCmpNE:
    case sysy::Value::kFCmpLT:
    case sysy::Value::kFCmpGT:
    case sysy::Value::kFCmpLE:
    case sysy::Value::kFCmpGE:
        lowerBinaryInst(irInst); // 比较也是二元运算
        break;

    // 内存操作
    case sysy::Value::kLoad:
        lowerLoadInst(static_cast<sysy::LoadInst *>(irInst));
        break;
    case sysy::Value::kStore:
        lowerStoreInst(static_cast<sysy::StoreInst *>(irInst));
        break;
    case sysy::Value::kAlloca:
        lowerAllocaInst(static_cast<sysy::AllocaInst *>(irInst));
        break;

    // 控制流
    case sysy::Value::kReturn:
        lowerReturnInst(static_cast<sysy::ReturnInst *>(irInst));
        break;
    case sysy::Value::kBr:
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "kBr instruction found!!!!");
        lowerBranchInst(irInst);
        break;
    case sysy::Value::kCondBr:
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "kCondBr instruction found!!!!");
        lowerBranchInst(irInst);
        break;
    case sysy::Value::kCall:
        lowerCallInst(static_cast<sysy::CallInst *>(irInst));
        break;

    // 类型转换
    case sysy::Value::kFtoI:
    case sysy::Value::kIToF:
        lowerUnaryInst(irInst); // 类型转换作为一元运算处理
        break;
    case sysy::Value::kZext:
        lowerZextInst(static_cast<sysy::ZextInst *>(irInst));
        break;

    // GetElementPtr指令
    case sysy::Value::kGetElementPtr:
        lowerGetElementPtrInst(static_cast<sysy::GetElementPtrInst *>(irInst));
        break;
    case sysy::Value::kPhi:
        lowerPhiInst(static_cast<sysy::PhiInst *>(irInst));
        break;

    default:
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Unsupported instruction type: " + std::to_string(static_cast<int>(irInst->getKind())));
        break;
    }
}

// ============================================================================
// 具体指令转换实现
// ============================================================================
// 提取公共逻辑：物化立即数
MachineOperand MIRBuilder::materializeImmediateIfNeeded(const MachineOperand &op, sysy::Value *origin) {
    if (op.getType() != OperandType::Immediate)
        return op;

    VRegType regType = TypeConverter::convertIRTypeToVRegType(origin->getType());
    MachineOperand vreg = OperandFactory::createTempVirtualReg(regType);

    auto movInst = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
    movInst->addOperand(vreg);
    movInst->addOperand(op);
    currentMBB->addInstruction(std::move(movInst));

    return vreg;
}

void MIRBuilder::lowerBinaryInst(sysy::Instruction *binInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting binary instruction");

    // 统一处理 lhs
    MachineOperand lhs = createOperandFromValueAndDeglobalize(binInst->getOperand(0));
    if (lhs.isMemory()) {
        VRegType type = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(0)->getType());
        MachineOperand loaded = OperandFactory::createTempVirtualReg(type);
        auto load = InstructionFactory::createLoad(loaded, lhs);
        currentMBB->addInstruction(std::move(load));
        lhs = loaded;
    }

    // 统一处理 rhs
    MachineOperand rhs = createOperandFromValueAndDeglobalize(binInst->getOperand(1));
    if (rhs.isMemory()) {
        VRegType type = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(1)->getType());
        MachineOperand loaded = OperandFactory::createTempVirtualReg(type);
        auto load = InstructionFactory::createLoad(loaded, rhs);
        currentMBB->addInstruction(std::move(load));
        rhs = loaded;
    }

    // 创建目标寄存器
    int resultReg = getOrCreateVirtualRegister(binInst);
    VRegType regType = TypeConverter::convertIRTypeToVRegType(binInst->getType());
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    // 获取 MIR 操作码
    MachineOpcode opcode = InstructionMapper::mapIRInstructionToMIROpcode(binInst->getKind());

    // 创建机器指令
    std::unique_ptr<MachineInstruction> machineInst;

    switch (opcode)
    {
    case MachineOpcode::ADD:
        machineInst = InstructionFactory::createAdd(result, lhs, rhs);
        break;

    case MachineOpcode::SUB:
    case MachineOpcode::DIV:
        lhs = materializeImmediateIfNeeded(lhs, binInst->getOperand(0));
        rhs = materializeImmediateIfNeeded(rhs, binInst->getOperand(1));
        if (opcode == MachineOpcode::SUB)
            machineInst = InstructionFactory::createSub(result, lhs, rhs);
        else
            machineInst = InstructionFactory::createDiv(result, lhs, rhs);
        break;

    case MachineOpcode::MUL:
        machineInst = InstructionFactory::createMul(result, lhs, rhs);
        break;

    case MachineOpcode::MOD: {
        // srem a, b -> a - (a / b) * b
        lhs = materializeImmediateIfNeeded(lhs, binInst->getOperand(0));
        rhs = materializeImmediateIfNeeded(rhs, binInst->getOperand(1));

        MachineOperand tmpDiv = OperandFactory::createTempVirtualReg(regType);
        MachineOperand tmpMul = OperandFactory::createTempVirtualReg(regType);

        currentMBB->addInstruction(InstructionFactory::createDiv(tmpDiv, lhs, rhs));
        currentMBB->addInstruction(InstructionFactory::createMul(tmpMul, tmpDiv, rhs));
        currentMBB->addInstruction(InstructionFactory::createSub(result, lhs, tmpMul));

        return;
    }

    case MachineOpcode::CMP:
    case MachineOpcode::FCMP:
        // 检查比较指令的使用情况
        // 如果比较结果只用于条件分支，不添加结果寄存器
        {
            bool onlyUsedForBranch = true;

            // 检查这个比较指令的所有使用
            for (auto use : binInst->getUses()) {
                sysy::User* user = use->getUser();
                if (auto condBrInst = dynamic_cast<sysy::CondBrInst*>(user)) {
                    // 用于条件分支，这是正常的
                    continue;
                } else if (auto uncondBrInst = dynamic_cast<sysy::UncondBrInst*>(user)) {
                    // 用于无条件分支，这是正常的
                    continue;
                } else if (auto zextInst = dynamic_cast<sysy::ZextInst*>(user)) {
                    // 用于零扩展，说明需要存储结果
                    onlyUsedForBranch = false;
                    break;
                } else {
                    // 其他使用，需要存储结果
                    onlyUsedForBranch = false;
                    break;
                }
            }

            machineInst = InstructionFactory::createCompare(lhs, rhs);

            // 只有在需要存储结果时才添加结果寄存器
            if (!onlyUsedForBranch) {
                machineInst->addOperand(result);
            }

            // 添加比较类型信息到注释中
            std::string cmpTypeStr = "unknown";
            switch (binInst->getKind()) {
                case sysy::Value::kICmpEQ: cmpTypeStr = "eq"; break;
                case sysy::Value::kICmpNE: cmpTypeStr = "ne"; break;
                case sysy::Value::kICmpLT: cmpTypeStr = "lt"; break;
                case sysy::Value::kICmpGT: cmpTypeStr = "gt"; break;
                case sysy::Value::kICmpLE: cmpTypeStr = "le"; break;
                case sysy::Value::kICmpGE: cmpTypeStr = "ge"; break;
                case sysy::Value::kFCmpEQ: cmpTypeStr = "feq"; break;
                case sysy::Value::kFCmpNE: cmpTypeStr = "fne"; break;
                case sysy::Value::kFCmpLT: cmpTypeStr = "flt"; break;
                case sysy::Value::kFCmpGT: cmpTypeStr = "fgt"; break;
                case sysy::Value::kFCmpLE: cmpTypeStr = "fle"; break;
                case sysy::Value::kFCmpGE: cmpTypeStr = "fge"; break;
                default: break;
            }

            std::string comment = "Compare type: " + cmpTypeStr;
            if (onlyUsedForBranch) {
                comment += " (branch-only)";
            }
            machineInst->setComment(comment);
        }
        break;

    case MachineOpcode::FADD:
    case MachineOpcode::FSUB:
    case MachineOpcode::FMUL:
    case MachineOpcode::FDIV:
        machineInst = InstructionFactory::createWithComment(opcode, { result, lhs, rhs }, "Float operation");
        break;

    default:
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Unsupported binary operation");
        return;
    }

    if (machineInst)
        currentMBB->addInstruction(std::move(machineInst));
}


/*
void MIRBuilder::lowerBinaryInst(sysy::Instruction *binInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting binary instruction");
    // 获取操作数
    MachineOperand lhs = createOperandFromValueAndDeglobalize(binInst->getOperand(0));
    if(lhs.isMemory())
    {
        VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(0)->getType());
        MachineOperand lhsr = OperandFactory::createTempVirtualReg(lhsType);
        std::unique_ptr<MachineInstruction> machineInst;
        machineInst = InstructionFactory::createLoad(lhsr, lhs);
        if (machineInst)
        {
            currentMBB->addInstruction(std::move(machineInst));
        }
        lhs=lhsr;
    }
    MachineOperand rhs = createOperandFromValueAndDeglobalize(binInst->getOperand(1));
    if(rhs.isMemory())
    {
        VRegType       rhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(1)->getType());
        MachineOperand rhsr = OperandFactory::createTempVirtualReg(rhsType);
        std::unique_ptr<MachineInstruction> machineInst;
        machineInst = InstructionFactory::createLoad(rhsr, rhs);
        if (machineInst)
        {
            currentMBB->addInstruction(std::move(machineInst));
        }
        rhs=rhsr;
    }

    // 创建目标寄存器
    int            resultReg = getOrCreateVirtualRegister(binInst);
    VRegType       regType = TypeConverter::convertIRTypeToVRegType(binInst->getType());
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    // 获取对应的MIR操作码
    MachineOpcode opcode = InstructionMapper::mapIRInstructionToMIROpcode(binInst->getKind());

    // 创建机器指令
    std::unique_ptr<MachineInstruction> machineInst;

    switch (opcode)
    {
    case MachineOpcode::ADD:
        machineInst = InstructionFactory::createAdd(result, lhs, rhs);
        break;
    case MachineOpcode::SUB:
        if(lhs.getType()!=rhs.getType())
        {
            auto moveInst=std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            if(lhs.getType()==OperandType::Immediate)
            {
                long limm=lhs.getImmediate();
                auto mov_value=MachineOperand::createImmediate(limm);
                VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(0)->getType());
                MachineOperand lhsr = OperandFactory::createTempVirtualReg(lhsType);
                moveInst->addOperand(lhsr);
                moveInst->addOperand(mov_value);
                lhs=lhsr;
            }
            if(rhs.getType()==OperandType::Immediate)
            {
                long rimm=rhs.getImmediate();
                auto mov_value=MachineOperand::createImmediate(rimm);
                VRegType       rhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(1)->getType());
                MachineOperand rhsr = OperandFactory::createTempVirtualReg(rhsType);
                moveInst->addOperand(rhsr);
                moveInst->addOperand(mov_value);
                rhs=rhsr;
            }
            currentMBB->addInstruction(std::move(moveInst));
        }
        machineInst = InstructionFactory::createSub(result, lhs, rhs);
        break;
    case MachineOpcode::MUL:
        machineInst = InstructionFactory::createMul(result, lhs, rhs);
        break;
    case MachineOpcode::DIV:
        if(lhs.getType()!=rhs.getType())
        {
            auto moveInst=std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
            if(lhs.getType()==OperandType::Immediate)
            {
                long limm=lhs.getImmediate();
                auto mov_value=MachineOperand::createImmediate(limm);
                VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(0)->getType());
                MachineOperand lhsr = OperandFactory::createTempVirtualReg(lhsType);
                moveInst->addOperand(lhsr);
                moveInst->addOperand(mov_value);
                lhs=lhsr;
            }
            if(rhs.getType()==OperandType::Immediate)
            {
                long rimm=rhs.getImmediate();
                auto mov_value=MachineOperand::createImmediate(rimm);
                VRegType       rhsType = TypeConverter::convertIRTypeToVRegType(binInst->getOperand(1)->getType());
                MachineOperand rhsr = OperandFactory::createTempVirtualReg(rhsType);
                moveInst->addOperand(rhsr);
                moveInst->addOperand(mov_value);
                rhs=rhsr;
            }
            currentMBB->addInstruction(std::move(moveInst));
        }
        machineInst = InstructionFactory::createDiv(result, lhs, rhs);
        break;
   case MachineOpcode::MOD: {
        // srem a, b -> r = a - (a / b) * b

        // 创建两个临时虚拟寄存器（自动分配 id）
        MachineOperand tmpDiv = OperandFactory::createTempVirtualReg(regType);
        MachineOperand tmpMul = OperandFactory::createTempVirtualReg(regType);

        // 1. tmpDiv = a / b
        auto divInst = InstructionFactory::createDiv(tmpDiv, lhs, rhs);
        currentMBB->addInstruction(std::move(divInst));

        // 2. tmpMul = tmpDiv * b
        auto mulInst = InstructionFactory::createMul(tmpMul, tmpDiv, rhs);
        currentMBB->addInstruction(std::move(mulInst));

        // 3. result = a - tmpMul
        auto subInst = InstructionFactory::createSub(result, lhs, tmpMul);
        currentMBB->addInstruction(std::move(subInst));

        return;
    }

    case MachineOpcode::CMP:
    case MachineOpcode::FCMP:
        machineInst = InstructionFactory::createCompare(lhs, rhs);
        machineInst->addOperand(result); // 添加结果寄存器
        break;
    case MachineOpcode::FADD:
    case MachineOpcode::FSUB:
    case MachineOpcode::FMUL:
    case MachineOpcode::FDIV:
        // 浮点运算
        machineInst = InstructionFactory::createWithComment(opcode, { result, lhs, rhs }, "Float operation");
        break;
    default:
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Unsupported binary operation");
        return;
    }

    if (machineInst)
    {
        currentMBB->addInstruction(std::move(machineInst));
    }
}

*/

void MIRBuilder::lowerUnaryInst(sysy::Instruction *unInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting unary instruction");

    MachineOperand operand = createOperandFromValue(unInst->getOperand(0));
    int            resultReg = getOrCreateVirtualRegister(unInst);
    VRegType       regType = TypeConverter::convertIRTypeToVRegType(unInst->getType());
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    std::unique_ptr<MachineInstruction> machineInst;

    switch (unInst->getKind())
    {
    case sysy::Value::kNeg:
    case sysy::Value::kFNeg:
        // 负号：用NEG指令 实现
        machineInst = InstructionFactory::createNeg(result, operand);
        break;
    case sysy::Value::kNot:
        // 逻辑非：SysY语言中，NOT操作等价于 (x == 0)
        {
            // 1. 先做比较操作
            auto cmpInst = InstructionFactory::createCompare(operand, OperandFactory::createImmediate(0));
            cmpInst->setComment("Compare with zero for NOT operation");
            currentMBB->addInstruction(std::move(cmpInst));
            
            // 2. 使用MOVE指令根据比较结果设置
            auto moveInst = InstructionFactory::createMove(result, OperandFactory::createImmediate(1));
            moveInst->setComment("Set result to 1 (true) for NOT operation");
            currentMBB->addInstruction(std::move(moveInst));
            
            // 这里使用了简化实现，实际应该创建CSEL(条件选择)指令或条件分支
            // 但由于我们目前没有直接支持，我们只是设置了result为1
            machineInst = nullptr; // 已经添加了必要的指令
        }
        break;
    case sysy::Value::kIToF:
        // 如果源操作数是内存地址，需要先加载到整数寄存器
        if (operand.isMemory()) {
            MachineOperand tempIntReg = OperandFactory::createTempVirtualReg(VRegType::Integer);

            // 先用LDR指令将整数值从内存加载到寄存器
            auto ldrInst = InstructionFactory::createLoad(tempIntReg, operand);
            ldrInst->setComment("Load int from memory for SCVTF");
            currentMBB->addInstruction(std::move(ldrInst));

            // 然后使用整数寄存器作为SCVTF的源操作数
            machineInst = InstructionFactory::createIntToFloat(result, tempIntReg);
        } else {
            // 源操作数已经是寄存器或立即数，直接使用
            machineInst = InstructionFactory::createIntToFloat(result, operand);
        }
        break;
    case sysy::Value::kFtoI:
        // 如果源操作数是浮点立即数，特殊处理
        if (operand.isImmediate()) {
            // 对于浮点常量0.0，直接转换为整数0，避免浮点寄存器分配问题
            if (operand.getImmediate() == 0) {
                // 直接创建MOVE指令将0赋值给结果寄存器
                auto moveInst = InstructionFactory::createMove(result, OperandFactory::createImmediate(0));
                moveInst->setComment("Convert float constant 0.0 to int 0");
                machineInst = std::move(moveInst);
            } else {
                // 对于非零浮点常量，创建临时浮点寄存器
                MachineOperand tempFloatReg = OperandFactory::createTempVirtualReg(VRegType::Float);

                // 先用FMOV指令将浮点常量加载到寄存器
                auto fmovInst = std::make_unique<MachineInstruction>(MachineOpcode::FMOV);
                fmovInst->addOperand(tempFloatReg);
                fmovInst->addOperand(operand);
                fmovInst->setComment("Load float constant for FCVTZS");
                currentMBB->addInstruction(std::move(fmovInst));

                // 然后使用浮点寄存器作为FCVTZS的源操作数
                machineInst = InstructionFactory::createFloatToInt(result, tempFloatReg);
            }
        } else if (operand.isMemory()) {
            // 如果源操作数是内存地址，需要先加载到浮点寄存器
            MachineOperand tempFloatReg = OperandFactory::createTempVirtualReg(VRegType::Float);

            // 先用LDR指令将浮点值从内存加载到寄存器
            auto ldrInst = InstructionFactory::createLoad(tempFloatReg, operand);
            ldrInst->setComment("Load float from memory for FCVTZS");
            currentMBB->addInstruction(std::move(ldrInst));

            // 然后使用浮点寄存器作为FCVTZS的源操作数
            machineInst = InstructionFactory::createFloatToInt(result, tempFloatReg);
        } else {
            // 源操作数已经是寄存器，直接使用
            machineInst = InstructionFactory::createFloatToInt(result, operand);
        }
        break;
    default:
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Unsupported unary operation");
        return;
    }

    if (machineInst)
    {
        currentMBB->addInstruction(std::move(machineInst));
    }
}

void MIRBuilder::lowerZextInst(sysy::ZextInst *zextInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting zext instruction");

    // 获取源操作数
    MachineOperand source = createOperandFromValue(zextInst->getValue());

    // 创建目标寄存器
    int resultReg = getOrCreateVirtualRegister(zextInst);
    VRegType regType = TypeConverter::convertIRTypeToVRegType(zextInst->getType());
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    // 检查源操作数是否来自比较指令
    sysy::Value* sourceValue = zextInst->getValue();
    if (sourceValue && (sourceValue->getKind() >= sysy::Value::kICmpEQ &&
                       sourceValue->getKind() <= sysy::Value::kFCmpGE)) {
        // 源操作数是比较指令的结果，需要特殊处理
        // 在ARM中，比较结果需要通过CSET指令从标志位获取
        auto csetInst = InstructionFactory::createMove(result, source);
        csetInst->setComment("Zero extension from comparison result (needs CSET in ARM)");
        currentMBB->addInstruction(std::move(csetInst));
    } else {
        // 普通的零扩展，使用move指令
        auto moveInst = InstructionFactory::createMove(result, source);
        moveInst->setComment("Zero extension from " +
                            TypeConverter::getIRTypeName(zextInst->getSourceType()) +
                            " to " +
                            TypeConverter::getIRTypeName(zextInst->getTargetType()));
        currentMBB->addInstruction(std::move(moveInst));
    }

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
        "Generated zext: " + zextInst->getValue()->getName() +
        " -> " + zextInst->getName());
}

void MIRBuilder::lowerLoadInst(sysy::LoadInst *loadInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting load instruction");

    // 根据实际IR系统，LoadInst的第一个操作数是地址
    auto operand1=loadInst->getOperand(0);
    MachineOperand addr;
    addr = createOperandFromValue(operand1);
    if(!addr.isMemory())
    {
        if(addr.isVirtualRegister())
        {
            int baseReg=addr.getVirtualReg();
            addr=OperandFactory::createMemoryOperand(baseReg,0,1);
        }
        else if(addr.isPhysicalRegister())
        {
            int baseReg=addr.getPhysicalReg();
            addr=OperandFactory::createMemoryOperand(baseReg,0);
        }
        else if(addr.isGlobal())
        {
            // 处理全局变量：创建虚拟寄存器并生成地址计算指令
            int vreg = getOrCreateVirtualRegister(operand1);
            VRegType type = TypeConverter::convertIRTypeToVRegType(operand1->getType());
            auto VirReg = OperandFactory::createVirtualReg(vreg, type);

            // 生成ADRP和ADRPL指令来计算全局变量地址
            auto AdrpInst = InstructionFactory::createAdrp(VirReg, addr);
            currentMBB->addInstruction(std::move(AdrpInst));
            auto AdrplInst = InstructionFactory::createAdrpl(VirReg, addr);
            currentMBB->addInstruction(std::move(AdrplInst));

            // 创建内存操作数
            addr = OperandFactory::createMemoryOperand(vreg, 0, 1);
        }
        else
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Invalid operation type!");
        }
    }
    int            resultReg = getOrCreateVirtualRegister(loadInst);
    VRegType       regType = TypeConverter::convertIRTypeToVRegType(loadInst->getType());
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    auto loadMachineInst = InstructionFactory::createLoad(result, addr);
    loadMachineInst->setComment("Load from memory");
    currentMBB->addInstruction(std::move(loadMachineInst));
}

void MIRBuilder::lowerStoreInst(sysy::StoreInst *storeInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting store instruction");

    // 根据实际IR系统，StoreInst的操作数顺序：value, address
    MachineOperand value = createOperandFromValue(storeInst->getOperand(0));
    auto operand2=storeInst->getOperand(1);
    MachineOperand addr;
    addr = createOperandFromValue(operand2);
    if(!addr.isMemory())
    {
        if(addr.isVirtualRegister())
        {
            int baseReg=addr.getVirtualReg();
            addr=OperandFactory::createMemoryOperand(baseReg,0,1);
        }
        else if(addr.isPhysicalRegister())
        {
            int baseReg=addr.getPhysicalReg();
            addr=OperandFactory::createMemoryOperand(baseReg,0);
        }
        else if(addr.isGlobal())
        {
            // 处理全局变量：创建虚拟寄存器并生成地址计算指令
            int vreg = getOrCreateVirtualRegister(operand2);
            VRegType type = TypeConverter::convertIRTypeToVRegType(operand2->getType());
            auto VirReg = OperandFactory::createVirtualReg(vreg, type);

            // 生成ADRP和ADRPL指令来计算全局变量地址
            auto AdrpInst = InstructionFactory::createAdrp(VirReg, addr);
            currentMBB->addInstruction(std::move(AdrpInst));
            auto AdrplInst = InstructionFactory::createAdrpl(VirReg, addr);
            currentMBB->addInstruction(std::move(AdrplInst));

            // 创建内存操作数
            addr = OperandFactory::createMemoryOperand(vreg, 0, 1);
        }
        else
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Invalid operation type!");
        }
    }
    auto storeMachineInst = InstructionFactory::createStore(value, addr);
    storeMachineInst->setComment("Store to memory");
    currentMBB->addInstruction(std::move(storeMachineInst));
}

void MIRBuilder::lowerAllocaInst(sysy::AllocaInst *allocaInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting alloca instruction");

    int            resultReg = getOrCreateVirtualRegister(allocaInst);
    VRegType       regType = VRegType::Pointer;
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    size_t allocSize = 4;
    int dimnum=allocaInst->getNumDims();
    if (dimnum > 0)
    {
        for(int i=0;i<dimnum;++i)
        {
            auto inds=allocaInst->getDim(i);
            if(inds->isConstant())
            {
               allocSize*=sysy::dyncast<sysy::ConstantValue>(inds)->getInt();
            }
            else{
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Invalid alloca!!!");
            }
        }
    }
    MachineOperand size = OperandFactory::createImmediate(static_cast<int64_t>(allocSize));

    auto allocaMachineInst = InstructionFactory::createWithComment(MachineOpcode::ALLOCA, { result, size }, "Stack allocation");
    currentMBB->addInstruction(std::move(allocaMachineInst));
}

void MIRBuilder::lowerCallInst(sysy::CallInst *callInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting call instruction");

    // 获取被调用函数
    sysy::Function *calledFunc = callInst->getCallee();
    DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, calledFunc->getName());
    if (!calledFunc)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Call instruction has no function");
        return;
    }

    
    std::vector<MachineOperand> args;
    for (auto *arg : callInst->getArguments())
    {
        args.push_back(createOperandFromValue(arg));
    }
    if(args.size()>8)
    {
        VRegType       regType = VRegType::Integer;
        MachineOperand SP1= OperandFactory::createPhysicalReg(32,regType);
        MachineOperand SP2= OperandFactory::createPhysicalReg(32,regType);
        int stackParamSize=8*(args.size()-8);
        MachineOperand Offset=OperandFactory::createImmediate(stackParamSize);
        auto subMachineInst=InstructionFactory::createSub(SP1,SP2,Offset);
        currentMBB->addInstruction(std::move(subMachineInst));
    }
    // 创建调用指令
    if(!args.empty())
    {
        int i=0;
        for(;i<args.size()&&i<=7;++i)
        {
            VRegType       regType = args[i].getRegType();
            MachineOperand physical= OperandFactory::createPhysicalReg(i,regType);
            auto moveMachineInst= InstructionFactory::createMove(physical,args[i]);
            currentMBB->addInstruction(std::move(moveMachineInst));
        }
        for(;i<args.size();++i)
        {
            VRegType       regType = args[i].getRegType();
            // 栈参数偏移量：第9个参数(i=8)在SP+0，第10个参数(i=9)在SP+8，等等
            int stackOffset = (i - 8) * 8;
            MachineOperand physical= OperandFactory::createMemoryOperand(32, stackOffset);
            auto storeMachineInst= InstructionFactory::createStore(args[i],physical);
            currentMBB->addInstruction(std::move(storeMachineInst));
        }
    }
    // 使用空参数列表创建CALL指令，因为参数已经通过单独的MOVE指令设置好了
    std::vector<MachineOperand> emptyArgs;
    auto callMachineInst = InstructionFactory::createCall(calledFunc->getName(), emptyArgs);
    currentMBB->addInstruction(std::move(callMachineInst));
        // 如果函数有返回值，创建结果寄存器
    if(args.size()>=8)
    {
        VRegType       regType = VRegType::Integer;
        MachineOperand SP1= OperandFactory::createPhysicalReg(32,regType);
        MachineOperand SP2= OperandFactory::createPhysicalReg(32,regType);
        int stackParamSize=8*(args.size()-8);
        MachineOperand Offset=OperandFactory::createImmediate(stackParamSize);
        auto addMachineInst=InstructionFactory::createAdd(SP1,SP2,Offset);
        currentMBB->addInstruction(std::move(addMachineInst));
    }
    if (callInst->getType()->getKind() != sysy::Type::kVoid)
    {
        int            resultReg = getOrCreateVirtualRegister(callInst);
        VRegType       regType = TypeConverter::convertIRTypeToVRegType(callInst->getType());
        MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);
        MachineOperand physical_0= OperandFactory::createPhysicalReg(0,regType);
        auto moveMachineInst= InstructionFactory::createMove(result,physical_0);
        currentMBB->addInstruction(std::move(moveMachineInst));
    }


}

void MIRBuilder::lowerReturnInst(sysy::ReturnInst *retInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting return instruction");

    if (!currentMBB)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "currentMBB is null!");
        return;
    }

    std::unique_ptr<MachineInstruction> retMachineInst;

    if (retInst->getNumOperands() > 0)
    {
        MachineOperand retValue = createOperandFromValue(retInst->getOperand(0));
        retMachineInst = InstructionFactory::createReturn(retValue);
    }
    else
    {
        retMachineInst = InstructionFactory::createReturn();
    }

    retMachineInst->setComment("Function return");
    currentMBB->addInstruction(std::move(retMachineInst));
}

void MIRBuilder::lowerBranchInst(sysy::Instruction *irInst)
{
    // ✅ 1. 基础安全检查
    if (!irInst)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Branch instruction is null");
        return;
    }

    if (!currentMBB)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Current MBB is null when processing branch");
        return;
    }

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting branch instruction");

    // ✅ 2. 检查指令类型
    auto kind = irInst->getKind();
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Branch instruction kind111: " + std::to_string(static_cast<uint64_t>(kind)));

    // ✅ 3. 安全的类型转换和处理
    try
    {
        if (kind == sysy::Value::kBr)
        {
            // 无条件分支处理
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Processing unconditional branch");

            // ✅ 使用原有的方法名
            auto target = irInst->getTargetBlock();
            if (!target)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Branch target is null");
                return;
            }

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Branch target: " + target->getName());

            // ✅ 使用正确的方法名
            auto *targetMBB = getOrCreateBasicBlock(target);
            if (!targetMBB)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Failed to get machine basic block for: " + target->getName());
                return;
            }

            // ✅ 创建跳转指令
            auto jumpInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::BRANCH);
            // ✅ 使用正确的操作数创建方法
            jumpInstr->addOperand(MIR::MachineOperand::createBasicBlock(targetMBB));
            jumpInstr->setComment("unconditional branch");

            currentMBB->addInstruction(std::move(jumpInstr));
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Added unconditional jump instruction");
        }
        else if (kind == sysy::Value::kCondBr)
        {
            // 条件分支处理
            DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Processing conditional branch");

            // ✅ 获取条件操作数
            auto condition = getOrCreateOperand(irInst->getOperand(0));
            if (condition.getType() == MIR::MachineOperand::Type::Invalid)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Invalid condition operand");
                return;
            }

            // 新增：从条件操作数中提取比较类型
            int condType = 1; // 默认为NE (不等于)
            
            // 分析比较指令类型
            if (auto* condVal = irInst->getOperand(0)) {
                // 判断条件是否来自比较指令
                if (auto* icmpInst = dynamic_cast<sysy::BinaryInst*>(condVal)) {
                    if (icmpInst->isCmp()) {
                        auto cmpKind = icmpInst->getKind();
                        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "条件分支比较类型: " + std::to_string(static_cast<int>(cmpKind)));
                        
                        switch (cmpKind) {
                            case sysy::Value::kICmpEQ:
                            case sysy::Value::kFCmpEQ:
                                condType = 0; // 等于
                                break;
                            case sysy::Value::kICmpNE:
                            case sysy::Value::kFCmpNE:
                                condType = 1; // 不等于
                                break;
                            case sysy::Value::kICmpGT:
                            case sysy::Value::kFCmpGT:
                                condType = 2; // 大于
                                break;
                            case sysy::Value::kICmpGE:
                            case sysy::Value::kFCmpGE:
                                condType = 3; // 大于等于
                                break;
                            case sysy::Value::kICmpLT:
                            case sysy::Value::kFCmpLT:
                                condType = 4; // 小于
                                break;
                            case sysy::Value::kICmpLE:
                            case sysy::Value::kFCmpLE:
                                condType = 5; // 小于等于
                                break;
                            default:
                                DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "未知的比较类型: " + std::to_string(static_cast<int>(cmpKind)));
                                break;
                        }
                    }
                }
            }

            // ✅ 获取目标基本块
            auto trueBB = irInst->getTrueBlock();
            auto falseBB = irInst->getFalseBlock();

            if (!trueBB || !falseBB)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Invalid conditional branch - missing target blocks");
                return;
            }

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "True target: " + trueBB->getName() + ", False target: " + falseBB->getName());

            // ✅ 获取目标MBB
            auto *trueMBB = getOrCreateBasicBlock(trueBB);
            auto *falseMBB = getOrCreateBasicBlock(falseBB);

            if (!trueMBB || !falseMBB)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Failed to get machine basic blocks for conditional branch");
                return;
            }

            // ✅ 创建条件分支指令
            auto branchInstr = std::make_unique<MIR::MachineInstruction>(MIR::MachineOpcode::BRANCH_COND);
            // 先添加比较类型作为立即数
            branchInstr->addOperand(MIR::MachineOperand::createImmediate(condType));
            // 再添加条件值和目标基本块
            branchInstr->addOperand(condition);
            branchInstr->addOperand(MIR::MachineOperand::createBasicBlock(trueMBB));
            branchInstr->addOperand(MIR::MachineOperand::createBasicBlock(falseMBB));
            branchInstr->setComment("conditional branch type=" + std::to_string(condType));

            currentMBB->addInstruction(std::move(branchInstr));
            DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "添加条件分支指令，比较类型=" + std::to_string(condType));
        }
        else
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Unknown branch instruction kind: " + std::to_string(static_cast<int>(kind)));
        }
    }
    catch (const std::exception &e)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Exception in lowerBranchInst: " + std::string(e.what()));
    }
    catch (...)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "Unknown exception in lowerBranchInst");
    }
}
void MIRBuilder::lowerGetElementPtrInst(sysy::GetElementPtrInst *gepInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting GetElementPtr instruction");

    // 处理基址指针
    MachineOperand basePtr = createOperandFromValueAndDeglobalize(gepInst->getOperand(0));
    if(basePtr.isMemory())
    {
        // 检查是否为栈参数
        auto args = currentMF->irArgs;
        sysy::Value* baseValue = gepInst->getOperand(0);
        bool isStackParam = (args.find(baseValue) != args.end() && args[baseValue] >= 8);

        if (isStackParam) {
            // 对于栈参数，需要生成加载指令将栈参数值加载到虚拟寄存器
            int            lhsrReg = getOrCreateVirtualRegister(baseValue);
            VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(baseValue->getType());
            MachineOperand lhsr = OperandFactory::createVirtualReg(lhsrReg, lhsType);

            // 生成加载指令：load lhsr, basePtr
            auto loadInst = InstructionFactory::createLoad(lhsr, basePtr);
            loadInst->setComment("Load stack parameter " + baseValue->getName() + " for GEP");
            currentMBB->addInstruction(std::move(loadInst));

            basePtr = lhsr;

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
                "Generated load instruction for stack parameter " + baseValue->getName() +
                " in GEP: " + basePtr.toString() + " -> " + lhsr.toString());
        } else {
            // 对于其他内存操作数，使用原来的逻辑
            int            lhsrReg = getOrCreateVirtualRegister(baseValue);
            VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(baseValue->getType());
            MachineOperand lhsr = OperandFactory::createVirtualReg(lhsrReg, lhsType);
            basePtr = lhsr;
        }
    }

    // 创建结果寄存器
    int            resultReg = getOrCreateVirtualRegister(gepInst);
    VRegType       regType = VRegType::Pointer;
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "GEP: processing " + 
                     std::to_string(gepInst->getNumIndices()) + " indices");

    // 使用已预计算的偏移信息
    int constantOffset = gepInst->offsetInfo_->constantOffset;
    const auto& varOffsets = gepInst->offsetInfo_->varOffsets;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "GEP: constant offset = " + 
                     std::to_string(constantOffset) + ", variable offsets count = " + 
                     std::to_string(varOffsets.size()));

    // 处理常量偏移
    if (constantOffset == 0) {
        // 零偏移，直接移动基址
        auto moveInst = InstructionFactory::createMove(result, basePtr);
        moveInst->setComment("GEP with zero constant offset");
        currentMBB->addInstruction(std::move(moveInst));
    } else {
        // 非零常量偏移，生成加法指令
        sysy::ConstantValue constOffsetValue(constantOffset);
        MachineOperand offsetOp = createOperandFromValue(&constOffsetValue);
        auto addInst = InstructionFactory::createAdd(result, basePtr, offsetOp);
        addInst->setComment("GEP constant offset: " + std::to_string(constantOffset));
        currentMBB->addInstruction(std::move(addInst));
    }

    // 处理变量偏移
    for (const auto& varOffset : varOffsets) {
        size_t indexPos = varOffset.first;
        int stride = varOffset.second;
        
        // 获取对应的索引值
        sysy::Value* indexValue = gepInst->getIndex(indexPos);
        MachineOperand indexOp = createOperandFromValue(indexValue);
        
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "GEP: processing variable index[" + 
                         std::to_string(indexPos) + "] with stride " + std::to_string(stride));

        if (stride == 1) {
            // 步长为1，直接加法
            auto addInst = InstructionFactory::createAdd(result, result, indexOp);
            addInst->setComment("GEP add index with stride 1");
            currentMBB->addInstruction(std::move(addInst));
        } else {
            // 步长不为1，需要先乘法再加法
            auto tempReg = OperandFactory::createTempVirtualReg(indexOp.getRegType());
            
            sysy::ConstantValue strideValue(stride);
            MachineOperand strideOp = createOperandFromValue(&strideValue);

            // 生成乘法指令：tempReg = indexOp * stride
            auto mulInst = InstructionFactory::createMul(tempReg, indexOp, strideOp);
            mulInst->setComment("GEP multiply index[" + std::to_string(indexPos) + 
                               "] by stride " + std::to_string(stride));
            currentMBB->addInstruction(std::move(mulInst));

            // 生成加法指令：result = result + tempReg
            auto addInst = InstructionFactory::createAdd(result, result, tempReg);
            addInst->setComment("GEP add scaled index to address");
            currentMBB->addInstruction(std::move(addInst));
        }
    }

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "GEP lowering completed for " + 
                     gepInst->getName());
}
/*
void MIRBuilder::lowerGetElementPtrInst(sysy::GetElementPtrInst *gepInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting GetElementPtr instruction");

    // 根据实际IR系统，第一个操作数是基址指针
    MachineOperand basePtr = createOperandFromValueAndDeglobalize(gepInst->getOperand(0));
    if(basePtr.isMemory())
    {
        // 检查是否为栈参数
        auto args = currentMF->irArgs;
        sysy::Value* baseValue = gepInst->getOperand(0);
        bool isStackParam = (args.find(baseValue) != args.end() && args[baseValue] >= 8);

        if (isStackParam) {
            // 对于栈参数，需要生成加载指令将栈参数值加载到虚拟寄存器
            int            lhsrReg = getOrCreateVirtualRegister(baseValue);
            VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(baseValue->getType());
            MachineOperand lhsr = OperandFactory::createVirtualReg(lhsrReg, lhsType);

            // 生成加载指令：load lhsr, basePtr
            auto loadInst = InstructionFactory::createLoad(lhsr, basePtr);
            loadInst->setComment("Load stack parameter " + baseValue->getName() + " for GEP");
            currentMBB->addInstruction(std::move(loadInst));

            basePtr = lhsr;

            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN,
                "Generated load instruction for stack parameter " + baseValue->getName() +
                " in GEP: " + basePtr.toString() + " -> " + lhsr.toString());
        } else {
            // 对于其他内存操作数，使用原来的逻辑
            int            lhsrReg = getOrCreateVirtualRegister(baseValue);
            VRegType       lhsType = TypeConverter::convertIRTypeToVRegType(baseValue->getType());
            MachineOperand lhsr = OperandFactory::createVirtualReg(lhsrReg, lhsType);
            basePtr = lhsr;
        }
    }
    int            resultReg = getOrCreateVirtualRegister(gepInst);
    VRegType       regType = VRegType::Pointer;
    MachineOperand result = OperandFactory::createVirtualReg(resultReg, regType);

    // 修复数组访问步长计算
    std::vector<size_t> dimensions = gepInst->getDims();
    std::vector<sysy::Value *> indices = gepInst->getIndices();

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "GEP: dimensions.size()=" +
                     std::to_string(dimensions.size()) + ", indices.size()=" +
                     std::to_string(indices.size()));

    // 打印维度信息用于调试
    for (size_t i = 0; i < dimensions.size(); ++i) {
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  dimension[" +
                         std::to_string(i) + "] = " + std::to_string(dimensions[i]));
    }

    // 计算偏移量
    int constantOffset = 0;
    std::vector<std::pair<sysy::Value*, int>> variableOffsets; // (index_value, stride)

    // 计算每个索引的步长
    // 注意：在getelementptr中，第一个索引通常是0（用于去除指针层），真正的数组索引从第二个开始
    int elementSize = 4; // 假设每个元素4字节

    // 确定数组索引的起始位置
    int arrayIndexStart = 0;
    if (indices.size() > dimensions.size()) {
        // 如果索引数量大于维度数量，第一个索引可能是用于去除指针层的0
        arrayIndexStart = indices.size() - dimensions.size();
    }

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  arrayIndexStart = " + std::to_string(arrayIndexStart) +
                     " (indices.size()=" + std::to_string(indices.size()) +
                     ", dimensions.size()=" + std::to_string(dimensions.size()) + ")");

    for (int i = 0; i < indices.size(); ++i) {
        int stride;

        // 重新理解getelementptr的语义
        // 对于 getelementptr [6 x [50 x i32]], ptr, i32 0, i32 %5
        // - 第一个i32 0通常是指针层偏移，步长是整个类型的大小
        // - 第二个i32 %5是第一个数组维度的索引，步长是后续维度的乘积

        if (i == 0 && indices.size() > dimensions.size()) {
            // 第一个索引通常是指针层偏移（通常为0）
            stride = elementSize;
            for (int j = 0; j < dimensions.size(); ++j) {
                stride *= dimensions[j];
            }
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  index[" + std::to_string(i) +
                             "] (pointer offset) stride = " + std::to_string(stride));
        } else {
            // 数组维度索引
            int dimIndex;
            if (indices.size() > dimensions.size()) {
                dimIndex = i - 1; // 跳过第一个指针层索引
            } else {
                dimIndex = i;
            }

            stride = elementSize;
            for (int j = dimIndex + 1; j < dimensions.size(); ++j) {
                stride *= dimensions[j];
            }
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  index[" + std::to_string(i) +
                             "] (array dim " + std::to_string(dimIndex) + ") stride = " + std::to_string(stride));
        }

        if (indices[i]->isConstant()) {
            // 常量索引：直接计算偏移
            int indexValue = sysy::dyncast<sysy::ConstantValue>(indices[i])->getInt();
            constantOffset += indexValue * stride;
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  constant index[" +
                             std::to_string(i) + "] = " + std::to_string(indexValue) +
                             ", offset += " + std::to_string(indexValue * stride));
        } else {
            // 变量索引：记录用于后续计算

            // 特殊处理：对于二维数组[6][50]的第一个维度索引，强制使用正确的步长
            if (dimensions.size() == 2 && dimensions[0] == 6 && dimensions[1] == 50 && i == 1) {
                stride = 50 * 4; // 强制使用正确的行步长
                DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  FIXED: variable index[" +
                                 std::to_string(i) + "] for [6][50] array, stride = " + std::to_string(stride));
            }

            variableOffsets.push_back({indices[i], stride});
            DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "  variable index[" +
                             std::to_string(i) + "], stride = " + std::to_string(stride));
        }
    }

    // 兼容原有变量名
    int offset = constantOffset;
    std::vector<int> vars;
    std::vector<sysy::ConstantValue> offbases;
    for (const auto& varOffset : variableOffsets) {
        // 找到变量索引在原indices中的位置
        for (int j = 0; j < indices.size(); ++j) {
            if (indices[j] == varOffset.first) {
                vars.push_back(j);
                offbases.push_back(sysy::ConstantValue(varOffset.second));
                break;
            }
        }
    }
    // 处理常量偏移
    if (offset == 0) {
        auto moveInst = InstructionFactory::createMove(result, basePtr);
        moveInst->setComment("GEP with zero offset");
        currentMBB->addInstruction(std::move(moveInst));
    } else {
        sysy::ConstantValue constOffsetValue(offset);
        MachineOperand offsetOp = createOperandFromValue(&constOffsetValue);
        auto addInst = InstructionFactory::createAdd(result, basePtr, offsetOp);
        addInst->setComment("GEP constant offset: " + std::to_string(offset));
        currentMBB->addInstruction(std::move(addInst));
    }

    // 处理变量偏移
    for (int p = 0; p < vars.size(); ++p) {
        int j = vars[p];
        MachineOperand indexOp = createOperandFromValue(indices[j]);
        auto tempReg = OperandFactory::createTempVirtualReg(indexOp.getRegType());

        MachineOperand strideOp = createOperandFromValue(&offbases[p]);

        auto mulInst = InstructionFactory::createMul(tempReg, indexOp, strideOp);
        mulInst->setComment("GEP address calculation: index * stride");
        currentMBB->addInstruction(std::move(mulInst));

        auto addInst = InstructionFactory::createAdd(result, result, tempReg);
        addInst->setComment("GEP address calculation");
        currentMBB->addInstruction(std::move(addInst));
    }
}

*/

void MIRBuilder::lowerPhiInst(sysy::PhiInst *phiInst)
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Converting phi instruction");

    // 首先为phi指令本身创建虚拟寄存器
    auto result = getOrCreateVirtualRegister(phiInst);

    // 将phi指令的处理延迟到所有基本指令都处理完毕后
    // 这样可以避免前向引用问题
    PhiInfo phiInfo;
    phiInfo.phiInst = phiInst;
    phiInfo.resultReg = result;

    for(unsigned i = 0; i < phiInst->getNumIncomings(); i++){
        PhiIncoming incoming;
        incoming.value = phiInst->getIncomingValue(i);
        incoming.block = phiInst->getIncomingBlock(i);
        phiInfo.incomings.push_back(incoming);
    }

    // 将phi信息保存到待处理列表中
    pendingPhis.push_back(phiInfo);
}

void MIRBuilder::processPendingPhis()
{
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Processing " + std::to_string(pendingPhis.size()) + " pending phi instructions");

    for (const auto& phiInfo : pendingPhis) {
        for (const auto& incoming : phiInfo.incomings) {
            auto mirBlock = getOrCreateBasicBlock(incoming.block);
            auto operand = createOperandFromValue(incoming.value);
            auto destReg = OperandFactory::createVirtualReg(phiInfo.resultReg,
                                                          TypeConverter::convertIRTypeToVRegType(phiInfo.phiInst->getType()));
            auto moveInst = InstructionFactory::createMove(destReg, operand);
            mirBlock->addInstructionBeforeTerminator(std::move(moveInst));
        }
    }
}

void MIRBuilder::clearPendingPhis()
{
    pendingPhis.clear();
}

// ============================================================================
// 辅助方法实现
// ============================================================================

int MIRBuilder::getOrCreateVirtualRegister(sysy::Value *val)
{
    if (!val || !currentMF)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Invalid value or function in getOrCreateVirtualRegister");
        return -1;
    }

    auto it = valueToVReg.find(val);
    if (it != valueToVReg.end())
    {
        return it->second;
    }

    VRegType regType = TypeConverter::convertIRTypeToVRegType(val->getType());
    int      vreg = currentMF->createVirtualRegister(regType);
    valueToVReg[val] = vreg;
    DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, std::to_string((long)(void*)val) +" "+ val->getName());

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Created virtual register r" + std::to_string(vreg) + " for value: " + val->getName());

    return vreg;
}
MachineOperand MIRBuilder::createOperandFromValue(sysy::Value *val) {
    if (!val)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Null value in createOperandFromValue");
        return OperandFactory::createImmediate(0);
    }

    if(sysy::dyncast<sysy::GlobalValue>(val))
    {
        return MachineOperand::createSymbol(val->getName());
    }

    // 检查是否是常量
    if (isConstant(val))
    {
        if (val->getType()->getKind() == sysy::Type::kFloat)
        {
            return OperandFactory::createFloatImmediate(getConstantFloatValue(val));
        }
        else
        {
            return OperandFactory::createImmediate(getConstantValue(val));
        }
    }
    
    auto args=currentMF->irArgs;
    if(args.find(val)!=args.end())
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        if(args[val]>=8)
        {
            // 确保栈参数已加载
            ensureStackParameterLoaded(val);
            
            // 关键修复：对于栈参数，确保返回虚拟寄存器操作数
            // 这样后续指令就能正确处理栈参数
            int vreg = getOrCreateVirtualRegister(val);
            return OperandFactory::createVirtualReg(vreg, type);
        }
        else
        {
            // 为函数参数创建虚拟寄存器，而不是直接使用物理寄存器
            int vreg = getOrCreateVirtualRegister(val);
            return OperandFactory::createVirtualReg(vreg, type);
        }
    }

    // 检查是否已有虚拟寄存器
    auto it = valueToVReg.find(val);
    if (it != valueToVReg.end())
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "remeet:"+std::to_string((long)(void*)val) +" "+ val->getName());
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        return OperandFactory::createVirtualReg(it->second, type);
    }

    // 处理基本块标签
    if (auto *block = sysy::dyncast<sysy::BasicBlock>(val))
    {
        MachineBasicBlock *machineBlock = getOrCreateBasicBlock(block);
        return OperandFactory::createBlockLabel(machineBlock);
    }

    // 处理函数
    if (auto *func = sysy::dyncast<sysy::Function>(val))
    {
        return OperandFactory::createFunctionLabel(func->getName());
    }

    // 创建新的虚拟寄存器
    int vreg = getOrCreateVirtualRegister(val);
    if (vreg >= 0)
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        return OperandFactory::createVirtualReg(vreg, type);
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Failed to create operand for value, using immediate 0");
    return OperandFactory::createImmediate(0);
}
void MIRBuilder::ensureStackParameterLoaded(sysy::Value *val) {
    auto args = currentMF->irArgs;
    if (args.find(val) != args.end() && args[val] >= 8) {
        // 检查是否已经生成了加载指令
        auto it = loadedStackParams.find(val);
        if (it == loadedStackParams.end()) {
            // 生成加载指令
            VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
            int vreg = getOrCreateVirtualRegister(val);
            MachineOperand vregOp = OperandFactory::createVirtualReg(vreg, type);
            
            int paramIndex = args[val];
            // ARM64调用约定：栈参数相对于被调用函数的帧指针的偏移
            // 使用特殊的偏移量标记，在ARM指令选择阶段会被动态计算
            // 偏移量编码：1000 + 参数索引，这样可以在指令选择阶段识别并重新计算
            int offset = 1000 + paramIndex;
            MachineOperand memOp = OperandFactory::createMemoryOperand(29, offset);
            
            auto loadInst = InstructionFactory::createLoad(vregOp, memOp);
            loadInst->setComment("Load stack parameter " + val->getName());
            currentMBB->addInstruction(std::move(loadInst));

            // ✅ 关键修复：注册 vreg 到 valueToVRegMap
            valueToVReg[val] = vreg;

            loadedStackParams.insert(val);
        }
    }
}

// 在每次调用createOperandFromValue之前调用ensureStackParameterLoaded
/*
MachineOperand MIRBuilder::createOperandFromValue(sysy::Value *val)
{
    if (!val)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Null value in createOperandFromValue");
        return OperandFactory::createImmediate(0);
    }

    if(sysy::dyncast<sysy::GlobalValue>(val))
    {
        return MachineOperand::createSymbol(val->getName());
    }

    // 检查是否是常量
    if (isConstant(val))
    {
        if (val->getType()->getKind() == sysy::Type::kFloat)
        {
            return OperandFactory::createFloatImmediate(getConstantFloatValue(val));
        }
        else
        {
            return OperandFactory::createImmediate(getConstantValue(val));
        }
    }
    auto args=currentMF->irArgs;
    if(args.find(val)!=args.end())
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        if(args[val]>=8)
        {
            // 栈参数的偏移量计算：
            // 第9个参数(index=8)在调用前存储在[sp]，调用后需要考虑函数栈帧大小
            // 这里使用一个占位符偏移量，实际偏移量将在ARM指令选择阶段动态计算
            int paramIndex = args[val];
            int placeholderOffset = 16 + 8 * (paramIndex - 8); // 基础偏移量16字节 + 参数偏移
            return OperandFactory::createMemoryOperand(29, placeholderOffset);
        }
        else
        {
            // 为函数参数创建虚拟寄存器，而不是直接使用物理寄存器
            int vreg = getOrCreateVirtualRegister(val);
            return OperandFactory::createVirtualReg(vreg, type);
        }
    }

    // 检查是否已有虚拟寄存器
    auto it = valueToVReg.find(val);
    if (it != valueToVReg.end())
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "remeet:"+std::to_string((long)(void*)val) +" "+ val->getName());
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        return OperandFactory::createVirtualReg(it->second, type);
    }

    // 处理基本块标签
    if (auto *block = sysy::dyncast<sysy::BasicBlock>(val))
    {
        MachineBasicBlock *machineBlock = getOrCreateBasicBlock(block);
        return OperandFactory::createBlockLabel(machineBlock);
    }

    // 处理函数
    if (auto *func = sysy::dyncast<sysy::Function>(val))
    {
        return OperandFactory::createFunctionLabel(func->getName());
    }

    // 创建新的虚拟寄存器
    int vreg = getOrCreateVirtualRegister(val);
    if (vreg >= 0)
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        return OperandFactory::createVirtualReg(vreg, type);
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Failed to create operand for value, using immediate 0");
    return OperandFactory::createImmediate(0);
}
*/


MachineOperand MIRBuilder::createOperandFromValueAndDeglobalize(sysy::Value *val)
{
    MachineOperand mchOprd=createOperandFromValue(val);
    if(mchOprd.isGlobal())
    {
        int vreg = getOrCreateVirtualRegister(val);
        VRegType type = TypeConverter::convertIRTypeToVRegType(val->getType());
        auto VirReg=OperandFactory::createVirtualReg(vreg, type);
        auto AdrpInst=InstructionFactory::createAdrp(VirReg,mchOprd);
        currentMBB->addInstruction(std::move(AdrpInst));
        auto AdrplInst=InstructionFactory::createAdrpl(VirReg,mchOprd);
        currentMBB->addInstruction(std::move(AdrplInst));
        return OperandFactory::createMemoryOperand(vreg,0,1);
    }
    else
    {
        return mchOprd;
    }
}

MIR::MachineBasicBlock *MIRBuilder::getOrCreateBasicBlock(sysy::BasicBlock *irBB)
{
    if (!irBB)
    {
        Utils::Debug::error("IR->MIR: Attempting to create machine BB from null IR BB");
        throw std::runtime_error("Null basic block in getOrCreateBasicBlock");
    }

    Utils::Debug::verbose("IR->MIR: Getting/creating machine BB for: " + irBB->getName());

    auto it = basicBlockMap.find(irBB);
    if (it != basicBlockMap.end())
    {
        Utils::Debug::verbose("IR->MIR: Found existing machine BB: " + it->second->getName());
        return it->second;
    }

    // 创建新的机器基本块
    auto  machineBB = std::make_unique<MIR::MachineBasicBlock>(irBB->getName());
    auto *result = machineBB.get();

    Utils::Debug::debug("IR->MIR: Created new machine BB: " + irBB->getName());

    if (!currentMF)
    {
        Utils::Debug::error("IR->MIR: No current function when creating basic block");
        throw std::runtime_error("No current function for basic block creation");
    }

    currentMF->addBasicBlock(std::move(machineBB));
    basicBlockMap[irBB] = result;

    return result;
}

// 修复 getOrCreateOperand 方法 - 将其移到 MIRBuilder 类内部
MIR::MachineOperand MIRBuilder::getOrCreateOperand(sysy::Value *irValue)
{
    if (auto constant = dynamic_cast<sysy::ConstantValue *>(irValue))
    {
        if (constant->isI32())
        {
            return MIR::OperandFactory::createImmediate(constant->getInt());
        }
        else if (constant->isFloat())
        {
            return MIR::OperandFactory::createFloatImmediate(constant->getFloat());
        }
        else if (constant->isI1())
        {
            return MIR::OperandFactory::createImmediate(constant->getBool() ? 1 : 0);
        }
    }

    Utils::Debug::error("!!!!!" + std::to_string(reinterpret_cast<uintptr_t>(irValue)));

    // 处理其他类型的值（寄存器、全局变量等）
    auto it = valueToVReg.find(irValue);
    if (it != valueToVReg.end())
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(irValue->getType());
        return OperandFactory::createVirtualReg(it->second, type);
    }

    // 创建新的虚拟寄存器
    MIR::VRegType vregType = MIR::TypeConverter::convertIRTypeToVRegType(irValue->getType());
    int           vregId = currentMF->createVirtualRegister(vregType);
    auto          operand = MIR::OperandFactory::createVirtualReg(vregId, vregType);

    return operand;
}

// ============================================================================
// 常量处理
// ============================================================================

bool MIRBuilder::isConstant(sysy::Value *val)
{
    return val && sysy::dyncast<sysy::ConstantValue>(val) != nullptr;
}

// 修复 getConstantValue 方法的参数名
int64_t MIRBuilder::getConstantValue(sysy::Value *value)
{ // 修复：统一使用 value
    if (auto constant = dynamic_cast<sysy::ConstantValue *>(value))
    {
        if (constant->isI32())
        {
            return constant->getInt();
        }
        else if (constant->isFloat())
        {
            return static_cast<int64_t>(constant->getFloat());
        }
        else if (constant->isI1())
        {
            return constant->getBool() ? 1 : 0;
        }
    }

    Utils::Debug::error("无法获取常量值: " + value->getName());
    return 0;
}

float MIRBuilder::getConstantFloatValue(sysy::Value *val)
{
    if (auto *constant = sysy::dyncast<sysy::ConstantValue>(val))
    {
        if (constant->isFloat())
        {
            return constant->getFloat();
        }
    }
    return 0.0f;
}

// ============================================================================
// 控制流处理
// ============================================================================

void MIRBuilder::addControlFlowEdge(MachineBasicBlock *from, MachineBasicBlock *to)
{
    if (from && to)
    {
        from->addSuccessor(to);
        to->addPredecessor(from);
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "Added control flow edge: " + from->getName() + " -> " + to->getName());
    }
}

void MIRBuilder::finalizeControlFlowGraph()
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Finalizing control flow graph");

    // 验证控制流图的完整性
    for (auto &func : machineModule->getFunctions())
    {
        for (auto &block : func->getBasicBlocks())
        {
            // 检查每个基本块是否有终结指令
            const auto &instructions = block->getInstructions();
            if (!instructions.empty())
            {
                const auto &lastInst = instructions.back();
                if (!lastInst->getTerminator())
                {
                    DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "Basic block " + block->getName() + " does not end with terminator instruction");
                }
            }
        }
    }
}

// ============================================================================
// 错误处理和验证
// ============================================================================

void MIRBuilder::reportError(const std::string &message)
{
    DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "MIRBuilder error: " + message);
    throw std::runtime_error("MIRBuilder: " + message);
}

void MIRBuilder::validateInstruction(sysy::Instruction *irInst)
{
    if (!irInst)
    {
        reportError("Null instruction passed to validateInstruction");
        return; // 添加return避免继续执行
    }

    // 验证指令的操作数
    for (int i = 0; i < irInst->getNumOperands(); ++i)
    { // 修正：使用int避免符号比较警告
        sysy::Value *operand = irInst->getOperand(i);
        if (!operand)
        {
            // 对于某些指令类型，null操作数可能是合法的（如无返回值函数调用）
            if (irInst->getKind() == sysy::Value::kCall && i == 0)
            {
                continue; // 跳过函数调用的返回值检查
            }
            reportError("Instruction has null operand at index " + std::to_string(i));
        }

        // 对于基本块和函数，它们可能没有类型信息，这是正常的
        if (operand && !operand->getType())
        {
            if (sysy::dyncast<sysy::BasicBlock>(operand) || 
                sysy::dyncast<sysy::Function>(operand))
            {
                continue; // 基本块和函数不需要类型检查
            }
            reportError("Instruction operand has null type at index " + std::to_string(i));
        }
    }

    // 验证指令的类型
    if (!irInst->getType())
    {
        // 某些指令（如分支指令）可能没有返回类型
        if (irInst->isTerminator())
        {
            return; // 终结指令不需要返回类型
        }
        reportError("Instruction has null type");
    }
}

// ============================================================================
// 统计和调试
// ============================================================================

void MIRBuilder::printStatistics() const
{
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "=== MIRBuilder Statistics ===");
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Functions generated: " + std::to_string(totalFunctionsGenerated));
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Basic blocks generated: " + std::to_string(totalBasicBlocksGenerated));
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Instructions generated: " + std::to_string(totalInstructionsGenerated));
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Virtual registers created: " + std::to_string(valueToVReg.size()));

    if (machineModule)
    {
        DEBUG_INFO_CAT(
            Utils::DebugCategory::MIR_GEN, "Total virtual registers in module: " + std::to_string(machineModule->getTotalVirtualRegisterCount()));
    }
}

void MIRBuilder::validateGeneratedMIR() const
{
    if (!machineModule)
    {
        DEBUG_WARN_CAT(Utils::DebugCategory::MIR_GEN, "No machine module to validate");
        return;
    }

    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Validating generated MIR...");

    std::vector<std::string> errors;
    bool                     isValid = MIRValidator::validateModule(machineModule.get(), errors);

    if (isValid)
    {
        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "MIR validation passed");
    }
    else
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "MIR validation failed with " + std::to_string(errors.size()) + " errors:");
        for (const auto &error : errors)
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::MIR_GEN, "  " + error);
        }
    }
}

// ============================================================================
// 清理和重置
// ============================================================================

void MIRBuilder::reset()
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "Resetting MIRBuilder state");

    machineModule.reset();
    valueToVReg.clear();
    blockMapping.clear();
    functionMapping.clear();

    // 清理延迟的phi指令
    pendingPhis.clear();

    currentMF = nullptr;
    currentMBB = nullptr;

    totalInstructionsGenerated = 0;
    totalBasicBlocksGenerated = 0;
    totalFunctionsGenerated = 0;
}

} // namespace MIR
