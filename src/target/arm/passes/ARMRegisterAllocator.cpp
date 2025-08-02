/**
 * @file ARMRegisterAllocator.cpp
 * @brief 重构后的ARM寄存器分配器实现
 */

#include "passes/ARMRegisterAllocator.h"
#include "ARM.h"
#include "Debug.h"
#include "Register.h"
#include <algorithm>
#include <memory>

namespace Target
{
namespace ARM
{

    ARMRegisterAllocator::ARMRegisterAllocator()
        : spillSlotOffset(0)
        , totalVirtualRegs(0)
        , totalFPVirtualRegs(0)
        , successfullyAllocated(0)
        , successfullyAllocatedFP(0)
        , spilledRegs(0)
        , spilledFPRegs(0)
    {

        // 初始化分析器
        cfAnalyzer = std::make_unique<Analysis::ARMControlFlowAnalysis>();
        livenessAnalyzer = std::make_unique<Analysis::ARMLivenessAnalysis>();

        // 初始化可用寄存器
        initializeAvailableRegisters();
    }

    bool ARMRegisterAllocator::runOnFunction(ARMFunction *func)
    {
        if (!func)
        {
            Utils::Debug::error("寄存器分配器：空函数指针");
            return false;
        }

        Utils::Debug::debug("开始为函数 " + func->getName() + " 分配寄存器");

        // 设置当前函数
        currentFunc = func;

        // 重置状态
        interferenceGraph.clear();
        fpInterferenceGraph.clear();
        colorMapping.clear();
        fpColorMapping.clear();
        spilledVRegs.clear();
        spilledFPVRegs.clear();
        crossCallLiveVRegs.clear();
        crossCallLiveFPVRegs.clear();
        spillSlotOffset = 0;
        totalVirtualRegs = 0;
        totalFPVirtualRegs = 0;
        successfullyAllocated = 0;
        successfullyAllocatedFP = 0;
        spilledRegs = 0;
        spilledFPRegs = 0;

        // 1. 控制流分析
        auto cfInfo = performControlFlowAnalysis(func);
        if (!cfInfo)
        {
            Utils::Debug::error("控制流分析失败");
            return false;
        }

        // 2. 活跃性分析
        auto livenessInfo = performLivenessAnalysis(func, *cfInfo);
        if (!livenessInfo)
        {
            Utils::Debug::error("活跃性分析失败");
            return false;
        }

        // 3. 寄存器分配（支持溢出处理）
        int  maxAttempts = 100; // 增加最大尝试次数，支持更多溢出（处理极端复杂函数）
        int  attempt = 1;
        bool success = false;

        while (attempt <= maxAttempts && !success)
        {
            success = performRegisterAllocation(func, *livenessInfo, *cfInfo);

            if (!success)
            {
                // 分配失败，处理溢出
                if (!spilledVRegs.empty() || !spilledFPVRegs.empty())
                {
                    int spilledVReg = -1;

                    // 优先处理整数寄存器溢出
                    if (!spilledVRegs.empty())
                    {
                        spilledVReg = *spilledVRegs.begin();
                        Utils::Debug::debug("溢出整数寄存器 " + RegPrinter::formatVReg(spilledVReg));
                    }
                    else if (!spilledFPVRegs.empty())
                    {
                        spilledVReg = *spilledFPVRegs.begin();
                        Utils::Debug::debug("溢出浮点寄存器 " + RegPrinter::formatVReg(spilledVReg));
                    }

                    // 处理单个溢出寄存器
                    handleSpill(func, spilledVReg);

                    // 重新分析活跃性信息（因为插入了新指令）
                    Analysis::ARMLivenessAnalysis livenessAnalysis;
                    livenessInfo = livenessAnalysis.analyze(func, *cfInfo);

                    // 重新分析控制流信息
                    Analysis::ARMControlFlowAnalysis cfAnalysis;
                    cfInfo = cfAnalysis.analyze(func);

                    // 准备下一轮分配
                    attempt++;
                }
                else
                {
                    Utils::Debug::error("寄存器分配失败但没有溢出候选");
                    success = false;
                    break; // 跳出循环
                }
            }
        }

        if (!success)
        {
            Utils::Debug::error("寄存器分配达到最大尝试次数 " + std::to_string(maxAttempts) + "，分配失败");
            return false;
        }

        // 分配成功
        rewriteFunction(func);

        // 收集使用的callee-saved寄存器信息
        collectUsedCalleeSavedRegisters(func);

        // 收集使用的caller-saved寄存器信息
        collectUsedCallerSavedRegisters(func);

        Utils::Debug::debug("函数 " + func->getName() + " 寄存器分配成功");
        return true;
    }

    std::unique_ptr<Analysis::ARMControlFlowInfo> ARMRegisterAllocator::performControlFlowAnalysis(ARMFunction *func)
    {
        return cfAnalyzer->analyze(func);
    }

    std::unique_ptr<Analysis::ARMLivenessInfo> ARMRegisterAllocator::performLivenessAnalysis(
        ARMFunction *func, const Analysis::ARMControlFlowInfo &cfInfo)
    {
        return livenessAnalyzer->analyze(func, cfInfo);
    }

    bool ARMRegisterAllocator::performRegisterAllocation(
        ARMFunction *func, const Analysis::ARMLivenessInfo &livenessInfo, const Analysis::ARMControlFlowInfo &cfInfo)
    {
        // 1. 收集虚拟寄存器并建立类型映射
        std::set<int> intVRegs, fpVRegs;
        collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);

        // 2. 构建干涉图（分别为整数和浮点寄存器）
        buildInterferenceGraph(func, livenessInfo, cfInfo);

        // 3. 排除已经溢出的寄存器
        std::set<int> intVRegsToAllocate, fpVRegsToAllocate;

        for (int vreg : intVRegs)
        {
            if (currentFunc->spilledRegs.count(vreg) == 0)
            {
                intVRegsToAllocate.insert(vreg);
            }
        }

        for (int vreg : fpVRegs)
        {
            if (currentFunc->spilledRegs.count(vreg) == 0)
            {
                fpVRegsToAllocate.insert(vreg);
            }
        }

        totalVirtualRegs = intVRegs.size();
        totalFPVirtualRegs = fpVRegs.size();

        // 4. 分别进行图着色
        bool intSuccess = true;
        bool fpSuccess = true;

        if (!intVRegsToAllocate.empty())
        {
            intSuccess = colorGraph(intVRegsToAllocate);
            successfullyAllocated = colorMapping.size();
        }

        if (!fpVRegsToAllocate.empty())
        {
            fpSuccess = colorFPGraph(fpVRegsToAllocate);
            successfullyAllocatedFP = fpColorMapping.size();
        }

        return intSuccess && fpSuccess;
    }

    void ARMRegisterAllocator::collectVirtualRegistersWithTypes(ARMFunction *func, std::set<int> &intVRegs, std::set<int> &fpVRegs)
    {
        intVRegs.clear();
        fpVRegs.clear();

        // 遍历所有基本块和指令，收集虚拟寄存器
        for (auto &bb : func->getBasicBlocks())
        {
            for (auto &inst : bb->getInstructions())
            {
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                // 检查所有操作数
                for (const auto &operand : armInst->getOperands())
                {
                    if (RegisterManager::isAllocatedRegister(operand.getValue()) && operand.isRegister())
                    {
                        int vreg = operand.getValue();
                        // 使用统一接口查询虚拟寄存器的ARM类型
                        Target::ARM::ARMRegType armRegType = RegisterManager::getRegisterType(vreg);

                        // 根据ARM寄存器类型分类
                        if (armRegType == Target::ARM::ARMRegType::FLOAT)
                        {
                            fpVRegs.insert(vreg);
                        }
                        else
                        {
                            intVRegs.insert(vreg);
                        }
                    }
                    else if (operand.isMemory())
                    {
                        int baseReg = operand.getValue();
                        if (RegisterManager::isAllocatedRegister(baseReg))
                        { // 虚拟寄存器作为基址寄存器
                            // 基址寄存器通常是整数类型
                            intVRegs.insert(baseReg);
                        }
                    }
                }
            }
        }
    }

    // getVRegType 函数已删除，统一使用 RegisterManager::getRegisterType()

    bool ARMRegisterAllocator::isFPInstruction(ARMInstrType instrType) const
    {
        // 判断指令是否为浮点指令
        // 注意：类型转换指令(FCVT, FCVTZS)需要特殊处理，不应该简单标记为浮点指令
        switch (instrType)
        {
        case ::ARM::Opcode::FADD:
        case ::ARM::Opcode::FSUB:
        case ::ARM::Opcode::FMUL:
        case ::ARM::Opcode::FDIV:
        case ::ARM::Opcode::FABS:
        case ::ARM::Opcode::FNEG:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCMP:
        case ::ARM::Opcode::VFADD:
        case ::ARM::Opcode::VFSUB:
        case ::ARM::Opcode::VFMUL:
        case ::ARM::Opcode::VFDIV:
            return true;
        // 移除FCVT和FCVTZS，因为它们需要混合寄存器类型：
        // FCVT: 源操作数是整数寄存器，目标操作数是浮点寄存器
        // FCVTZS: 源操作数是浮点寄存器，目标操作数是整数寄存器
        // case ::ARM::Opcode::FCVT:
        // case ::ARM::Opcode::FCVTZS:
        default:
            return false;
        }
    }

    bool ARMRegisterAllocator::isTypeConversionInstruction(ARMInstrType instrType) const
    {
        // 判断指令是否为类型转换指令，这些指令需要特殊的寄存器分配处理
        switch (instrType)
        {
        case ::ARM::Opcode::SCVTF: // 有符号整数到浮点转换
        case ::ARM::Opcode::FCVTZS: // 浮点到整数转换
            return true;
        default:
            return false;
        }
    }

    void ARMRegisterAllocator::buildInterferenceGraph(
        ARMFunction *func, const Analysis::ARMLivenessInfo &livenessInfo, const Analysis::ARMControlFlowInfo &cfInfo)
    {
        interferenceGraph.clear();
        moveInstructions.clear(); // 清空move指令列表
        fpInterferenceGraph.clear();

        // 1. 基于活跃性分析添加标准干涉边
        for (auto &bb : func->getBasicBlocks())
        {
            ARMBasicBlock *block = bb.get();
            const auto    &blockInfo = livenessInfo.getBlockInfo(block);
            addStandardInterferences(block, blockInfo);
        }

        // 4. 添加函数参数的特殊干涉边
        // addFunctionParameterInterferences(func, livenessInfo);

        // 统计干涉图信息
        int totalEdges = 0;
        for (const auto &[vreg, neighbors] : interferenceGraph)
        {
            totalEdges += neighbors.size();
        }
        totalEdges /= 2; // 每条边被计算了两次

        int totalFPEdges = 0;
        for (const auto &[vreg, neighbors] : fpInterferenceGraph)
        {
            totalFPEdges += neighbors.size();
        }
        totalFPEdges /= 2; // 每条边被计算了两次

        Utils::Debug::debug("干涉图构建完成: 整数寄存器 " + std::to_string(interferenceGraph.size()) + " 个节点, " + std::to_string(totalEdges)
            + " 条边; 浮点寄存器 " + std::to_string(fpInterferenceGraph.size()) + " 个节点, " + std::to_string(totalFPEdges) + " 条边");
    }

    void ARMRegisterAllocator::addStandardInterferences(ARMBasicBlock *block, const Analysis::BlockLivenessInfo &blockInfo)
    {
        // 在基本块出口处同时活跃的变量之间添加干涉边
        const auto &liveOut = blockInfo.liveOut;

        for (auto it1 = liveOut.begin(); it1 != liveOut.end(); ++it1)
        {
            for (auto it2 = std::next(it1); it2 != liveOut.end(); ++it2)
            {
                addInterference(*it1, *it2);
            }
        }

        // 增强的指令级干涉边构建：计算每条指令的精确活跃性
        const auto &instructions = block->getInstructions();
        int         numInstructions = instructions.size();

        if (numInstructions == 0)
            return;

        // 计算指令级活跃性信息
        std::vector<std::set<int>> instructionLiveIn(numInstructions);
        std::vector<std::set<int>> instructionLiveOut(numInstructions);

        // 从基本块出口开始，反向计算每条指令的活跃性
        std::set<int> currentLive = blockInfo.liveOut;

        for (int i = numInstructions - 1; i >= 0; --i)
        {
            ARMInstruction *armInst = static_cast<ARMInstruction *>(instructions[i].get());

            // 指令执行后的活跃变量
            instructionLiveOut[i] = currentLive;

            std::set<int> defs, uses;
            livenessAnalyzer->computeDefUse(armInst, defs, uses);

            // 计算指令执行前的活跃变量：(liveOut - defs) ∪ uses
            std::set<int> newLive = currentLive;

            // 处理函数调用指令
            if (armInst->getType() == ARMInstrType::BL)
            {
                // 标记跨函数调用存活的虚拟寄存器
                markCrossCallLiveRegisters(armInst, currentLive);
            }

            // 移除被定义的变量
            for (int def : defs)
            {
                if (RegisterManager::isAllocatedRegister(def))
                {
                    newLive.erase(def);
                }
            }

            // 添加被使用的变量
            for (int use : uses)
            {
                if (RegisterManager::isAllocatedRegister(use))
                {
                    newLive.insert(use);
                }
            }

            instructionLiveIn[i] = newLive;
            currentLive = newLive;
        }

        // 为每条指令添加干涉边
        for (int i = 0; i < numInstructions; ++i)
        {
            ARMInstruction *armInst = static_cast<ARMInstruction *>(instructions[i].get());

            std::set<int> defs, uses;
            livenessAnalyzer->computeDefUse(armInst, defs, uses);

            // 检查是否为move指令，如果是则记录下来
            if (armInst->getType() == ARMInstrType::MOV && defs.size() == 1 && uses.size() == 1)
            {
                int dst = *defs.begin();
                int src = *uses.begin();
                if (RegisterManager::isAllocatedRegister(dst) && RegisterManager::isAllocatedRegister(src))
                { // 都是虚拟寄存器
                    moveInstructions.push_back({ src, dst, armInst });
                }
            }

            // 1. 为指令执行前同时活跃的变量添加干涉边
            const auto &liveIn = instructionLiveIn[i];
            for (auto it1 = liveIn.begin(); it1 != liveIn.end(); ++it1)
            {
                for (auto it2 = std::next(it1); it2 != liveIn.end(); ++it2)
                {
                    if (RegisterManager::isAllocatedRegister(*it1) && RegisterManager::isAllocatedRegister(*it2))
                    {
                        addInterference(*it1, *it2);
                    }
                }
            }

            // 2. 为指令执行后同时活跃的变量添加干涉边
            const auto &liveOut = instructionLiveOut[i];
            for (auto it1 = liveOut.begin(); it1 != liveOut.end(); ++it1)
            {
                for (auto it2 = std::next(it1); it2 != liveOut.end(); ++it2)
                {
                    if (RegisterManager::isAllocatedRegister(*it1) && RegisterManager::isAllocatedRegister(*it2))
                    {
                        addInterference(*it1, *it2);
                    }
                }
            }

            // 3. 为每个被定义的变量添加干涉边（保留原有逻辑）
            for (int def : defs)
            {
                if (RegisterManager::isAllocatedRegister(def))
                {
                    // def与指令执行前活跃的变量冲突（除了它自己）
                    for (int liveVar : instructionLiveIn[i])
                    {
                        if (liveVar != def)
                        {
                            addInterference(def, liveVar);
                        }
                    }

                    // def与指令执行后活跃的变量冲突（除了它自己）
                    for (int liveVar : instructionLiveOut[i])
                    {
                        if (liveVar != def)
                        {
                            addInterference(def, liveVar);
                        }
                    }

                    // 同一指令中定义的变量互相冲突
                    for (int otherDef : defs)
                    {
                        if (otherDef != def && RegisterManager::isAllocatedRegister(otherDef))
                        {
                            addInterference(def, otherDef);
                        }
                    }
                }
            }
        }
    }

    void ARMRegisterAllocator::markCrossCallLiveRegisters(ARMInstruction *callInst, const std::set<int> &liveVRegs)
    {
        if (!callInst || callInst->getType() != ARMInstrType::BL)
        {
            return;
        }

        // 将所有在函数调用时活跃的虚拟寄存器标记为跨函数调用存活
        for (int vreg : liveVRegs)
        {
            if (RegisterManager::isAllocatedRegister(vreg))
            { // 只处理正常的虚拟寄存器
                crossCallLiveVRegs.insert(vreg);
            }
        }
    }

    bool ARMRegisterAllocator::isCrossCallLive(int vreg) const
    {
        // 根据寄存器类型查询相应的跨函数调用存活集合
        Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(vreg);
        if (regType == Target::ARM::ARMRegType::FLOAT)
        {
            return crossCallLiveFPVRegs.find(vreg) != crossCallLiveFPVRegs.end();
        }
        else
        {
            return crossCallLiveVRegs.find(vreg) != crossCallLiveVRegs.end();
        }
    }

    bool ARMRegisterAllocator::isKnownLibraryFunction(const std::string &functionName) const
    {
        // 定义已知的库函数列表，这些函数有简单的调用约定，不需要完整的寄存器保护
        static const std::set<std::string> knownLibFunctions = {
            "putint", // 输出整数
            "putch", // 输出字符
            "putfloat", // 输出浮点数
            "putarray", // 输出数组
            "putfarray", // 输出浮点数组
            "putf", // 格式化输出
            "getint", // 输入整数
            "getch", // 输入字符
            "getfloat", // 输入浮点数
            "getarray", // 输入数组
            "getfarray", // 输入浮点数组
            "_sysy_starttime", // 计时开始
            "_sysy_stoptime" // 计时结束
        };

        return knownLibFunctions.find(functionName) != knownLibFunctions.end();
    }

    void ARMRegisterAllocator::collectUsedCalleeSavedRegisters(ARMFunction *func)
    {
        if (!func)
            return;

        // 清空之前的记录
        func->usedCalleesaved.clear();

        // 遍历整数寄存器colorMapping，找出使用的callee-saved寄存器
        for (const auto &[vreg, physReg] : colorMapping)
        {
            int regNum = static_cast<int>(physReg);

            // 检查是否为callee-saved寄存器 (X19-X28对应19-28)
            if (regNum >= 19 && regNum <= 28)
            {
                func->usedCalleesaved.insert(physReg);
            }
        }

        // 遍历浮点寄存器fpColorMapping，找出使用的callee-saved寄存器
        for (const auto &[vreg, physReg] : fpColorMapping)
        {
            int regNum = static_cast<int>(physReg);

            // 检查是否为浮点callee-saved寄存器 (V8-V15对应相应的枚举值)
            // 需要根据ARM.h中的寄存器枚举值来判断
            if ((regNum >= static_cast<int>(::ARM::Register::V8) && regNum <= static_cast<int>(::ARM::Register::V15)))
            {
                func->usedCalleesaved.insert(physReg);
            }
        }
    }

    void ARMRegisterAllocator::collectUsedCallerSavedRegisters(ARMFunction *func)
    {
        if (!func)
            return;

        // 清空之前的记录
        func->usedCallersaved.clear();

        // 收集所有使用的caller-saved寄存器，用于ARMModule::addCallerSaved_and_adjustLocalVariable
        // 这个函数需要知道所有使用的caller-saved寄存器来正确处理函数调用时的保存和恢复
        for (const auto &[vreg, physReg] : colorMapping)
        {
            int regNum = static_cast<int>(physReg);

            // 检查是否为caller-saved寄存器 (X0-X18对应0-18)
            if (regNum >= 0 && regNum <= 18)
            {
                func->usedCallersaved.insert(physReg);
            }
        }

        // 遍历浮点寄存器fpColorMapping，找出使用的caller-saved寄存器
        for (const auto &[vreg, physReg] : fpColorMapping)
        {
            int regNum = static_cast<int>(physReg);

            // 检查是否为浮点caller-saved寄存器 (V0-V7对应相应的枚举值)
            if ((regNum >= static_cast<int>(::ARM::Register::V0) && regNum <= static_cast<int>(::ARM::Register::V7)))
            {
                func->usedCallersaved.insert(physReg);
            }
        }
    }

    void ARMRegisterAllocator::addInterference(int vreg1, int vreg2)
    {
        if (vreg1 == vreg2 || !RegisterManager::isAllocatedRegister(vreg1) || !RegisterManager::isAllocatedRegister(vreg2))
        {
            return; // 忽略物理寄存器和自干涉
        }

        // 跳过已溢出的寄存器
        if (currentFunc->spilledRegs.count(vreg1) > 0 || currentFunc->spilledRegs.count(vreg2) > 0)
        {
            return; // 已溢出的寄存器不参与干涉图构建
        }

        // 获取寄存器类型
        Target::ARM::ARMRegType armType1 = RegisterManager::getRegisterType(vreg1);
        Target::ARM::ARMRegType armType2 = RegisterManager::getRegisterType(vreg2);

        // 判断是否会产生干涉
        bool shouldInterfere = false;

        if (armType1 == armType2) {
            // 相同类型的寄存器肯定会干涉
            shouldInterfere = true;
        } else if ((armType1 == Target::ARM::ARMRegType::INTEGER && armType2 == Target::ARM::ARMRegType::POINTER) ||
                   (armType1 == Target::ARM::ARMRegType::POINTER && armType2 == Target::ARM::ARMRegType::INTEGER)) {
            // ARM64中，INTEGER(w)和POINTER(x)使用同一个物理寄存器，会产生干涉
            shouldInterfere = true;
        }

        if (shouldInterfere) {
            if (armType1 == Target::ARM::ARMRegType::FLOAT || armType2 == Target::ARM::ARMRegType::FLOAT) {
                // 如果任一寄存器是浮点类型，加入浮点干涉图
                fpInterferenceGraph[vreg1].insert(vreg2);
                fpInterferenceGraph[vreg2].insert(vreg1);
            } else {
                // 否则加入整数干涉图（包括INTEGER和POINTER类型）
                interferenceGraph[vreg1].insert(vreg2);
                interferenceGraph[vreg2].insert(vreg1);
            }
        }
    }

    void ARMRegisterAllocator::initializeAvailableRegisters()
    {
        // 初始化可用的通用寄存器，遵循ARM64调用约定
        availableGPRegisters = { // 临时寄存器 (X9-X15) - 调用者保存，适合短期使用
            ::ARM::Register::X9, ::ARM::Register::X10, ::ARM::Register::X11, ::ARM::Register::X12, ::ARM::Register::X13, ::ARM::Register::X14,
            ::ARM::Register::X15,
            // 被调用者保存寄存器 (X19-X28) - 适合局部变量，跨函数调用保持
            ::ARM::Register::X19, ::ARM::Register::X20, ::ARM::Register::X21, ::ARM::Register::X22, ::ARM::Register::X23, ::ARM::Register::X24,
            ::ARM::Register::X25, ::ARM::Register::X26, ::ARM::Register::X27, ::ARM::Register::X28
        };

        // 初始化可用的浮点寄存器，遵循ARM64调用约定
        availableFPRegisters = { // 临时浮点寄存器 (V16-V31) - 调用者保存，适合短期使用
            ::ARM::Register::V16, ::ARM::Register::V17, ::ARM::Register::V18, ::ARM::Register::V19, ::ARM::Register::V20, ::ARM::Register::V21,
            ::ARM::Register::V22, ::ARM::Register::V23, ::ARM::Register::V24, ::ARM::Register::V25, ::ARM::Register::V26, ::ARM::Register::V27,
            ::ARM::Register::V28, ::ARM::Register::V29, ::ARM::Register::V30, ::ARM::Register::V31,
            // 被调用者保存浮点寄存器 (V8-V15) - 适合局部变量，跨函数调用保持
            ::ARM::Register::V8, ::ARM::Register::V9, ::ARM::Register::V10, ::ARM::Register::V11, ::ARM::Register::V12, ::ARM::Register::V13,
            ::ARM::Register::V14, ::ARM::Register::V15
        };

        // 注意：遵循ARM64调用约定，避开以下寄存器：
        // 整数寄存器：
        // - X0-X7: 参数传递和返回值寄存器
        // - X8: 间接结果寄存器
        // - X16-X18: 平台专用寄存器，不应在编译器中使用
        // - X29(FP): 帧指针
        // - X30(LR): 链接寄存器
        // - X31(SP): 栈指针
        // 浮点寄存器：
        // - V0-V7: 浮点参数传递和返回值寄存器
    }

    int ARMRegisterAllocator::getNumColors() const
    {
        return availableGPRegisters.size();
    }

    int ARMRegisterAllocator::getNumFPColors() const
    {
        return availableFPRegisters.size();
    }

    bool ARMRegisterAllocator::colorGraph(const std::set<int> &virtualRegs)
    {
        // 注意：不要清空colorMapping，因为溢出候选的颜色映射需要保留
        spilledVRegs.clear();

        // 1. 简化阶段
        std::stack<int> simplifyStack;
        std::set<int>   spillCandidates = simplify(virtualRegs, simplifyStack);

        // 2. 选择阶段
        if (!select(simplifyStack, spillCandidates))
        {
            return false; // 需要溢出
        }

        return true;
    }

    bool ARMRegisterAllocator::colorFPGraph(const std::set<int> &fpVirtualRegs)
    {

        // 注意：不要清空fpColorMapping，因为溢出候选的颜色映射需要保留
        spilledFPVRegs.clear();

        // 1. 简化阶段
        std::stack<int> simplifyStack;
        std::set<int>   spillCandidates = simplifyFP(fpVirtualRegs, simplifyStack);

        // 2. 选择阶段
        if (!selectFP(simplifyStack, spillCandidates))
        {
            return false; // 需要溢出
        }

        return true;
    }

    std::set<int> ARMRegisterAllocator::simplify(const std::set<int> &virtualRegs, std::stack<int> &simplifyStack)
    {
        std::set<int> remaining = virtualRegs;
        std::set<int> spillCandidates;

        bool changed = true;
        while (changed)
        {
            changed = false;

            // 查找度数 < K 的节点
            for (auto it = remaining.begin(); it != remaining.end();)
            {
                int vreg = *it;

                // 计算当前度数（只考虑剩余节点中的邻居）
                int  currentDegree = 0;
                auto graphIt = interferenceGraph.find(vreg);
                if (graphIt != interferenceGraph.end())
                {
                    const auto &neighbors = graphIt->second;
                    for (int neighbor : neighbors)
                    {
                        if (remaining.find(neighbor) != remaining.end())
                        {
                            currentDegree++;
                        }
                    }
                }
                // 如果寄存器不在干涉图中，度数为0，可以直接分配

                if (currentDegree < getNumColors())
                {
                    // 度数小于K，可以安全移除
                    simplifyStack.push(vreg);
                    it = remaining.erase(it);
                    changed = true;
                }
                else
                {
                    ++it;
                }
            }
        }

        // 剩余的节点是潜在的溢出候选
        spillCandidates = remaining;

        return spillCandidates;
    }

    bool ARMRegisterAllocator::select(std::stack<int> &simplifyStack, const std::set<int> &spillCandidates)
    {
        // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
        while (!simplifyStack.empty())
        {
            int vreg = simplifyStack.top();
            simplifyStack.pop();

            std::set<int> usedColors = getUsedColorIndices(vreg);

            // 查找可用颜色索引，优先考虑调用约定
            int assignedColorIndex = -1;

            // 首先检查是否可以通过move指令合并来分配颜色
            for (const auto &moveInst : moveInstructions)
            {
                if (moveInst.dst == vreg && colorMapping.count(moveInst.src) > 0)
                {
                    // 这是move指令的目标，尝试使用源寄存器的颜色
                    ::ARM::Register srcPhysReg = colorMapping[moveInst.src];
                    int             srcColorIndex = -1;
                    for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i)
                    {
                        if (availableGPRegisters[i] == srcPhysReg)
                        {
                            srcColorIndex = i;
                            break;
                        }
                    }
                    if (srcColorIndex != -1 && usedColors.find(srcColorIndex) == usedColors.end())
                    {
                        assignedColorIndex = srcColorIndex;
                        break;
                    }
                }
                else if (moveInst.src == vreg && colorMapping.count(moveInst.dst) > 0)
                {
                    // 这是move指令的源，尝试使用目标寄存器的颜色
                    ::ARM::Register dstPhysReg = colorMapping[moveInst.dst];
                    int             dstColorIndex = -1;
                    for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i)
                    {
                        if (availableGPRegisters[i] == dstPhysReg)
                        {
                            dstColorIndex = i;
                            break;
                        }
                    }
                    if (dstColorIndex != -1 && usedColors.find(dstColorIndex) == usedColors.end())
                    {
                        assignedColorIndex = dstColorIndex;
                        break;
                    }
                }
            }

            // 如果move指令合并失败，使用常规分配策略
            if (assignedColorIndex == -1)
            {

                // 检查是否为跨函数调用存活的寄存器
                bool isCrossCall = isCrossCallLive(vreg);

                if (isCrossCall)
                {
                    // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
                    for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex)
                    {
                        if (usedColors.find(colorIndex) == usedColors.end())
                        {
                            assignedColorIndex = colorIndex;
                            break;
                        }
                    }
                    // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
                    if (assignedColorIndex == -1)
                    {
                        for (int colorIndex = 0; colorIndex < 7; ++colorIndex)
                        {
                            if (usedColors.find(colorIndex) == usedColors.end())
                            {
                                assignedColorIndex = colorIndex;
                                Utils::Debug::warn("跨函数调用存活的寄存器 " + RegPrinter::formatVReg(vreg) + " 被迫分配caller-saved寄存器");
                                break;
                            }
                        }
                    }
                }
                else
                {
                    // 正常分配，优先使用caller-saved寄存器
                    for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex)
                    {
                        if (usedColors.find(colorIndex) == usedColors.end())
                        {
                            assignedColorIndex = colorIndex;
                            break;
                        }
                    }
                }

            } // 结束常规分配策略的if语句

            if (assignedColorIndex == -1)
            {
                // 这不应该发生，因为这些节点的度数 < K
                Utils::Debug::error("无法为低度数节点 " + RegPrinter::formatVReg(vreg) + " 分配颜色");
                return false;
            }

            // 将颜色索引映射到物理寄存器
            ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
            colorMapping[vreg] = physReg;
        }

        // 然后尝试为溢出候选分配颜色
        for (int vreg : spillCandidates)
        {
            // 跳过已经溢出的寄存器
            if (currentFunc->spilledRegs.count(vreg) > 0)
            {
                continue;
            }

            std::set<int> usedColors = getUsedColorIndices(vreg);

            // 查找可用颜色索引，优先考虑调用约定
            int assignedColorIndex = -1;

            // 检查是否为跨函数调用存活的寄存器
            bool isCrossCall = isCrossCallLive(vreg);

            if (isCrossCall)
            {
                // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
                for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        break;
                    }
                }
                // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
                if (assignedColorIndex == -1)
                {
                    for (int colorIndex = 0; colorIndex < 7; ++colorIndex)
                    {
                        if (usedColors.find(colorIndex) == usedColors.end())
                        {
                            assignedColorIndex = colorIndex;
                            break;
                        }
                    }
                }
            }
            else
            {
                // 正常分配，优先使用caller-saved寄存器
                for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        break;
                    }
                }
            }

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledVRegs.insert(vreg);
                Utils::Debug::debug("选择虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器
                ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
                colorMapping[vreg] = physReg;
            }
        }

        // 如果有溢出，返回失败
        if (!spilledVRegs.empty())
        {
            return false;
        }

        return true;
    }

    std::set<int> ARMRegisterAllocator::simplifyFP(const std::set<int> &fpVirtualRegs, std::stack<int> &simplifyStack)
    {
        std::set<int> remaining = fpVirtualRegs;
        std::set<int> spillCandidates;

        bool changed = true;
        while (changed)
        {
            changed = false;

            // 查找度数 < K 的节点
            for (auto it = remaining.begin(); it != remaining.end();)
            {
                int vreg = *it;

                // 计算当前度数（只考虑剩余节点中的邻居）
                int  currentDegree = 0;
                auto graphIt = fpInterferenceGraph.find(vreg);
                if (graphIt != fpInterferenceGraph.end())
                {
                    const auto &neighbors = graphIt->second;
                    for (int neighbor : neighbors)
                    {
                        if (remaining.find(neighbor) != remaining.end())
                        {
                            currentDegree++;
                        }
                    }
                }
                // 如果寄存器不在干涉图中，度数为0，可以直接分配

                if (currentDegree < getNumFPColors())
                {
                    // 度数小于K，可以安全移除
                    simplifyStack.push(vreg);
                    it = remaining.erase(it);
                    changed = true;
                }
                else
                {
                    ++it;
                }
            }
        }

        // 剩余的节点是潜在的溢出候选
        spillCandidates = remaining;

        return spillCandidates;
    }

    bool ARMRegisterAllocator::selectFP(std::stack<int> &simplifyStack, const std::set<int> &spillCandidates)
    {
        // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
        while (!simplifyStack.empty())
        {
            int vreg = simplifyStack.top();
            simplifyStack.pop();

            std::set<int> usedColors = getUsedFPColorIndices(vreg);

            // 调试：打印已使用的颜色索引
            std::string usedColorsStr = "";
            for (int color : usedColors)
            {
                usedColorsStr += std::to_string(color) + " ";
            }
            Utils::Debug::verbose("浮点寄存器 " + RegPrinter::formatVReg(vreg) + " 的冲突颜色索引: [" + usedColorsStr + "]");

            // 查找可用颜色索引，优先考虑调用约定
            int assignedColorIndex = -1;

            // 检查是否为跨函数调用存活的寄存器
            bool isCrossCall = isCrossCallLive(vreg);

            if (isCrossCall)
            {
                // 优先分配callee-saved浮点寄存器 (索引16-23对应V8-V15)
                for (int colorIndex = 16; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::verbose("为跨函数调用存活的浮点寄存器 " + RegPrinter::formatVReg(vreg) + " 分配callee-saved寄存器 (颜色"
                            + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
                // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
                if (assignedColorIndex == -1)
                {
                    for (int colorIndex = 0; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex)
                    {
                        if (usedColors.find(colorIndex) == usedColors.end())
                        {
                            assignedColorIndex = colorIndex;
                            Utils::Debug::warn("跨函数调用存活的浮点寄存器 " + RegPrinter::formatVReg(vreg) + " 被迫分配caller-saved寄存器 (颜色"
                                + std::to_string(colorIndex) + ")");
                            break;
                        }
                    }
                }
            }
            else
            {
                // 正常分配，优先使用caller-saved寄存器
                for (int colorIndex = 0; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        break;
                    }
                }
            }

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledFPVRegs.insert(vreg);
                Utils::Debug::debug("选择浮点虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器
                ::ARM::Register physReg = availableFPRegisters[assignedColorIndex];
                fpColorMapping[vreg] = physReg;
                Utils::Debug::verbose("为浮点寄存器 " + RegPrinter::formatVReg(vreg) + " 分配颜色 " + std::to_string(assignedColorIndex));
            }
        }

        // 处理溢出候选
        for (int vreg : spillCandidates)
        {
            std::set<int> usedColors = getUsedFPColorIndices(vreg);

            // 查找可用颜色索引，优先考虑调用约定
            int assignedColorIndex = -1;

            // 检查是否为跨函数调用存活的寄存器
            bool isCrossCall = isCrossCallLive(vreg);

            if (isCrossCall)
            {
                // 优先分配callee-saved浮点寄存器 (索引16-23对应V8-V15)
                for (int colorIndex = 16; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::verbose("为跨函数调用存活的浮点溢出候选 " + RegPrinter::formatVReg(vreg) + " 分配callee-saved寄存器 (颜色"
                            + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
                // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
                if (assignedColorIndex == -1)
                {
                    for (int colorIndex = 0; RegisterManager::isPhysicalRegister(colorIndex); ++colorIndex)
                    {
                        if (usedColors.find(colorIndex) == usedColors.end())
                        {
                            assignedColorIndex = colorIndex;
                            Utils::Debug::warn("跨函数调用存活的浮点溢出候选 " + RegPrinter::formatVReg(vreg) + " 被迫分配caller-saved寄存器 (颜色"
                                + std::to_string(colorIndex) + ")");
                            break;
                        }
                    }
                }
            }
            else
            {
                // 正常分配，优先使用caller-saved寄存器
                for (int colorIndex = 0; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex)
                {
                    if (usedColors.find(colorIndex) == usedColors.end())
                    {
                        assignedColorIndex = colorIndex;
                        break;
                    }
                }
            }

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledFPVRegs.insert(vreg);
                Utils::Debug::debug("选择浮点虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器
                ::ARM::Register physReg = availableFPRegisters[assignedColorIndex];
                fpColorMapping[vreg] = physReg;
                Utils::Debug::verbose("为浮点寄存器 " + RegPrinter::formatVReg(vreg) + " 分配颜色 " + std::to_string(assignedColorIndex));
            }
        }

        // 如果有溢出，返回失败
        if (!spilledFPVRegs.empty())
        {
            return false;
        }

        return true;
    }

    std::set<int> ARMRegisterAllocator::getUsedColorIndices(int vreg) const
    {
        std::set<int> usedColorIndices;

        auto it = interferenceGraph.find(vreg);
        if (it != interferenceGraph.end())
        {
            for (int neighbor : it->second)
            {
                auto colorIt = colorMapping.find(neighbor);
                if (colorIt != colorMapping.end())
                {
                    // 找到物理寄存器对应的颜色索引
                    ::ARM::Register physReg = colorIt->second;
                    for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i)
                    {
                        if (availableGPRegisters[i] == physReg)
                        {
                            usedColorIndices.insert(i);
                            break;
                        }
                    }
                }
            }
        }

        return usedColorIndices;
    }

    std::set<int> ARMRegisterAllocator::getUsedFPColorIndices(int vreg) const
    {
        std::set<int> usedColorIndices;

        auto it = fpInterferenceGraph.find(vreg);
        if (it != fpInterferenceGraph.end())
        {
            for (int neighbor : it->second)
            {
                auto colorIt = fpColorMapping.find(neighbor);
                if (colorIt != fpColorMapping.end())
                {
                    // 找到物理寄存器对应的颜色索引
                    ::ARM::Register physReg = colorIt->second;
                    for (int i = 0; i < static_cast<int>(availableFPRegisters.size()); ++i)
                    {
                        if (availableFPRegisters[i] == physReg)
                        {
                            usedColorIndices.insert(i);
                            break;
                        }
                    }
                }
            }
        }

        return usedColorIndices;
    }

    // isCrossCallLiveFP 函数已删除，合并到 isCrossCallLive() 中

    void ARMRegisterAllocator::handleSpill(ARMFunction *func, int spilledVReg)
    {
        // 判断是整数还是浮点寄存器
        Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);
        bool                    isFloatReg = (regType == Target::ARM::ARMRegType::FLOAT);

        Utils::Debug::debug("处理溢出" + std::string(isFloatReg ? "浮点" : "整数") + "寄存器 " + RegPrinter::formatVReg(spilledVReg));

        // 参考旧实现的正确溢出处理逻辑
        // 1. 为溢出寄存器分配栈空间
        int size = 8; // 假设所有寄存器溢出使用8字节
        int alignedSize = (size + 7) & ~7;
        spillSlotOffset += alignedSize;
        int offset = -spillSlotOffset;

        // 2. 记录溢出寄存器
        func->spilledRegs.insert(spilledVReg);

        // 3. 插入load/store指令（参考旧实现的正确逻辑）
        insertSpillInstructions(func, spilledVReg, offset);

        // 4. 更新统计信息
        if (isFloatReg)
        {
            this->spilledFPRegs++;
        }
        else
        {
            this->spilledRegs++;
        }

        // 标记此虚拟寄存器已处理，从溢出集合中移除
        if (isFloatReg)
        {
            spilledFPVRegs.erase(spilledVReg);
        }
        else
        {
            spilledVRegs.erase(spilledVReg);
        }
    }

    void ARMRegisterAllocator::analyzeDefUse(ARMInstruction *inst, std::map<int, int> &defs, std::map<int, int> &uses)
    {
        defs.clear();
        uses.clear();

        if (!inst)
            return;

        // 参考旧实现的cmpdefUse逻辑
        std::set<int> specialPhysicalRegs = { 19, 20, 29 };

        ::ARM::Opcode type = inst->getType();

        switch (type)
        {
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCVT:
        case ::ARM::Opcode::FCVTZS:
            // 第一个操作数是定义
            if (inst->getNumOperands() > 0)
            {
                const auto &op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca())
                {
                    int regNum = static_cast<int>(op.getValue());
                    if ((RegisterManager::isAllocatedRegister(regNum) && op.isRegister())
                        || (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0))
                    {
                        defs[regNum] = 0;
                    }
                }
            }

            // 其余操作数是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i)
            {
                const auto &op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca())
                {
                    int regNum = static_cast<int>(op.getValue());
                    if ((RegisterManager::isAllocatedRegister(regNum) && op.isRegister())
                        || (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0))
                    {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory())
                {
                    int baseReg = static_cast<int>(op.getValue());
                    if (RegisterManager::isAllocatedRegister(baseReg)
                        || (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0))
                    {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            // 所有操作数都是使用
            for (size_t i = 0; i < inst->getNumOperands(); ++i)
            {
                const auto &op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca())
                {
                    int regNum = static_cast<int>(op.getValue());
                    if ((RegisterManager::isAllocatedRegister(regNum) && op.isRegister())
                        || (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0))
                    {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory())
                {
                    int baseReg = static_cast<int>(op.getValue());
                    if (RegisterManager::isAllocatedRegister(baseReg)
                        || (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0))
                    {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        default:
            // 对于其他指令，保守处理：假设第一个操作数是定义，其余是使用
            if (inst->getNumOperands() > 0)
            {
                const auto &op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca())
                {
                    int regNum = static_cast<int>(op.getValue());
                    if ((RegisterManager::isAllocatedRegister(regNum) && op.isRegister())
                        || (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0))
                    {
                        defs[regNum] = 0;
                    }
                }
            }

            for (size_t i = 1; i < inst->getNumOperands(); ++i)
            {
                const auto &op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca())
                {
                    int regNum = static_cast<int>(op.getValue());
                    if ((RegisterManager::isAllocatedRegister(regNum) && op.isRegister())
                        || (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0))
                    {
                        uses[regNum] = i;
                    }
                }
                else if (op.isMemory())
                {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0))
                    {
                        uses[baseReg] = i;
                    }
                }
            }
            break;
        }
    }

    void ARMRegisterAllocator::insertSpillInstructions(ARMFunction *func, int vreg, int stackOffset)
    {
        // 只记录溢出信息，实际的load/store指令插入在rewriteFunction中统一处理
        func->setSpillSlot(vreg, stackOffset);
    }

    void ARMRegisterAllocator::rewriteFunction(ARMFunction *func)
    {

        // 首先处理跨函数调用存活的caller-saved寄存器
        insertCallerSavedPreservationCode(func);

        int totalInstructions = 0;
        int rewrittenInstructions = 0;

        // 统一处理溢出寄存器的load/store插入
        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

            for (auto &inst : bb->getInstructions())
            {
                totalInstructions++;
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                // 检查指令是否包含虚拟寄存器（包括内存操作数中的基址寄存器）
                bool hasVirtualReg = false;
                bool hasSpilledReg = false;

                for (const auto &op : armInst->getOperands())
                {
                    if (RegisterManager::isAllocatedRegister(op.getValue()) && op.isRegister())
                    {
                        hasVirtualReg = true;
                        if (currentFunc->spilledRegs.count(op.getValue()) > 0)
                        {
                            hasSpilledReg = true;
                        }
                    }
                    // 检查内存操作数中的虚拟寄存器基址
                    else if (op.isMemory() && RegisterManager::isAllocatedRegister(op.getValue()))
                    {
                        hasVirtualReg = true;
                        if (currentFunc->spilledRegs.count(op.getValue()) > 0)
                        {
                            hasSpilledReg = true;
                        }
                    }
                }

                if (hasSpilledReg)
                {
                    // 处理包含溢出寄存器的指令
                    const int TEMP_REG = 17; // 使用X17避免与ARMAsmPrinter的X16冲突

                    // 分析指令的def/use
                    std::map<int, int> defs, uses;
                    analyzeDefUse(armInst, defs, uses);

                    // 检查溢出寄存器的使用和定义
                    std::vector<int> spilledUses, spilledDefs;
                    for (const auto &use : uses)
                    {
                        if (currentFunc->spilledRegs.count(use.first) > 0)
                        {
                            spilledUses.push_back(use.first);
                        }
                    }
                    for (const auto &def : defs)
                    {
                        if (currentFunc->spilledRegs.count(def.first) > 0)
                        {
                            spilledDefs.push_back(def.first);
                        }
                    }

                    // 为溢出寄存器的使用插入LDR指令（但不包括同时被定义的寄存器）
                    for (int spilledVReg : spilledUses)
                    {
                        // 如果这个寄存器在同一指令中也被定义，则不需要加载
                        bool alsoDefed = std::find(spilledDefs.begin(), spilledDefs.end(), spilledVReg) != spilledDefs.end();
                        if (alsoDefed)
                        {
                            Utils::Debug::verbose("跳过LDR for vreg" + std::to_string(spilledVReg) + " (同时被定义)");
                            continue;
                        }

                        int stackOffset = func->getSpillSlot(spilledVReg);
                        if (stackOffset != -1)
                        {
                            auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                            ldrInst->addOperand(ARMOperand::createRegister(TEMP_REG, ARMRegType::INTEGER));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                                const int TEMP_BASE_REG = 16;

                                // 1. 计算新的基址：ADD x16, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(ldrInst));

                            Utils::Debug::verbose("插入LDR: w" + std::to_string(TEMP_REG) + " <- [x29, #" + std::to_string(stackOffset) + "] for vreg"
                                + std::to_string(spilledVReg));
                        }
                    }

                    // 重写原始指令
                    rewriteInstruction(armInst);

                    // 复制重写后的指令
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        newInst->addOperand(armInst->getOperand(i));
                    }
                    newInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(newInst));

                    // 为溢出寄存器的定义插入STR指令
                    for (int spilledVReg : spilledDefs)
                    {
                        int stackOffset = func->getSpillSlot(spilledVReg);
                        if (stackOffset != -1)
                        {
                            auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                            strInst->addOperand(ARMOperand::createRegister(TEMP_REG, ARMRegType::INTEGER));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                                const int TEMP_BASE_REG = 16;

                                // 1. 计算新的基址：ADD x16, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(strInst));

                            Utils::Debug::verbose("插入STR: w" + std::to_string(TEMP_REG) + " -> [x29, #" + std::to_string(stackOffset) + "] for vreg"
                                + std::to_string(spilledVReg));
                        }
                    }

                    rewrittenInstructions++;
                }
                else if (hasVirtualReg)
                {
                    // 处理普通虚拟寄存器
                    rewriteInstruction(armInst);

                    // 复制重写后的指令
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        newInst->addOperand(armInst->getOperand(i));
                    }
                    newInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(newInst));

                    rewrittenInstructions++;
                }
                else
                {
                    // 不包含虚拟寄存器的指令，直接复制
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        newInst->addOperand(armInst->getOperand(i));
                    }
                    newInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(newInst));
                }
            }

            // 替换基本块中的指令
            bb->instructions.swap(newInstructions);
        }

        Utils::Debug::debug("重写完成: 总指令数=" + std::to_string(totalInstructions) + ", 重写指令数=" + std::to_string(rewrittenInstructions));
    }

    void ARMRegisterAllocator::rewriteInstruction(ARMInstruction *inst)
    {
        if (!inst)
            return;

        // 重写指令中的虚拟寄存器操作数
        auto &operands = inst->getOperands();
        bool  hasRewrite = false;

        // 检查指令类型
        bool isFPInst = isFPInstruction(inst->getType());
        bool isTypeConvInst = isTypeConversionInstruction(inst->getType());

        for (size_t i = 0; i < operands.size(); ++i)
        {
            auto &operand = operands[i];
            // 处理寄存器操作数中的虚拟寄存器
            if (RegisterManager::isAllocatedRegister(operand.getValue()) && operand.isRegister())
            {
                int vreg = operand.getValue();

                // 判断寄存器类型
                Target::ARM::ARMRegType vregType = RegisterManager::getRegisterType(vreg);
                bool                    isFloatReg = (vregType == Target::ARM::ARMRegType::FLOAT);

                // 特殊处理类型转换指令
                if (isTypeConvInst)
                {
                    if (inst->getType() == ::ARM::Opcode::SCVTF)
                    {
                        // SCVTF: 有符号整数到浮点转换
                        // 第一个操作数(目标)是浮点寄存器，第二个操作数(源)是整数寄存器
                        if (i == 0)
                        {
                            // 目标操作数：强制使用浮点寄存器
                            if (fpColorMapping.find(vreg) != fpColorMapping.end())
                            {
                                isFloatReg = true;
                            }
                        }
                        else if (i == 1)
                        {
                            // 源操作数：强制使用整数寄存器
                            if (colorMapping.find(vreg) != colorMapping.end())
                            {
                                isFloatReg = false;
                            }
                        }
                    }
                    else if (inst->getType() == ::ARM::Opcode::FCVTZS)
                    {
                        // FCVTZS: 浮点到整数转换
                        // 第一个操作数(目标)是整数寄存器，第二个操作数(源)是浮点寄存器
                        if (i == 0)
                        {
                            // 目标操作数：强制使用整数寄存器
                            if (colorMapping.find(vreg) != colorMapping.end())
                            {
                                isFloatReg = false;
                            }
                        }
                        else if (i == 1)
                        {
                            // 源操作数：强制使用浮点寄存器
                            if (fpColorMapping.find(vreg) != fpColorMapping.end())
                            {
                                isFloatReg = true;
                            }
                        }
                    }
                }
                // 对于普通浮点指令，强制所有寄存器操作数都使用浮点寄存器
                else if (isFPInst && fpColorMapping.find(vreg) != fpColorMapping.end())
                {
                    isFloatReg = true;
                }

                // 根据寄存器类型选择相应的映射表
                auto it = isFloatReg ? fpColorMapping.find(vreg) : colorMapping.find(vreg);
                auto mappingEnd = isFloatReg ? fpColorMapping.end() : colorMapping.end();

                if (it != mappingEnd)
                {
                    // 找到了分配的物理寄存器，进行替换
                    ARMRegType regType = operand.getRegType();
                    ::ARM::Register armReg = it->second;
                    int armRegNum = static_cast<int>(armReg);

                    // 将ARM::Register枚举值转换为我们的寄存器编号系统
                    int physReg;
                    if (isFloatReg)
                    {
                        // 浮点寄存器：V0-V31 对应 -65 到 -34
                        physReg = RegisterManager::getPhysicalRegister(armRegNum - static_cast<int>(::ARM::Register::V0), true);
                        operand = ARMOperand::createRegister(physReg, ARMRegType::FLOAT);
                    }
                    else
                    {
                        // 通用寄存器：X0-X30 对应 -32 到 -2，XZR(X31) 对应 -1
                        if (armReg == ::ARM::Register::SP)
                        {
                            // 栈指针
                            physReg = RegisterManager::getStackPointer();
                        }
                        else
                        {
                            // 普通通用寄存器
                            physReg = RegisterManager::getPhysicalRegister(armRegNum, false);
                        }

                        if (regType == ARMRegType::INTEGER)
                        {
                            // 如果原来是32位整数类型，保持不变
                            operand = ARMOperand::createRegister(physReg, ARMRegType::INTEGER);
                        }
                        else
                        {
                            // 默认使用64位地址类型（适用于大多数情况）
                            operand = ARMOperand::createRegister(physReg, ARMRegType::POINTER);
                        }
                    }
                    hasRewrite = true;
                }
                else if (currentFunc->spilledRegs.count(vreg) > 0)
                {
                    // 已溢出的寄存器：使用临时寄存器X17
                    const int TEMP_REG = 17; // 使用X17避免与ARMAsmPrinter的X16冲突
                    int tempRegId = RegisterManager::getPhysicalRegister(TEMP_REG, false);
                    operand = ARMOperand::createRegister(tempRegId, operand.getRegType());
                    hasRewrite = true;
                }
                else
                {
                    // 既未分配也未溢出的寄存器：这是一个错误情况
                    Utils::Debug::error(
                        std::string(isFloatReg ? "浮点" : "整数") + "虚拟寄存器 vreg" + std::to_string(vreg) + " 既未分配也未溢出，这是一个错误情况");
                    // 不进行任何替换，保持原始虚拟寄存器，这会在后续阶段被发现
                }
            }
            // 处理内存操作数中的虚拟寄存器基址
            else if (operand.isMemory())
            {
                int baseReg = operand.getValue();
                if (baseReg >= 100)
                { // 虚拟寄存器作为基址寄存器
                    auto it = colorMapping.find(baseReg);
                    if (it != colorMapping.end())
                    {
                        ::ARM::Register armReg = it->second;
                        int armRegNum = static_cast<int>(armReg);

                        // 将ARM::Register枚举值转换为我们的寄存器编号系统
                        int physReg;
                        if (armReg == ::ARM::Register::SP)
                        {
                            physReg = RegisterManager::getStackPointer();
                        }
                        else
                        {
                            physReg = RegisterManager::getPhysicalRegister(armRegNum, false);
                        }

                        // 创建新的内存操作数，使用物理寄存器作为基址
                        operand = ARMOperand::createMemory(physReg, operand.getOffset());
                        hasRewrite = true;
                    }
                    else if (currentFunc->spilledRegs.count(baseReg) > 0)
                    {
                        // 已溢出的寄存器：需要使用临时寄存器
                        // 这种情况需要在指令前插入LDR指令来加载溢出的基址寄存器
                        const int TEMP_REG = 17; // 使用X17作为临时寄存器
                        int tempRegId = RegisterManager::getPhysicalRegister(TEMP_REG, false);
                        operand = ARMOperand::createMemory(tempRegId, operand.getOffset());
                        hasRewrite = true;
                    }
                    else
                    {
                        // 既未分配也未溢出的寄存器：这是一个错误情况
                        Utils::Debug::error("内存操作数中的虚拟寄存器 vreg" + std::to_string(baseReg) + " 既未分配也未溢出，这是一个错误情况");
                        // 不进行任何替换，保持原始虚拟寄存器，这会在后续阶段被发现
                    }
                }
            }
        }
    }

    void ARMRegisterAllocator::handleSpilledRegistersInFunction(ARMFunction *func)
    {
        Utils::Debug::debug("开始处理函数中的溢出寄存器");

        // 新策略：使用单个临时寄存器(X17)动态处理所有溢出寄存器
        const int TEMP_REG = 17; // 使用X17作为临时寄存器，避免与ARMAsmPrinter的X16冲突

        // 遍历所有基本块和指令，处理溢出寄存器
        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

            for (auto &inst : bb->getInstructions())
            {
                if (!inst)
                    continue;

                ARMInstruction    *armInst = static_cast<ARMInstruction *>(inst.get());
                std::map<int, int> defs, uses;
                analyzeDefUse(armInst, defs, uses);

                // 检查是否有溢出寄存器的使用和定义
                std::vector<int> spilledUses, spilledDefs;
                for (const auto &use : uses)
                {
                    if (currentFunc->spilledRegs.count(use.first) > 0)
                    {
                        spilledUses.push_back(use.first);
                    }
                }
                for (const auto &def : defs)
                {
                    if (currentFunc->spilledRegs.count(def.first) > 0)
                    {
                        spilledDefs.push_back(def.first);
                    }
                }

                // 为溢出寄存器的使用插入LDR指令（但不包括同时被定义的寄存器）
                for (int spilledVReg : spilledUses)
                {
                    // 如果这个寄存器在同一指令中也被定义，则不需要加载
                    bool alsoDefed = std::find(spilledDefs.begin(), spilledDefs.end(), spilledVReg) != spilledDefs.end();
                    if (alsoDefed)
                    {
                        Utils::Debug::verbose("跳过LDR for vreg" + std::to_string(spilledVReg) + " (同时被定义)");
                        continue;
                    }

                    int stackOffset = func->getSpillSlot(spilledVReg);
                    if (stackOffset != -1)
                    {
                        auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                        ldrInst->addOperand(ARMOperand::createRegister(TEMP_REG, ARMRegType::INTEGER));

                        // 检查偏移量是否超出ARM64立即数范围
                        if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                        {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095)
                            {
                                if (stackOffset >= 0)
                                {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                }
                                else
                                {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            }
                            else
                            {
                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                            Utils::Debug::info(
                                "[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                        }
                        else
                        {
                            ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        newInstructions.push_back(std::move(ldrInst));

                        Utils::Debug::verbose("插入LDR: w" + std::to_string(TEMP_REG) + " <- [x29, #" + std::to_string(stackOffset) + "]");
                    }
                }

                // 复制并修改原始指令，将溢出寄存器替换为临时寄存器
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                {
                    ARMOperand op = armInst->getOperand(i);

                    if (RegisterManager::isAllocatedRegister(op.getValue()) && op.isRegister())
                    {
                        int vreg = op.getValue();
                        if (currentFunc->spilledRegs.count(vreg) > 0)
                        {
                            // 替换为临时寄存器
                            int tempRegId = RegisterManager::getPhysicalRegister(TEMP_REG, false);
                            op = ARMOperand::createRegister(tempRegId, op.getRegType());
                            Utils::Debug::verbose("替换溢出寄存器: vreg" + std::to_string(vreg) + " -> w" + std::to_string(TEMP_REG));
                        }
                    }
                    // 处理内存操作数中的虚拟寄存器基址
                    else if (op.isMemory())
                    {
                        int baseReg = op.getValue();
                        if (baseReg >= 100 && currentFunc->spilledRegs.count(baseReg) > 0)
                        {
                            // 内存操作数中的基址寄存器也被溢出了，需要替换为临时寄存器
                            op = ARMOperand::createMemory(TEMP_REG, op.getOffset());
                            Utils::Debug::verbose(
                                "替换内存操作数中的溢出基址寄存器: vreg" + std::to_string(baseReg) + " -> x" + std::to_string(TEMP_REG));
                        }
                    }

                    newInst->addOperand(op);
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));

                // 为溢出寄存器的定义插入STR指令
                for (int spilledVReg : spilledDefs)
                {
                    int stackOffset = func->getSpillSlot(spilledVReg);
                    if (stackOffset != -1)
                    {
                        auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                        strInst->addOperand(ARMOperand::createRegister(TEMP_REG, ARMRegType::INTEGER));

                        // 检查偏移量是否超出ARM64立即数范围
                        if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                        {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095)
                            {
                                if (stackOffset >= 0)
                                {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                }
                                else
                                {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            }
                            else
                            {
                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                            Utils::Debug::info(
                                "[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                        }
                        else
                        {
                            strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        newInstructions.push_back(std::move(strInst));

                        Utils::Debug::verbose("插入STR: w" + std::to_string(TEMP_REG) + " -> [x29, #" + std::to_string(stackOffset) + "]");
                    }
                }
            }

            // 替换基本块中的指令
            bb->instructions.swap(newInstructions);
        }

        Utils::Debug::debug("溢出寄存器处理完成");
    }

    void ARMRegisterAllocator::insertCallerSavedPreservationCode(ARMFunction *func)
    {
        Utils::Debug::debug("开始处理跨函数调用存活的caller-saved寄存器");

        // 收集被分配给caller-saved寄存器的跨函数调用存活变量
        std::map<int, ::ARM::Register> crossCallCallerSavedRegs;

        for (const auto &[vreg, physReg] : colorMapping)
        {
            bool isCrossCall = isCrossCallLive(vreg);
            int  regNum = static_cast<int>(physReg);

            if (isCrossCall)
            {
                // 检查是否为caller-saved寄存器 (X0-X18对应0-18)
                if (regNum >= 0 && regNum <= 18)
                {
                    crossCallCallerSavedRegs[vreg] = physReg;
                    Utils::Debug::debug("发现跨函数调用存活的caller-saved寄存器: vreg" + std::to_string(vreg) + " -> x" + std::to_string(regNum));
                }
            }
        }

        if (crossCallCallerSavedRegs.empty())
        {
            Utils::Debug::debug("没有需要保护的caller-saved寄存器");
            return;
        }

        // 不再更新func->usedCallersaved，因为ARMAsmPrinter不再为caller-saved寄存器分配保护空间
        // collectUsedCallerSavedRegisters已经收集了所有使用的caller-saved寄存器用于addCallerSaved_and_adjustLocalVariable
        // 这里只处理跨函数调用存活的寄存器保护，使用自己的栈槽分配
        Utils::Debug::debug("跨函数调用存活的caller-saved寄存器将使用独立的栈槽进行保护");

        // 为每个需要保护的寄存器分配一个固定的栈槽
        // 使用栈帧中为caller-saved保护预留的空间，避免与溢出寄存器冲突
        // 溢出寄存器使用-8到-104，所以从-112开始
        std::map<int, int> regToStackOffset;
        int                baseOffset = -112; // 从溢出寄存器空间之后开始，避免冲突
        for (const auto &[vreg, physReg] : crossCallCallerSavedRegs)
        {
            regToStackOffset[vreg] = baseOffset;
            baseOffset -= 8;
            Utils::Debug::debug("为caller-saved寄存器vreg" + std::to_string(vreg) + "分配栈槽偏移: " + std::to_string(regToStackOffset[vreg])
                + " (避免与溢出寄存器冲突)");
        }

        // 为每个基本块处理函数调用
        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

            for (auto &inst : bb->getInstructions())
            {
                if (!inst)
                    continue;

                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                // 检查是否为函数调用指令
                if (armInst->getType() == ::ARM::Opcode::BL)
                {
                    // 获取函数调用的目标函数名
                    std::string targetFunction = "";
                    if (armInst->getNumOperands() > 0)
                    {
                        const auto &targetOp = armInst->getOperand(0);
                        if (targetOp.isLabel())
                        {
                            targetFunction = targetOp.getLabel();
                        }
                    }

                    // 如果是已知的库函数，跳过寄存器保护，直接复制指令
                    if (isKnownLibraryFunction(targetFunction))
                    {
                        Utils::Debug::verbose("跳过库函数 " + targetFunction + " 的寄存器保护");
                        // 直接复制函数调用指令，不进行寄存器保存/恢复
                        auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                        for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                        {
                            newInst->addOperand(armInst->getOperand(i));
                        }
                        newInst->setCondition(armInst->getCondition());
                        newInstructions.push_back(std::move(newInst));
                    }
                    else
                    {
                        // 用户定义函数，需要完整的寄存器保护
                        Utils::Debug::verbose("为用户函数 " + targetFunction + " 进行寄存器保护");

                        // 在函数调用前保存caller-saved寄存器（跳过r0，因为它是参数寄存器）
                        for (const auto &[vreg, physReg] : crossCallCallerSavedRegs)
                        {
                            ::ARM::Register armReg = physReg;
                            int armRegNum = static_cast<int>(armReg);

                            // 跳过r0，因为它用于传递函数参数
                            if (armRegNum == 0)
                            {
                                Utils::Debug::verbose("跳过保存r0（参数寄存器）");
                                continue;
                            }

                            int stackOffset = regToStackOffset[vreg]; // 使用固定的栈槽

                            // 将ARM::Register转换为我们的寄存器编号系统
                            int physRegId = RegisterManager::getPhysicalRegister(armRegNum, false);

                            // 保存寄存器到栈
                            auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                            strInst->addOperand(ARMOperand::createRegister(physRegId, ARMRegType::INTEGER));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                                const int TEMP_BASE_REG = 16;

                                // 1. 计算新的基址：ADD x16, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(strInst));

                            Utils::Debug::verbose("在函数调用前保存: x" + std::to_string(armRegNum) + " -> [x29, #" + std::to_string(stackOffset) + "]");
                        }

                        // 复制函数调用指令
                        auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                        for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                        {
                            newInst->addOperand(armInst->getOperand(i));
                        }
                        newInst->setCondition(armInst->getCondition());
                        newInstructions.push_back(std::move(newInst));

                        // 在函数调用后恢复caller-saved寄存器（跳过r0，因为它包含返回值）
                        for (const auto &[vreg, physReg] : crossCallCallerSavedRegs)
                        {
                            ::ARM::Register armReg = physReg;
                            int armRegNum = static_cast<int>(armReg);

                            // 跳过r0，因为它包含函数返回值
                            if (armRegNum == 0)
                            {
                                Utils::Debug::verbose("跳过恢复r0（返回值寄存器）");
                                continue;
                            }

                            int stackOffset = regToStackOffset[vreg]; // 使用相同的固定栈槽

                            // 将ARM::Register转换为我们的寄存器编号系统
                            int physRegId = RegisterManager::getPhysicalRegister(armRegNum, false);

                            // 从栈恢复寄存器
                            auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                            ldrInst->addOperand(ARMOperand::createRegister(physRegId, ARMRegType::INTEGER));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                                const int TEMP_BASE_REG = 16;

                                // 1. 计算新的基址：ADD x16, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(17), ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(ldrInst));

                            Utils::Debug::verbose("在函数调用后恢复: [x29, #" + std::to_string(stackOffset) + "] -> x" + std::to_string(armRegNum));
                        } // 结束用户函数的寄存器保护处理
                    }
                }
                else
                {
                    // 非函数调用指令，直接复制
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        newInst->addOperand(armInst->getOperand(i));
                    }
                    newInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(newInst));
                }
            }

            // 替换基本块中的指令
            bb->instructions.swap(newInstructions);
        }

        Utils::Debug::debug("caller-saved寄存器保护处理完成");
    }

} // namespace ARM
} // namespace Target
