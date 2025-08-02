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
        auto cfInfo = cfAnalyzer->analyze(func);
        if (!cfInfo)
        {
            Utils::Debug::error("控制流分析失败");
            return false;
        }

        // 2. 活跃性分析
        auto livenessInfo = livenessAnalyzer->analyze(func, *cfInfo);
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
                    exit(1);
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

        Utils::Debug::debug("干涉图构建完成: 整数寄存器 " + std::to_string(interferenceGraph.size()) + " 个节点; 浮点寄存器 " + std::to_string(fpInterferenceGraph.size()) + " 个节点");
    }

    void ARMRegisterAllocator::addStandardInterferences(ARMBasicBlock *block, const Analysis::BlockLivenessInfo &blockInfo)
    {
        const auto &instructions = block->getInstructions();
        int numInstructions = instructions.size();

        if (numInstructions == 0) return;

        // 直接使用活跃性分析的结果，不再重新计算
        const auto &instructionLiveIn = blockInfo.instructionLiveIn;
        const auto &instructionLiveOut = blockInfo.instructionLiveOut;

        // 验证数据完整性
        if (instructionLiveIn.size() != static_cast<size_t>(numInstructions) ||
            instructionLiveOut.size() != static_cast<size_t>(numInstructions)) {
            Utils::Debug::error("指令级活跃性信息不完整");
            return;
        }

        // 处理跨函数调用的活跃变量（使用预计算的结果）
        handleCallInstructions(block, blockInfo.crossCallLiveVRegs);

        // 为每条指令添加干涉边（使用预计算的活跃性信息）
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

            // 添加干涉边（使用预计算的活跃性信息）
            addInterferenceEdges(i, defs, instructionLiveIn[i], instructionLiveOut[i]);
        }
    }

    void ARMRegisterAllocator::handleCallInstructions(ARMBasicBlock* /* block */, const std::set<int>& crossCallLiveVRegs) {
        // 标记跨函数调用存活的虚拟寄存器（使用预计算的结果）
        for (int vreg : crossCallLiveVRegs) {
            if (RegisterManager::isAllocatedRegister(vreg)) {
                Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(vreg);
                if (regType == Target::ARM::ARMRegType::FLOAT) {
                    crossCallLiveFPVRegs.insert(vreg);
                } else {
                    this->crossCallLiveVRegs.insert(vreg);  // 使用this->避免变量名冲突
                }
            }
        }
    }

    void ARMRegisterAllocator::addInterferenceEdges(int /* instrIndex */, const std::set<int>& defs,
                                                   const std::set<int>& liveIn, const std::set<int>& liveOut) {
        // 1. 为指令执行前同时活跃的变量添加干涉边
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

        // 3. 为每个被定义的变量添加干涉边
        for (int def : defs)
        {
            if (RegisterManager::isAllocatedRegister(def))
            {
                // def与指令执行前活跃的变量冲突（除了它自己）
                for (int liveVar : liveIn)
                {
                    if (liveVar != def)
                    {
                        addInterference(def, liveVar);
                    }
                }

                // def与指令执行后活跃的变量冲突（除了它自己）
                for (int liveVar : liveOut)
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
            // 使用RegisterManager检查是否为callee-saved寄存器
            if (RegisterManager::isCalleeSaved(physReg))
            {
                func->usedCalleesaved.insert(physReg);
            }
        }

        // 遍历浮点寄存器fpColorMapping，找出使用的callee-saved寄存器
        for (const auto &[vreg, physReg] : fpColorMapping)
        {
            // 使用RegisterManager检查是否为callee-saved寄存器
            if (RegisterManager::isCalleeSaved(physReg))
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
            // 使用RegisterManager检查是否为caller-saved寄存器
            if (RegisterManager::isCallerSaved(physReg))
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
        // 使用RegisterManager的接口获取可用寄存器
        availableGPRegisters = RegisterManager::getAvailableGPRs();
        availableFPRegisters = RegisterManager::getAvailableFPRs();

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
                int currentDegree = calculateDegree(vreg, remaining, false);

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
                    int srcPhysReg = colorMapping[moveInst.src];
                    int srcColorIndex = -1;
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
                    int dstPhysReg = colorMapping[moveInst.dst];
                    int dstColorIndex = -1;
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
                assignedColorIndex = assignColor(vreg, false);
            }

            if (assignedColorIndex == -1)
            {
                // 这不应该发生，因为这些节点的度数 < K
                Utils::Debug::error("无法为低度数节点 " + RegPrinter::formatVReg(vreg) + " 分配颜色");
                return false;
            }

            // 将颜色索引映射到物理寄存器ID
            int physReg = availableGPRegisters[assignedColorIndex];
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

            int assignedColorIndex = assignColor(vreg, false);

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledVRegs.insert(vreg);
                Utils::Debug::debug("选择虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器ID
                int physReg = availableGPRegisters[assignedColorIndex];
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
                int currentDegree = calculateDegree(vreg, remaining, true);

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

            int assignedColorIndex = assignColor(vreg, true);

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledFPVRegs.insert(vreg);
                Utils::Debug::debug("选择浮点虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器ID
                int physReg = availableFPRegisters[assignedColorIndex];
                fpColorMapping[vreg] = physReg;
            }
        }

        // 处理溢出候选
        for (int vreg : spillCandidates)
        {
            int assignedColorIndex = assignColor(vreg, true);

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledFPVRegs.insert(vreg);
                Utils::Debug::debug("选择浮点虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器ID
                int physReg = availableFPRegisters[assignedColorIndex];
                fpColorMapping[vreg] = physReg;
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
                    int physReg = colorIt->second;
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
                    int physReg = colorIt->second;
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

    int ARMRegisterAllocator::calculateDegree(int vreg, const std::set<int>& remaining, bool isFloatReg) const
    {
        int currentDegree = 0;
        const auto& graph = isFloatReg ? fpInterferenceGraph : interferenceGraph;

        auto graphIt = graph.find(vreg);
        if (graphIt != graph.end())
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

        return currentDegree;
    }

    int ARMRegisterAllocator::assignColor(int vreg, bool isFloatReg)
    {
        std::set<int> usedColors = isFloatReg ? getUsedFPColorIndices(vreg) : getUsedColorIndices(vreg);
        const auto& availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall)
        {
            // 优先分配callee-saved寄存器
            int startIndex = isFloatReg ? 16 : 7;  // 浮点从V8开始，整数从X19开始
            for (int colorIndex = startIndex; colorIndex < static_cast<int>(availableRegs.size()); ++colorIndex)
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
                int endIndex = isFloatReg ? static_cast<int>(availableRegs.size()) : 7;
                for (int colorIndex = 0; colorIndex < endIndex; ++colorIndex)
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
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableRegs.size()); ++colorIndex)
            {
                if (usedColors.find(colorIndex) == usedColors.end())
                {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        return assignedColorIndex;
    }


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
                    std::set<int> defs, uses;
                    livenessAnalyzer->computeDefUse(armInst, defs, uses);

                    // 检查溢出寄存器的使用和定义
                    std::vector<int> spilledUses, spilledDefs;
                    for (int use : uses)
                    {
                        if (currentFunc->spilledRegs.count(use) > 0)
                        {
                            spilledUses.push_back(use);
                        }
                    }
                    for (int def : defs)
                    {
                        if (currentFunc->spilledRegs.count(def) > 0)
                        {
                            spilledDefs.push_back(def);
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
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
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

                    // 复制指令并替换虚拟寄存器
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        ARMOperand op = armInst->getOperand(i);

                        // 替换寄存器操作数中的虚拟寄存器
                        if (op.isRegister() && RegisterManager::isAllocatedRegister(op.getValue()))
                        {
                            int vreg = op.getValue();
                            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(vreg);

                            if (regType == Target::ARM::ARMRegType::FLOAT)
                            {
                                if (fpColorMapping.count(vreg) > 0)
                                {
                                    int physReg = fpColorMapping[vreg];
                                    op = ARMOperand::createRegister(physReg, ARMRegType::FLOAT);
                                }
                                else if (currentFunc->spilledRegs.count(vreg) > 0)
                                {
                                    op = ARMOperand::createRegister(TEMP_REG, op.getRegType());
                                }
                            }
                            else
                            {
                                if (colorMapping.count(vreg) > 0)
                                {
                                    int physReg = colorMapping[vreg];
                                    op = ARMOperand::createRegister(physReg, op.getRegType());
                                }
                                else if (currentFunc->spilledRegs.count(vreg) > 0)
                                {
                                    op = ARMOperand::createRegister(TEMP_REG, op.getRegType());
                                }
                            }
                        }
                        // 替换内存操作数中的虚拟寄存器基址
                        else if (op.isMemory() && RegisterManager::isAllocatedRegister(op.getValue()))
                        {
                            int baseReg = op.getValue();
                            if (colorMapping.count(baseReg) > 0)
                            {
                                int physReg = colorMapping[baseReg];
                                op = ARMOperand::createMemory(physReg, op.getOffset());
                            }
                            else if (currentFunc->spilledRegs.count(baseReg) > 0)
                            {
                                op = ARMOperand::createMemory(TEMP_REG, op.getOffset());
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

                            Utils::Debug::verbose("插入STR: w" + std::to_string(TEMP_REG) + " -> [x29, #" + std::to_string(stackOffset) + "] for vreg"
                                + std::to_string(spilledVReg));
                        }
                    }

                    rewrittenInstructions++;
                }
                else if (hasVirtualReg)
                {
                    // 复制指令并替换虚拟寄存器
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                    {
                        ARMOperand op = armInst->getOperand(i);

                        // 替换寄存器操作数中的虚拟寄存器
                        if (op.isRegister() && RegisterManager::isAllocatedRegister(op.getValue()))
                        {
                            int vreg = op.getValue();
                            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(vreg);

                            if (regType == Target::ARM::ARMRegType::FLOAT)
                            {
                                if (fpColorMapping.count(vreg) > 0)
                                {
                                    int physReg = fpColorMapping[vreg];
                                    op = ARMOperand::createRegister(physReg, ARMRegType::FLOAT);
                                }
                            }
                            else
                            {
                                if (colorMapping.count(vreg) > 0)
                                {
                                    int physReg = colorMapping[vreg];
                                    op = ARMOperand::createRegister(physReg, op.getRegType());
                                }
                            }
                        }
                        // 替换内存操作数中的虚拟寄存器基址
                        else if (op.isMemory() && RegisterManager::isAllocatedRegister(op.getValue()))
                        {
                            int baseReg = op.getValue();
                            if (colorMapping.count(baseReg) > 0)
                            {
                                int physReg = colorMapping[baseReg];
                                op = ARMOperand::createMemory(physReg, op.getOffset());
                            }
                        }

                        newInst->addOperand(op);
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

    void ARMRegisterAllocator::insertCallerSavedPreservationCode(ARMFunction *func)
    {
        Utils::Debug::debug("开始处理跨函数调用存活的caller-saved寄存器");

        // 收集被分配给caller-saved寄存器的跨函数调用存活变量
        std::map<int, int> crossCallCallerSavedRegs;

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

                        // 在函数调用前保存caller-saved寄存器（跳过x0，因为它是参数寄存器）
                        for (const auto &[vreg, physReg] : crossCallCallerSavedRegs)
                        {
                            // 跳过x0，因为它用于传递函数参数
                            if (physReg == RegisterManager::getArgumentRegister(0, false))
                            {
                                Utils::Debug::verbose("跳过保存x0（参数寄存器）");
                                continue;
                            }

                            int stackOffset = regToStackOffset[vreg]; // 使用固定的栈槽

                            // physReg现在直接是物理寄存器ID
                            int physRegId = physReg;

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
                                        addInst->addOperand(ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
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

                            Utils::Debug::verbose("在函数调用前保存: " + RegisterManager::getPhysicalRegisterName(physRegId) + " -> [x29, #" + std::to_string(stackOffset) + "]");
                        }

                        // 复制函数调用指令
                        auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                        for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                        {
                            newInst->addOperand(armInst->getOperand(i));
                        }
                        newInst->setCondition(armInst->getCondition());
                        newInstructions.push_back(std::move(newInst));

                        // 在函数调用后恢复caller-saved寄存器（跳过x0，因为它包含返回值）
                        for (const auto &[vreg, physReg] : crossCallCallerSavedRegs)
                        {
                            // 跳过x0，因为它包含函数返回值
                            if (physReg == RegisterManager::getReturnRegister(false))
                            {
                                Utils::Debug::verbose("跳过恢复x0（返回值寄存器）");
                                continue;
                            }

                            int stackOffset = regToStackOffset[vreg]; // 使用相同的固定栈槽

                            // physReg现在直接是物理寄存器ID
                            int physRegId = physReg;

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

                            Utils::Debug::verbose("在函数调用后恢复: [x29, #" + std::to_string(stackOffset) + "] -> " + RegisterManager::getPhysicalRegisterName(physRegId));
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
