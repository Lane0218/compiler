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
        , isFirstAllocation(true)
    {

        // 初始化分析器
        cfAnalyzer = std::make_unique<Analysis::ARMControlFlowAnalysis>();
        livenessAnalyzer = std::make_unique<Analysis::ARMLivenessAnalysis>();

        // 初始化可用寄存器
        availableGPRegisters = RegisterManager::getAvailableGPRs();
        availableFPRegisters = RegisterManager::getAvailableFPRs();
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

        // 重置增量更新相关状态
        isFirstAllocation = true;
        cachedIntVRegs.clear();
        cachedFpVRegs.clear();
        newlyCreatedSpillRegs.clear();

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

        // 分配成功，开始迭代式重写和重新分配
        bool      hasNewSpillRegs = true;
        int       rewriteAttempt = 1;
        const int maxRewriteAttempts = 10; // 防止无限循环

        while (hasNewSpillRegs && rewriteAttempt <= maxRewriteAttempts)
        {
            Utils::Debug::debug("开始第 " + std::to_string(rewriteAttempt) + " 轮重写");

            // 清空新创建的寄存器集合
            newlyCreatedSpillRegs.clear();

            // 重写函数，可能会创建新的溢出临时寄存器
            rewriteFunction(func);

            // 检查是否创建了新的临时寄存器
            hasNewSpillRegs = !newlyCreatedSpillRegs.empty();

            if (hasNewSpillRegs)
            {
                Utils::Debug::debug("第 " + std::to_string(rewriteAttempt) + " 轮重写创建了 " + std::to_string(newlyCreatedSpillRegs.size())
                    + " 个新的溢出临时寄存器，需要重新分配");

                // 重新分析活跃性信息
                Analysis::ARMLivenessAnalysis livenessAnalysis;
                livenessInfo = livenessAnalysis.analyze(func, *cfInfo);

                // 重新分析控制流信息
                Analysis::ARMControlFlowAnalysis cfAnalysis;
                cfInfo = cfAnalysis.analyze(func);

                // 重新进行寄存器分配（使用增量更新的寄存器集合）
                success = performRegisterAllocation(func, *livenessInfo, *cfInfo);

                if (!success)
                {
                    Utils::Debug::error("重新分配溢出临时寄存器失败");
                    return false;
                }

                rewriteAttempt++;
            }
            else
            {
                Utils::Debug::debug("第 " + std::to_string(rewriteAttempt) + " 轮重写没有创建新的溢出临时寄存器，完成");
            }
        }

        if (rewriteAttempt > maxRewriteAttempts)
        {
            Utils::Debug::error("达到最大重写尝试次数，可能存在无限循环");
            return false;
        }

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

        if (isFirstAllocation)
        {
            // 第一轮：完全扫描所有指令
            Utils::Debug::debug("第一轮分配：完全扫描收集虚拟寄存器");
            collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);

            // 缓存结果
            cachedIntVRegs = intVRegs;
            cachedFpVRegs = fpVRegs;
            isFirstAllocation = false;
        }
        else
        {
            // 后续轮次：使用缓存 + 增量更新
            Utils::Debug::debug("后续轮次：使用缓存 + 增量更新");
            intVRegs = cachedIntVRegs;
            fpVRegs = cachedFpVRegs;

            // 增量添加新创建的溢出临时寄存器
            updateVirtualRegisterSets(intVRegs, fpVRegs);

            // 更新缓存
            cachedIntVRegs = intVRegs;
            cachedFpVRegs = fpVRegs;
        }

        // 3. 构建干涉图（分别为整数和浮点寄存器）
        buildInterferenceGraph(func, livenessInfo, cfInfo);

        // 4. 排除已经溢出的寄存器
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

        // 5. 分别进行图着色
        bool intSuccess = true;
        bool fpSuccess = true;

        if (!intVRegsToAllocate.empty())
        {
            intSuccess = colorGraph(intVRegsToAllocate, false);
        }

        if (!fpVRegsToAllocate.empty())
        {
            fpSuccess = colorGraph(fpVRegsToAllocate, true);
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

    void ARMRegisterAllocator::updateVirtualRegisterSets(std::set<int> &intVRegs, std::set<int> &fpVRegs)
    {
        // 将新创建的溢出临时寄存器添加到相应的类型集合中
        for (int regId : newlyCreatedSpillRegs)
        {
            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(regId);

            if (regType == Target::ARM::ARMRegType::FLOAT)
            {
                fpVRegs.insert(regId);
                Utils::Debug::debug("添加新的浮点溢出临时寄存器: " + RegPrinter::formatVReg(regId));
            }
            else
            {
                intVRegs.insert(regId);
                Utils::Debug::debug("添加新的整数溢出临时寄存器: " + RegPrinter::formatVReg(regId));
            }
        }

        // 清空本轮新创建的寄存器集合，为下一轮做准备
        newlyCreatedSpillRegs.clear();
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
    }

    void ARMRegisterAllocator::addStandardInterferences(ARMBasicBlock *block, const Analysis::BlockLivenessInfo &blockInfo)
    {
        const auto &instructions = block->getInstructions();
        int         numInstructions = instructions.size();

        if (numInstructions == 0)
            return;

        // 直接使用活跃性分析的结果，不再重新计算
        const auto &instructionLiveIn = blockInfo.instructionLiveIn;
        const auto &instructionLiveOut = blockInfo.instructionLiveOut;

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

    void ARMRegisterAllocator::handleCallInstructions(ARMBasicBlock * /* block */, const std::set<int> &crossCallLiveVRegs)
    {
        // 标记跨函数调用存活的虚拟寄存器（使用预计算的结果）
        for (int vreg : crossCallLiveVRegs)
        {
            if (RegisterManager::isAllocatedRegister(vreg))
            {
                Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(vreg);
                if (regType == Target::ARM::ARMRegType::FLOAT)
                {
                    crossCallLiveFPVRegs.insert(vreg);
                }
                else
                {
                    this->crossCallLiveVRegs.insert(vreg); // 使用this->避免变量名冲突
                }
            }
        }
    }

    void ARMRegisterAllocator::addInterferenceEdges(
        int /* instrIndex */, const std::set<int> &defs, const std::set<int> &liveIn, const std::set<int> &liveOut)
    {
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

        if (armType1 == armType2)
        {
            // 相同类型的寄存器肯定会干涉
            shouldInterfere = true;
        }
        else if ((armType1 == Target::ARM::ARMRegType::INTEGER && armType2 == Target::ARM::ARMRegType::POINTER)
            || (armType1 == Target::ARM::ARMRegType::POINTER && armType2 == Target::ARM::ARMRegType::INTEGER))
        {
            // ARM64中，INTEGER(w)和POINTER(x)使用同一个物理寄存器，会产生干涉
            shouldInterfere = true;
        }

        if (shouldInterfere)
        {
            if (armType1 == Target::ARM::ARMRegType::FLOAT || armType2 == Target::ARM::ARMRegType::FLOAT)
            {
                // 如果任一寄存器是浮点类型，加入浮点干涉图
                fpInterferenceGraph[vreg1].insert(vreg2);
                fpInterferenceGraph[vreg2].insert(vreg1);
            }
            else
            {
                // 否则加入整数干涉图（包括INTEGER和POINTER类型）
                interferenceGraph[vreg1].insert(vreg2);
                interferenceGraph[vreg2].insert(vreg1);
            }
        }
    }

    bool ARMRegisterAllocator::colorGraph(const std::set<int> &virtualRegs, bool isFloatReg)
    {
        // 根据寄存器类型选择相应的溢出集合
        auto &spilledSet = isFloatReg ? spilledFPVRegs : spilledVRegs;

        // 注意：不要清空colorMapping/fpColorMapping，因为溢出候选的颜色映射需要保留
        spilledSet.clear();

        // 1. 简化阶段
        std::stack<int> simplifyStack;
        std::set<int>   spillCandidates = simplify(virtualRegs, simplifyStack, isFloatReg);

        // 2. 选择阶段
        if (!select(simplifyStack, spillCandidates, isFloatReg))
        {
            return false; // 需要溢出
        }

        return true;
    }

    std::set<int> ARMRegisterAllocator::simplify(const std::set<int> &virtualRegs, std::stack<int> &simplifyStack, bool isFloatReg)
    {
        std::set<int> remaining = virtualRegs;
        std::set<int> spillCandidates;

        // 根据寄存器类型选择相应的颜色数量
        int numColors = isFloatReg ? availableFPRegisters.size() : availableGPRegisters.size();

        bool changed = true;
        while (changed)
        {
            changed = false;

            // 查找度数 < K 的节点
            for (auto it = remaining.begin(); it != remaining.end();)
            {
                int vreg = *it;

                // 计算当前度数（只考虑剩余节点中的邻居）
                int currentDegree = calculateDegree(vreg, remaining, isFloatReg);

                if (currentDegree < numColors)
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

    bool ARMRegisterAllocator::select(std::stack<int> &simplifyStack, const std::set<int> &spillCandidates, bool isFloatReg)
    {
        // 根据寄存器类型选择相应的数据结构
        auto       &spilledSet = isFloatReg ? spilledFPVRegs : spilledVRegs;
        auto       &mapping = isFloatReg ? fpColorMapping : colorMapping;
        const auto &availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

        // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
        while (!simplifyStack.empty())
        {
            int vreg = simplifyStack.top();
            simplifyStack.pop();

            int assignedColorIndex = -1;

            // 对于整数寄存器，首先检查是否可以通过move指令合并来分配颜色
            if (!isFloatReg)
            {
                std::set<int> usedColors = getUsedColorIndices(vreg, false);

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
            }

            // 如果move指令合并失败或者是浮点寄存器，使用常规分配策略
            if (assignedColorIndex == -1)
            {
                assignedColorIndex = assignColor(vreg, isFloatReg);
            }

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledSet.insert(vreg);
                Utils::Debug::debug("选择" + std::string(isFloatReg ? "浮点" : "") + "虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器ID
                int physReg = availableRegs[assignedColorIndex];
                mapping[vreg] = physReg;
            }
        }

        // 然后尝试为溢出候选分配颜色
        for (int vreg : spillCandidates)
        {
            // 跳过已经溢出的寄存器（只对整数寄存器检查，因为浮点寄存器没有这个检查）
            if (!isFloatReg && currentFunc->spilledRegs.count(vreg) > 0)
            {
                continue;
            }

            int assignedColorIndex = assignColor(vreg, isFloatReg);

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledSet.insert(vreg);
                Utils::Debug::debug("选择" + std::string(isFloatReg ? "浮点" : "") + "虚拟寄存器 " + RegPrinter::formatVReg(vreg) + " 进行溢出");
            }
            else
            {
                // 将颜色索引映射到物理寄存器ID
                int physReg = availableRegs[assignedColorIndex];
                mapping[vreg] = physReg;
            }
        }

        // 如果有溢出，返回失败
        if (!spilledSet.empty())
        {
            return false;
        }

        return true;
    }

    std::set<int> ARMRegisterAllocator::getUsedColorIndices(int vreg, bool isFloatReg) const
    {
        std::set<int> usedColorIndices;

        // 根据寄存器类型选择相应的干涉图和颜色映射
        const auto &graph = isFloatReg ? fpInterferenceGraph : interferenceGraph;
        const auto &mapping = isFloatReg ? fpColorMapping : colorMapping;
        const auto &availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

        auto it = graph.find(vreg);
        if (it != graph.end())
        {
            for (int neighbor : it->second)
            {
                auto colorIt = mapping.find(neighbor);
                if (colorIt != mapping.end())
                {
                    // 找到物理寄存器对应的颜色索引
                    int physReg = colorIt->second;
                    for (int i = 0; i < static_cast<int>(availableRegs.size()); ++i)
                    {
                        if (availableRegs[i] == physReg)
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

    int ARMRegisterAllocator::calculateDegree(int vreg, const std::set<int> &remaining, bool isFloatReg) const
    {
        int         currentDegree = 0;
        const auto &graph = isFloatReg ? fpInterferenceGraph : interferenceGraph;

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
        std::set<int> usedColors = getUsedColorIndices(vreg, isFloatReg);
        const auto   &availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall)
        {
            // 优先分配callee-saved寄存器
            int startIndex = isFloatReg ? 16 : 7; // 浮点从V8开始，整数从X19开始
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
        // ARM64要求8字节对齐，直接按8字节递增，避免重复对齐
        spillSlotOffset += 8;
        int offset = -spillSlotOffset;

        // 2. 记录溢出寄存器
        func->spilledRegs.insert(spilledVReg);

        // 3. 插入load/store指令（参考旧实现的正确逻辑）
        func->setSpillSlot(spilledVReg, offset);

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

    void ARMRegisterAllocator::rewriteFunction(ARMFunction *func)
    {

        // 首先处理跨函数调用存活的caller-saved寄存器
        insertCallerSavedPreservationCode(func);

        int totalInstructions = 0;
        int rewrittenInstructions = 0;

        // 为整个函数创建溢出寄存器到临时寄存器的映射
        std::map<int, int> spilledRegToTempReg; // 溢出寄存器 -> 临时寄存器的映射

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

                    // 为所有涉及的溢出寄存器创建临时寄存器（如果还没有创建的话）
                    std::set<int> allSpilledRegs;
                    allSpilledRegs.insert(spilledUses.begin(), spilledUses.end());
                    allSpilledRegs.insert(spilledDefs.begin(), spilledDefs.end());

                    for (int spilledVReg : allSpilledRegs)
                    {
                        // 只有当映射中不存在时才创建新的临时寄存器
                        if (spilledRegToTempReg.find(spilledVReg) == spilledRegToTempReg.end())
                        {
                            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);
                            RegisterType spillRegType = (regType == Target::ARM::ARMRegType::FLOAT) ? RegisterType::FLOAT : RegisterType::INTEGER;
                            int          tempReg = RegisterManager::allocateSpillRegister(spillRegType);
                            spilledRegToTempReg[spilledVReg] = tempReg;
                            newlyCreatedSpillRegs.insert(tempReg);
                            Utils::Debug::debug(
                                "为溢出寄存器 " + RegPrinter::formatVReg(spilledVReg) + " 创建临时寄存器 " + RegPrinter::formatVReg(tempReg));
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
                            int                     tempReg = spilledRegToTempReg[spilledVReg];
                            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);

                            auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                            ldrInst->addOperand(ARMOperand::createRegister(tempReg, regType));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 为基址计算创建新的虚拟寄存器
                                int tempBaseReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                newlyCreatedSpillRegs.insert(tempBaseReg);

                                // 1. 计算新的基址：ADD tempBaseReg, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                        addInst->addOperand(
                                            ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                        subInst->addOperand(
                                            ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    // 为MOV指令创建另一个临时寄存器
                                    int tempMovReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                    newlyCreatedSpillRegs.insert(tempMovReg);

                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                ldrInst->addOperand(ARMOperand::createMemory(tempBaseReg, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(ldrInst));

                            Utils::Debug::verbose("插入LDR: " + RegPrinter::formatVReg(tempReg) + " <- [x29, #" + std::to_string(stackOffset)
                                + "] for " + RegPrinter::formatVReg(spilledVReg));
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
                            int                     vreg = op.getValue();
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
                                    // 使用对应的临时寄存器
                                    int tempReg = spilledRegToTempReg[vreg];
                                    op = ARMOperand::createRegister(tempReg, op.getRegType());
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
                                    // 使用对应的临时寄存器
                                    int tempReg = spilledRegToTempReg[vreg];
                                    op = ARMOperand::createRegister(tempReg, op.getRegType());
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
                                // 使用对应的临时寄存器
                                int tempReg = spilledRegToTempReg[baseReg];
                                op = ARMOperand::createMemory(tempReg, op.getOffset());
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
                            int                     tempReg = spilledRegToTempReg[spilledVReg];
                            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);

                            auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                            strInst->addOperand(ARMOperand::createRegister(tempReg, regType));

                            // 检查偏移量是否超出ARM64立即数范围
                            if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0))
                            {
                                // 偏移量超出范围，需要分解为基址+偏移量
                                // 为基址计算创建新的虚拟寄存器
                                int tempBaseReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                newlyCreatedSpillRegs.insert(tempBaseReg);

                                // 1. 计算新的基址：ADD x16, x29, #stackOffset
                                if (stackOffset >= -4095 && stackOffset <= 4095)
                                {
                                    if (stackOffset >= 0)
                                    {
                                        auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                        addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                        addInst->addOperand(
                                            ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                        newInstructions.push_back(std::move(addInst));
                                    }
                                    else
                                    {
                                        auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                        subInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                        subInst->addOperand(
                                            ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                        subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                        newInstructions.push_back(std::move(subInst));
                                    }
                                }
                                else
                                {
                                    // 为MOV指令创建另一个临时寄存器
                                    int tempMovReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                    newlyCreatedSpillRegs.insert(tempMovReg);

                                    auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                    movInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                    movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(movInst));

                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                    newInstructions.push_back(std::move(addInst));
                                }

                                // 2. 使用新的基址寄存器，偏移量为0
                                strInst->addOperand(ARMOperand::createMemory(tempBaseReg, 0));

                                Utils::Debug::info(
                                    "[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                            }
                            else
                            {
                                strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                            }

                            newInstructions.push_back(std::move(strInst));

                            Utils::Debug::verbose("插入STR: " + RegPrinter::formatVReg(tempReg) + " -> [x29, #" + std::to_string(stackOffset)
                                + "] for " + RegPrinter::formatVReg(spilledVReg));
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
                            int                     vreg = op.getValue();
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

                    // 所有函数调用都需要完整的寄存器保护
                    Utils::Debug::verbose("为函数 " + targetFunction + " 进行寄存器保护");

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
                            // 为基址计算创建新的虚拟寄存器
                            int tempBaseReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                            newlyCreatedSpillRegs.insert(tempBaseReg);

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095)
                            {
                                if (stackOffset >= 0)
                                {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                }
                                else
                                {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createRegister(RegisterManager::getFramePointerRegister(), ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            }
                            else
                            {
                                // 为MOV指令创建另一个临时寄存器
                                int tempMovReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                newlyCreatedSpillRegs.insert(tempMovReg);

                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            strInst->addOperand(ARMOperand::createMemory(tempBaseReg, 0));

                            Utils::Debug::info(
                                "[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                        }
                        else
                        {
                            strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        newInstructions.push_back(std::move(strInst));

                        Utils::Debug::verbose("在函数调用前保存: " + RegisterManager::getPhysicalRegisterName(physRegId) + " -> [x29, #"
                            + std::to_string(stackOffset) + "]");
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
                            // 为基址计算创建新的虚拟寄存器
                            int tempBaseReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                            newlyCreatedSpillRegs.insert(tempBaseReg);

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095)
                            {
                                if (stackOffset >= 0)
                                {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                }
                                else
                                {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            }
                            else
                            {
                                // 为MOV指令创建另一个临时寄存器
                                int tempMovReg = RegisterManager::allocateSpillRegister(RegisterType::INTEGER);
                                newlyCreatedSpillRegs.insert(tempMovReg);

                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(tempBaseReg, ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(RegisterManager::getPhysicalRegister(29), ARMRegType::POINTER));
                                addInst->addOperand(ARMOperand::createRegister(tempMovReg, ARMRegType::POINTER));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            ldrInst->addOperand(ARMOperand::createMemory(tempBaseReg, 0));

                            Utils::Debug::info(
                                "[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) + " 超出范围，分解为基址计算+零偏移访问");
                        }
                        else
                        {
                            ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        newInstructions.push_back(std::move(ldrInst));

                        Utils::Debug::verbose("在函数调用后恢复: [x29, #" + std::to_string(stackOffset) + "] -> "
                            + RegisterManager::getPhysicalRegisterName(physRegId));
                    } // 结束函数的寄存器保护处理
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
