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
        , currentSpillIteration(0)
    {

        // 初始化分析器
        cfAnalyzer = std::make_unique<Analysis::ARMControlFlowAnalysis>();
        livenessAnalyzer = std::make_unique<Analysis::ARMLivenessAnalysis>();

        // 初始化可用寄存器
        availableGPRegisters = RegisterManager::getAvailableGPRs();
        availableFPRegisters = RegisterManager::getAvailableFPRs();

        // 移除预留临时寄存器的初始化
        // spillTempGPRegisters = RegisterManager::getSpillTemporaryRegisters(false);
        // spillTempFPRegisters = RegisterManager::getSpillTemporaryRegisters(true);
    }

    bool ARMRegisterAllocator::runOnFunction(ARMFunction *func)
    {
        if (!func)
        {
            Utils::Debug::error("寄存器分配器：空函数指针");
            return false;
        }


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
        currentSpillIteration = 0; // 重置溢出迭代计数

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
        int  maxAttempts = 500; // 大幅增加最大尝试次数，支持更多溢出（处理极端复杂函数如30_many_dimensions）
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
                    // 检查溢出迭代次数
                    currentSpillIteration++;
                    Utils::Debug::debug("开始第 " + std::to_string(currentSpillIteration) + " 轮溢出处理");

                    if (currentSpillIteration > MAX_SPILL_ITERATIONS)
                    {
                        Utils::Debug::error("溢出迭代次数超过限制 " + std::to_string(MAX_SPILL_ITERATIONS) + "，可能存在死循环");
                        return false;
                    }

                    // 收集所有溢出的寄存器
                    std::set<int> allSpilledRegs;

                    // 添加整数溢出寄存器
                    for (int spilledVReg : spilledVRegs)
                    {
                        allSpilledRegs.insert(spilledVReg);
                        Utils::Debug::debug("选择整数寄存器溢出: " + std::to_string(spilledVReg));
                    }

                    // 添加浮点溢出寄存器
                    for (int spilledVReg : spilledFPVRegs)
                    {
                        allSpilledRegs.insert(spilledVReg);
                        Utils::Debug::debug("选择浮点寄存器溢出: " + std::to_string(spilledVReg));
                    }

                    // 为所有溢出寄存器分配栈槽
                    for (int spilledVReg : allSpilledRegs)
                    {
                        handleSpill(func, spilledVReg);
                    }

                    // 一次性插入所有溢出寄存器的load/store指令
                    insertSpillInstructions(func, allSpilledRegs);

                    // 重新分析活跃性信息（因为插入了新指令，活跃区间发生变化）
                    Analysis::ARMLivenessAnalysis livenessAnalysis;
                    livenessInfo = livenessAnalysis.analyze(func, *cfInfo);

                    // 清空溢出集合，溢出寄存器已经用物理寄存器处理，不再参与分配
                    spilledVRegs.clear();
                    spilledFPVRegs.clear();

                    // 重要：清空缓存，强制重新收集虚拟寄存器
                    // 因为插入了新的load/store指令，虚拟寄存器集合发生了变化
                    // 但溢出的虚拟寄存器已经被物理寄存器替换，不会再出现在新的集合中
                    isFirstAllocation = true;
                    cachedIntVRegs.clear();
                    cachedFpVRegs.clear();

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

        // 分配成功，进行最终代码重写
        rewriteFunction(func);

        // 收集使用的callee-saved寄存器信息
        collectUsedCalleeSavedRegisters(func);

        // 收集使用的caller-saved寄存器信息
        collectUsedCallerSavedRegisters(func);

        return true;
    }

    void ARMRegisterAllocator::addRegisterAliasInterferences(const std::set<int>& defs, const std::set<int>& uses,
                                                           const std::set<int>& liveIn, const std::set<int>& liveOut)
    {
        // 检查定义的寄存器是否与活跃的寄存器存在w/x别名冲突
        for (int defReg : defs) {
            if (!RegisterManager::isAllocatedRegister(defReg)) continue;

            Target::ARM::ARMRegType defType = RegisterManager::getRegisterType(defReg);

            // 检查与活跃寄存器的别名冲突
            for (int liveReg : liveOut) {
                if (!RegisterManager::isAllocatedRegister(liveReg)) continue;
                if (defReg == liveReg) continue; // 跳过自己

                Target::ARM::ARMRegType liveType = RegisterManager::getRegisterType(liveReg);

                // 检查是否存在w/x别名冲突的风险
                if (hasRegisterAliasConflict(defReg, defType, liveReg, liveType)) {
                    // 强制添加干涉边，防止它们被分配到同一个物理寄存器
                    addInterference(defReg, liveReg);
                }
            }
        }
    }

    bool ARMRegisterAllocator::isRegisterUsedAsAddress(int vreg, ARMBasicBlock* currentBlock)
    {
        // 在当前基本块中查找vreg是否被用作内存地址
        for (auto& inst : currentBlock->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查指令中是否有内存操作数使用了这个寄存器
            for (const auto& op : armInst->getOperands()) {
                if (op.isMemory() && op.getValue() == vreg) {
                    return true;
                }
            }
        }

        return false;
    }

    bool ARMRegisterAllocator::hasRegisterAliasConflict(int reg1, Target::ARM::ARMRegType type1,
                                                       int reg2, Target::ARM::ARMRegType type2)
    {
        // 如果两个寄存器类型相同，没有别名冲突
        if (type1 == type2) return false;

        // 检查INTEGER(w寄存器)和POINTER(x寄存器)之间的冲突
        // 这是最常见的别名冲突情况
        if ((type1 == Target::ARM::ARMRegType::INTEGER && type2 == Target::ARM::ARMRegType::POINTER) ||
            (type1 == Target::ARM::ARMRegType::POINTER && type2 == Target::ARM::ARMRegType::INTEGER)) {

            // 进一步检查：如果一个寄存器被用作地址，另一个被用作数值，
            // 它们不能分配到同一个物理寄存器
            bool reg1IsAddress = (type1 == Target::ARM::ARMRegType::POINTER) ||
                               isRegisterUsedAsAddress(reg1, currentFunc->getBasicBlocks()[0].get());
            bool reg2IsAddress = (type2 == Target::ARM::ARMRegType::POINTER) ||
                               isRegisterUsedAsAddress(reg2, currentFunc->getBasicBlocks()[0].get());

            if (reg1IsAddress || reg2IsAddress) {
                return true; // 存在别名冲突风险
            }
        }

        return false;
    }

    std::string ARMRegisterAllocator::getRegTypeString(Target::ARM::ARMRegType type)
    {
        switch (type) {
            case Target::ARM::ARMRegType::INTEGER: return "INTEGER(w)";
            case Target::ARM::ARMRegType::POINTER: return "POINTER(x)";
            case Target::ARM::ARMRegType::FLOAT: return "FLOAT(s)";
            default: return "UNKNOWN";
        }
    }

    bool ARMRegisterAllocator::performRegisterAllocation(
        ARMFunction *func, const Analysis::ARMLivenessInfo &livenessInfo, const Analysis::ARMControlFlowInfo &cfInfo)
    {
        // 1. 收集虚拟寄存器并建立类型映射
        std::set<int> intVRegs, fpVRegs;

        if (isFirstAllocation)
        {
            // 第一轮：完全扫描所有指令
            collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);

            // 缓存结果
            cachedIntVRegs = intVRegs;
            cachedFpVRegs = fpVRegs;
            isFirstAllocation = false;
        }
        else
        {
            // 后续轮次：使用缓存（不再需要增量更新，因为不创建临时寄存器）
            intVRegs = cachedIntVRegs;
            fpVRegs = cachedFpVRegs;
        }

        // 3. 构建干涉图（分别为整数和浮点寄存器）
        buildInterferenceGraph(func, livenessInfo, cfInfo);

        // 4. 让所有虚拟寄存器参与分配（包括溢出寄存器）
        // 溢出寄存器在插入load/store后活跃区间变短，可能能够成功分配
        std::set<int> intVRegsToAllocate = intVRegs;
        std::set<int> fpVRegsToAllocate = fpVRegs;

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

        // DEBUG: 统计溢出临时虚拟寄存器
        int spillIntCount = 0, spillFpCount = 0;
        for (int vreg : intVRegs)
        {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX)
            {
                spillIntCount++;
            }
        }
        for (int vreg : fpVRegs)
        {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX)
            {
                spillFpCount++;
            }
        }

        Utils::Debug::debug("收集到虚拟寄存器: 整数=" + std::to_string(intVRegs.size()) +
                          " (其中溢出临时=" + std::to_string(spillIntCount) + "), 浮点=" +
                          std::to_string(fpVRegs.size()) + " (其中溢出临时=" + std::to_string(spillFpCount) + ")");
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

            // 添加w/x寄存器别名冲突检测
            addRegisterAliasInterferences(defs, uses, instructionLiveIn[i], instructionLiveOut[i]);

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
        int instrIndex, const std::set<int> &defs, const std::set<int> &liveIn, const std::set<int> &liveOut)
    {
        // DEBUG: 记录溢出临时虚拟寄存器的活跃情况
        bool hasSpillRegs = false;
        for (int vreg : liveIn) {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                hasSpillRegs = true;
                break;
            }
        }
        for (int vreg : liveOut) {
            if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                hasSpillRegs = true;
                break;
            }
        }
        if (hasSpillRegs) {
            Utils::Debug::debug("指令" + std::to_string(instrIndex) + "活跃区间包含溢出临时虚拟寄存器");

            // 显示完整的LiveIn（包括所有寄存器）
            std::string liveInStr = "完整LiveIn: ";
            for (int vreg : liveIn) {
                liveInStr += std::to_string(vreg) + " ";
            }
            Utils::Debug::debug(liveInStr);

            // 显示完整的LiveOut（包括所有寄存器）
            std::string liveOutStr = "完整LiveOut: ";
            for (int vreg : liveOut) {
                liveOutStr += std::to_string(vreg) + " ";
            }
            Utils::Debug::debug(liveOutStr);

            // 只显示溢出临时虚拟寄存器
            std::string spillInStr = "溢出LiveIn: ";
            for (int vreg : liveIn) {
                if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                    spillInStr += std::to_string(vreg) + " ";
                }
            }
            std::string spillOutStr = "溢出LiveOut: ";
            for (int vreg : liveOut) {
                if (vreg >= RegID::SPILL_BASE && vreg <= RegID::SPILL_MAX) {
                    spillOutStr += std::to_string(vreg) + " ";
                }
            }
            Utils::Debug::debug(spillInStr);
            Utils::Debug::debug(spillOutStr);
        }

        // 1. 为指令执行前同时活跃的变量添加干涉边
        for (auto it1 = liveIn.begin(); it1 != liveIn.end(); ++it1)
        {
            for (auto it2 = std::next(it1); it2 != liveIn.end(); ++it2)
            {
                if (RegisterManager::isAllocatedRegister(*it1) && RegisterManager::isAllocatedRegister(*it2))
                {
                    // DEBUG: 标记干涉来源
                    bool isSpillReg1 = (*it1 >= RegID::SPILL_BASE && *it1 <= RegID::SPILL_MAX);
                    bool isSpillReg2 = (*it2 >= RegID::SPILL_BASE && *it2 <= RegID::SPILL_MAX);
                    if (isSpillReg1 || isSpillReg2) {
                        Utils::Debug::debug("干涉来源[LiveIn互相干涉]: 指令" + std::to_string(instrIndex) + " " + std::to_string(*it1) + " <-> " + std::to_string(*it2));
                    }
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
                    // DEBUG: 标记干涉来源
                    bool isSpillReg1 = (*it1 >= RegID::SPILL_BASE && *it1 <= RegID::SPILL_MAX);
                    bool isSpillReg2 = (*it2 >= RegID::SPILL_BASE && *it2 <= RegID::SPILL_MAX);
                    if (isSpillReg1 || isSpillReg2) {
                        Utils::Debug::debug("干涉来源[LiveOut互相干涉]: 指令" + std::to_string(instrIndex) + " " + std::to_string(*it1) + " <-> " + std::to_string(*it2));
                    }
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
                        // DEBUG: 标记干涉来源
                        bool isSpillRegDef = (def >= RegID::SPILL_BASE && def <= RegID::SPILL_MAX);
                        bool isSpillRegLive = (liveVar >= RegID::SPILL_BASE && liveVar <= RegID::SPILL_MAX);
                        if (isSpillRegDef || isSpillRegLive) {
                            Utils::Debug::debug("干涉来源[Def与LiveIn]: 指令" + std::to_string(instrIndex) + " def=" + std::to_string(def) + " liveVar=" + std::to_string(liveVar));
                        }
                        addInterference(def, liveVar);
                    }
                }

                // 移除错误的干涉逻辑：def与liveOut中其他变量的干涉
                // 原因：仅仅因为两个变量都在liveOut中，不意味着它们的活跃区间重叠
                // 这会导致溢出临时虚拟寄存器与大量不相关的寄存器产生错误的干涉边

                // 同一指令中定义的变量互相冲突
                for (int otherDef : defs)
                {
                    if (otherDef != def && RegisterManager::isAllocatedRegister(otherDef))
                    {
                        // DEBUG: 标记干涉来源
                        bool isSpillRegDef = (def >= RegID::SPILL_BASE && def <= RegID::SPILL_MAX);
                        bool isSpillRegOther = (otherDef >= RegID::SPILL_BASE && otherDef <= RegID::SPILL_MAX);
                        if (isSpillRegDef || isSpillRegOther) {
                            Utils::Debug::debug("干涉来源[同指令Def互相干涉]: 指令" + std::to_string(instrIndex) + " " + std::to_string(def) + " <-> " + std::to_string(otherDef));
                        }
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

        // 扫描函数中的所有指令，查找直接使用的物理寄存器
        for (auto &bb : func->getBasicBlocks())
        {
            for (auto &inst : bb->getInstructions())
            {
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());
                for (const auto &op : armInst->getOperands())
                {
                    if (op.isRegister() && RegisterManager::isPhysicalRegister(op.getValue()))
                    {
                        int physReg = op.getValue();
                        if (RegisterManager::isCalleeSaved(physReg))
                        {
                            func->usedCalleesaved.insert(physReg);
                        }
                    }
                }
            }
        }

    }

    void ARMRegisterAllocator::collectUsedCallerSavedRegisters(ARMFunction *func)
    {
        if (!func)
            return;

        // 清空之前的记录
        func->usedCallersaved.clear();

        // 收集所有使用的caller-saved寄存器，用于ARMModule::addCallerSaved
        // 只有在函数调用时可能被破坏的寄存器才需要保存和恢复
        for (const auto &[vreg, physReg] : colorMapping)
        {

            // 使用RegisterManager检查是否为caller-saved寄存器
            if (RegisterManager::isCallerSaved(physReg))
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
        if (vreg1 == vreg2)
        {
            return; // 忽略自干涉
        }

        // 跳过已溢出的寄存器（已经用物理寄存器处理，不再参与分配）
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
            // DEBUG: 记录溢出临时虚拟寄存器的干涉及其来源
            bool isSpillReg1 = (vreg1 >= RegID::SPILL_BASE && vreg1 <= RegID::SPILL_MAX);
            bool isSpillReg2 = (vreg2 >= RegID::SPILL_BASE && vreg2 <= RegID::SPILL_MAX);
            if (isSpillReg1 || isSpillReg2)
            {
                Utils::Debug::debug("溢出临时虚拟寄存器干涉: " + std::to_string(vreg1) + " <-> " + std::to_string(vreg2) + " [来源追踪]");
            }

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
            // 移除跳过溢出寄存器的逻辑，让溢出寄存器在插入load/store后继续参与分配
            int assignedColorIndex = assignColor(vreg, isFloatReg);

            if (assignedColorIndex == -1)
            {
                // 无法分配颜色，需要溢出
                spilledSet.insert(vreg);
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


        // 记录溢出寄存器到模块级别，大小固定为8字节
        func->getParent()->recordSpilledReg(func, spilledVReg, 8);

        // 记录溢出寄存器到函数级别（用于后续判断）
        func->spilledRegs.insert(spilledVReg);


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

    void ARMRegisterAllocator::insertSpillInstructions(ARMFunction *func, const std::set<int>& spilledVRegs)
    {
        Utils::Debug::debug("开始插入溢出指令，溢出寄存器数量: " + std::to_string(spilledVRegs.size()));

        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;
            Utils::Debug::debug("处理基本块，原指令数量: " + std::to_string(bb->getInstructions().size()));

            int instIndex = 0;
            for (auto &inst : bb->getInstructions())
            {
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                std::set<int> defs, uses;
                livenessAnalyzer->computeDefUse(armInst, defs, uses);

                // DEBUG: 记录指令的def/use情况
                bool hasSpillDefUse = false;
                for (int def : defs) {
                    if (spilledVRegs.count(def) > 0) hasSpillDefUse = true;
                }
                for (int use : uses) {
                    if (spilledVRegs.count(use) > 0) hasSpillDefUse = true;
                }
                if (hasSpillDefUse) {
                    Utils::Debug::debug("指令" + std::to_string(instIndex) + "涉及溢出寄存器");
                }

                // 为溢出的use创建临时虚拟寄存器并插入load
                std::map<int, int> useRemap;
                for (int spilledVReg : uses)
                {
                    if (spilledVRegs.count(spilledVReg) > 0)
                    {
                        RegisterType regType = RegisterManager::getRegisterType(spilledVReg);
                        int tempVReg = RegisterManager::allocateSpillRegister(regType);
                        useRemap[spilledVReg] = tempVReg;

                        // DEBUG: 记录溢出临时虚拟寄存器的创建
                        Utils::Debug::debug("创建溢出临时虚拟寄存器(USE): " + std::to_string(spilledVReg) + " -> " + std::to_string(tempVReg));

                        // 插入load指令
                        auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                        ldrInst->addOperand(ARMOperand::createRegister(tempVReg,
                            static_cast<Target::ARM::ARMRegType>(regType)));
                        ldrInst->addOperand(ARMOperand::createSpillSlotOperand(spilledVReg));
                        newInstructions.push_back(std::move(ldrInst));
                    }
                }

                // 为溢出的def创建临时虚拟寄存器
                std::map<int, int> defRemap;
                for (int spilledVReg : defs)
                {
                    if (spilledVRegs.count(spilledVReg) > 0)
                    {
                        RegisterType regType = RegisterManager::getRegisterType(spilledVReg);
                        int tempVReg = RegisterManager::allocateSpillRegister(regType);
                        defRemap[spilledVReg] = tempVReg;

                        // DEBUG: 记录溢出临时虚拟寄存器的创建
                        Utils::Debug::debug("创建溢出临时虚拟寄存器(DEF): " + std::to_string(spilledVReg) + " -> " + std::to_string(tempVReg));
                    }
                }

                // 重写指令，替换溢出寄存器为临时虚拟寄存器
                auto newInst = rewriteInstructionWithTempVRegs(armInst, useRemap, defRemap);
                newInstructions.push_back(std::move(newInst));

                // 为溢出的def插入store指令
                for (const auto& [spilledVReg, tempVReg] : defRemap)
                {
                    RegisterType regType = RegisterManager::getRegisterType(spilledVReg);

                    auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                    strInst->addOperand(ARMOperand::createRegister(tempVReg,
                        static_cast<Target::ARM::ARMRegType>(regType)));
                    strInst->addOperand(ARMOperand::createSpillSlotOperand(spilledVReg));
                    newInstructions.push_back(std::move(strInst));
                }
                instIndex++;
            }

            Utils::Debug::debug("基本块处理完成，新指令数量: " + std::to_string(newInstructions.size()));
            bb->instructions.swap(newInstructions);
        }
    }

    std::unique_ptr<ARMInstruction> ARMRegisterAllocator::rewriteInstructionWithTempVRegs(
        ARMInstruction* originalInst,
        const std::map<int, int>& useRemap,
        const std::map<int, int>& defRemap)
    {
        auto newInst = std::make_unique<ARMInstruction>(originalInst->getType());

        for (size_t i = 0; i < originalInst->getNumOperands(); ++i)
        {
            ARMOperand op = originalInst->getOperand(i);

            if (op.isRegister())
            {
                int vreg = op.getValue();
                if (useRemap.count(vreg))
                {
                    op = ARMOperand::createRegister(useRemap.at(vreg), op.getRegType());
                }
                else if (defRemap.count(vreg))
                {
                    op = ARMOperand::createRegister(defRemap.at(vreg), op.getRegType());
                }
            }
            else if (op.isMemory())
            {
                int baseReg = op.getValue();
                if (useRemap.count(baseReg))
                {
                    op = ARMOperand::createMemory(useRemap.at(baseReg), op.getOffset());
                }
            }

            newInst->addOperand(op);
        }

        newInst->setCondition(originalInst->getCondition());
        return newInst;
    }

    void ARMRegisterAllocator::rewriteFunction(ARMFunction *func)
    {

        int totalInstructions = 0;
        int rewrittenInstructions = 0;

        // 遍历所有基本块，只替换成功分配的虚拟寄存器
        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

            for (auto &inst : bb->getInstructions())
            {
                totalInstructions++;
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                // 检查指令是否包含虚拟寄存器
                bool hasVirtualReg = false;

                for (const auto &op : armInst->getOperands())
                {
                    if (op.isRegister() && RegisterManager::isAllocatedRegister(op.getValue()))
                    {
                        hasVirtualReg = true;
                        break;
                    }
                    else if (op.isMemory() && RegisterManager::isAllocatedRegister(op.getValue()))
                    {
                        hasVirtualReg = true;
                        break;
                    }
                }

                if (hasVirtualReg)
                {
                    // 复制指令并替换成功分配的虚拟寄存器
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
                                // 溢出寄存器保持原样，不进行替换
                            }
                            else
                            {
                                if (colorMapping.count(vreg) > 0)
                                {
                                    int physReg = colorMapping[vreg];
                                    Target::ARM::ARMRegType originalType = op.getRegType();
                                    Target::ARM::ARMRegType vregType = RegisterManager::getRegisterType(vreg);

                                    // 检查类型一致性，如果不一致则使用虚拟寄存器的类型
                                    Target::ARM::ARMRegType finalType = originalType;
                                    if (originalType != vregType) {
                                        Utils::Debug::warn("寄存器类型不一致: vreg" + std::to_string(vreg) +
                                                         " 操作数类型=" + getRegTypeString(originalType) +
                                                         " 虚拟寄存器类型=" + getRegTypeString(vregType) +
                                                         "，使用虚拟寄存器类型");
                                        finalType = vregType;
                                    }

                                    op = ARMOperand::createRegister(physReg, finalType);
                                }
                                // 溢出寄存器保持原样，不进行替换
                            }
                        }
                        // 替换内存操作数中的虚拟寄存器基址
                        else if (op.isMemory() && RegisterManager::isAllocatedRegister(op.getValue()))
                        {
                            int baseReg = op.getValue();
                            if (colorMapping.count(baseReg) > 0)
                            {
                                int physReg = colorMapping[baseReg];
                                // 内存地址必须使用64位寄存器(x寄存器)
                                // 确保内存操作数使用POINTER类型
                                op = ARMOperand::createMemory(physReg, op.getOffset());
                            }
                            // 溢出寄存器保持原样，不进行替换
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

    }





} // namespace ARM
} // namespace Target
