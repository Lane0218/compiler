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
#include <iostream>
#include <climits>
#include <vector>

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

        // 初始化溢出临时寄存器
        spillTempGPRegisters = RegisterManager::getSpillTemporaryRegisters(false);
        spillTempFPRegisters = RegisterManager::getSpillTemporaryRegisters(true);

        // 初始化溢出候选选择优化相关成员
        vregUseCount.clear();
        vregDefCount.clear();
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

        // 重置溢出候选选择优化相关状态
        vregUseCount.clear();
        vregDefCount.clear();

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

        // 2.5. 收集虚拟寄存器使用统计信息（用于溢出候选选择优化）
        collectVRegUsageStatistics(func);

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
                    // 收集所有溢出的寄存器
                    std::set<int> allSpilledRegs;

                    // 添加整数溢出寄存器
                    for (int spilledVReg : spilledVRegs)
                    {
                        allSpilledRegs.insert(spilledVReg);
                    }

                    // 添加浮点溢出寄存器
                    for (int spilledVReg : spilledFPVRegs)
                    {
                        allSpilledRegs.insert(spilledVReg);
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

        // *** 新增：2. 预着色函数参数、返回值和调用参数（在收集虚拟寄存器之后） ***
        // std::cout << "[DEBUG] Starting precoloring for function: " << func->getName() << std::endl;
        // std::cout << "[DEBUG] Collected " << intVRegs.size() << " int vregs, " << fpVRegs.size() << " fp vregs" << std::endl;

        precolorFunctionArguments(func);
        precolorReturnValues(func);        // 处理函数自身返回值
        precolorCallReturnValues(func);    // 处理函数调用返回值
        precolorCallArguments(func);

        // std::cout << "[DEBUG] After precoloring: " << precoloredVRegs.size() << " vregs precolored" << std::endl;

        // 3. 构建干涉图（分别为整数和浮点寄存器）
        buildInterferenceGraph(func, livenessInfo, cfInfo);

        // 4. 让所有虚拟寄存器参与分配（包括溢出寄存器）
        // 溢出寄存器在插入load/store后活跃区间变短，可能能够成功分配
        std::set<int> intVRegsToAllocate = intVRegs;
        std::set<int> fpVRegsToAllocate = fpVRegs;

        // *** 新增：从待分配集合中排除预着色的寄存器 ***
        // std::cout << "[DEBUG] Excluding precolored vregs from allocation:" << std::endl;
        for (int precoloredVReg : precoloredVRegs) {
            // std::cout << "[DEBUG] Excluding vreg " << precoloredVReg << std::endl;
            intVRegsToAllocate.erase(precoloredVReg);
            fpVRegsToAllocate.erase(precoloredVReg);
        }
        // std::cout << "[DEBUG] After exclusion: " << intVRegsToAllocate.size() << " int vregs, "
                //   << fpVRegsToAllocate.size() << " fp vregs to allocate" << std::endl;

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

        // *** 调试信息：输出最终的颜色分配结果 ***
        // std::cout << "[DEBUG] Final color mapping for function " << func->getName() << ":" << std::endl;
        for (const auto& [vreg, physReg] : colorMapping) {
            // std::cout << "[DEBUG] vreg " << vreg << " -> physReg " << physReg << std::endl;
        }
        for (const auto& [vreg, physReg] : fpColorMapping) {
            // std::cout << "[DEBUG] fp vreg " << vreg << " -> physReg " << physReg << std::endl;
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

            // 检查是否为move指令（包括MOV和FMOV），如果是则记录下来
            if ((armInst->getType() == ARMInstrType::MOV || armInst->getType() == ARMInstrType::FMOV)
                && defs.size() == 1 && uses.size() == 1)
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

        // *** 新增：处理虚拟寄存器与物理寄存器的冲突 ***
        bool vreg1IsPhys = RegisterManager::isPhysicalRegister(vreg1);
        bool vreg2IsPhys = RegisterManager::isPhysicalRegister(vreg2);

        if (vreg1IsPhys && !vreg2IsPhys) {
            // vreg1是物理寄存器，vreg2是虚拟寄存器
            addPhysicalRegisterConflict(vreg2, vreg1);
            return;
        }

        if (!vreg1IsPhys && vreg2IsPhys) {
            // vreg1是虚拟寄存器，vreg2是物理寄存器
            addPhysicalRegisterConflict(vreg1, vreg2);
            return;
        }

        if (vreg1IsPhys && vreg2IsPhys) {
            // 两个都是物理寄存器，不需要处理
            return;
        }

        // 原有的虚拟寄存器间冲突处理逻辑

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

            // 首先检查是否可以通过move指令合并来分配颜色（支持整数和浮点寄存器）
            {
                std::set<int> usedColors = getUsedColorIndices(vreg, isFloatReg);
                const auto &currentMapping = isFloatReg ? fpColorMapping : colorMapping;
                const auto &currentAvailableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

                for (const auto &moveInst : moveInstructions)
                {
                    if (moveInst.dst == vreg && currentMapping.count(moveInst.src) > 0)
                    {
                        // 这是move指令的目标，尝试使用源寄存器的颜色
                        int srcPhysReg = currentMapping.at(moveInst.src);
                        int srcColorIndex = -1;
                        for (int i = 0; i < static_cast<int>(currentAvailableRegs.size()); ++i)
                        {
                            if (currentAvailableRegs[i] == srcPhysReg)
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
                    else if (moveInst.src == vreg && currentMapping.count(moveInst.dst) > 0)
                    {
                        // 这是move指令的源，尝试使用目标寄存器的颜色
                        int dstPhysReg = currentMapping.at(moveInst.dst);
                        int dstColorIndex = -1;
                        for (int i = 0; i < static_cast<int>(currentAvailableRegs.size()); ++i)
                        {
                            if (currentAvailableRegs[i] == dstPhysReg)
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

            // 如果move指令合并失败，使用常规分配策略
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

        // *** 修改点：智能排序溢出候选，优先尝试分配评分好的节点 ***
        if (!spillCandidates.empty()) {
            auto sortedCandidates = selectBestSpillCandidates(spillCandidates, isFloatReg);

            // 按照智能排序的结果处理溢出候选（评分低的优先溢出，评分高的优先分配）
            for (auto it = sortedCandidates.rbegin(); it != sortedCandidates.rend(); ++it) {
                int vreg = it->vreg;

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

        // *** 新增：添加与物理寄存器冲突的颜色 ***
        if (physicalRegConflicts.find(vreg) != physicalRegConflicts.end()) {
            for (int physReg : physicalRegConflicts[vreg]) {
                int colorIndex = getColorIndexForPhysicalRegister(physReg, isFloatReg);
                if (colorIndex != -1) {
                    usedColors.insert(colorIndex);
                }
            }
        }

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

        // 分类溢出寄存器
        std::set<int> spilledIntRegs, spilledFPRegs;
        for (int spilledVReg : spilledVRegs)
        {
            Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);
            if (regType == Target::ARM::ARMRegType::FLOAT)
            {
                spilledFPRegs.insert(spilledVReg);
            }
            else
            {
                spilledIntRegs.insert(spilledVReg);
            }
        }

        // 遍历所有基本块
        for (auto &bb : func->getBasicBlocks())
        {
            std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

            // 遍历基本块中的每条指令
            for (auto &inst : bb->getInstructions())
            {
                ARMInstruction *armInst = static_cast<ARMInstruction *>(inst.get());

                // 分析指令的def/use
                std::set<int> defs, uses;
                livenessAnalyzer->computeDefUse(armInst, defs, uses);

                // 检查当前指令中涉及的所有溢出寄存器
                std::vector<int> instructionSpilledUses, instructionSpilledDefs;
                for (int use : uses)
                {
                    if (spilledVRegs.count(use) > 0)
                    {
                        instructionSpilledUses.push_back(use);
                    }
                }
                for (int def : defs)
                {
                    if (spilledVRegs.count(def) > 0)
                    {
                        instructionSpilledDefs.push_back(def);
                    }
                }
                // 为溢出寄存器的使用插入LDR指令（但不包括同时被定义的寄存器）
                std::map<int, int> spilledUseToTempReg; // 记录溢出寄存器到临时寄存器的映射
                int intTempRegIndex = 0;
                int fpTempRegIndex = 0;

                for (int spilledVReg : instructionSpilledUses)
                {
                    // 如果这个寄存器在同一指令中也被定义，则不需要加载
                    {
                        Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);
                        bool isFloatReg = (regType == Target::ARM::ARMRegType::FLOAT);

                        // 选择合适的临时寄存器
                        int tempPhysReg = -1;
                        if (isFloatReg && fpTempRegIndex < spillTempFPRegisters.size())
                        {
                            tempPhysReg = spillTempFPRegisters[fpTempRegIndex];
                            fpTempRegIndex++;
                        }
                        else if (!isFloatReg && intTempRegIndex < spillTempGPRegisters.size())
                        {
                            tempPhysReg = spillTempGPRegisters[intTempRegIndex];
                            intTempRegIndex++;
                        }

                        // DEBUG: 输出临时寄存器分配信息

                        if (tempPhysReg != -1)
                        {
                            spilledUseToTempReg[spilledVReg] = tempPhysReg;

                            auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                            ldrInst->addOperand(ARMOperand::createRegister(tempPhysReg, regType));
                            ldrInst->addOperand(ARMOperand::createSpillSlotOperand(spilledVReg));

                            newInstructions.push_back(std::move(ldrInst));
                        }
                    }
                }

                // 复制原指令，但将溢出的虚拟寄存器替换为临时物理寄存器
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                std::map<int, int> spilledDefToTempReg; // 记录溢出定义寄存器到临时寄存器的映射

                // 特殊处理NEG和ADD指令：确保源寄存器和目标寄存器使用同一个临时寄存器
                bool isNegInstruction = (armInst->getType() == ARMInstrType::NEG);
                bool isAddInstruction = (armInst->getType() == ARMInstrType::ADD);
                bool needsSameRegMapping = isNegInstruction || isAddInstruction;
                std::map<int, int> sameRegInstructionTempRegMapping; // 需要相同寄存器映射的指令

                for (size_t i = 0; i < armInst->getNumOperands(); ++i)
                {
                    ARMOperand op = armInst->getOperand(i);

                    // 替换溢出的虚拟寄存器为临时物理寄存器
                    if (op.isRegister() && spilledVRegs.count(op.getValue()) > 0)
                    {
                        int spilledVReg = op.getValue();
                        Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);
                        bool isFloatReg = (regType == Target::ARM::ARMRegType::FLOAT);

                        // 对于需要相同寄存器映射的指令，确保同一个虚拟寄存器的所有操作数使用同一个临时寄存器
                        if (needsSameRegMapping && sameRegInstructionTempRegMapping.count(spilledVReg) > 0)
                        {
                            int tempPhysReg = sameRegInstructionTempRegMapping[spilledVReg];
                            op = ARMOperand::createRegister(tempPhysReg, regType);

                            // 检查这个寄存器是否同时也是定义，如果是，也要记录到spilledDefToTempReg
                            if (std::find(instructionSpilledDefs.begin(), instructionSpilledDefs.end(), spilledVReg) != instructionSpilledDefs.end())
                            {
                                spilledDefToTempReg[spilledVReg] = tempPhysReg;
                            }
                        }
                        // 检查是否为使用（已经有映射）
                        else if (spilledUseToTempReg.count(spilledVReg) > 0)
                        {
                            int tempPhysReg = spilledUseToTempReg[spilledVReg];

                            op = ARMOperand::createRegister(tempPhysReg, regType);

                            // 对于需要相同寄存器映射的指令，记录这个映射
                            if (needsSameRegMapping)
                            {
                                sameRegInstructionTempRegMapping[spilledVReg] = tempPhysReg;
                            }

                            // 检查这个寄存器是否同时也是定义，如果是，也要记录到spilledDefToTempReg
                            if (std::find(instructionSpilledDefs.begin(), instructionSpilledDefs.end(), spilledVReg) != instructionSpilledDefs.end())
                            {
                                spilledDefToTempReg[spilledVReg] = tempPhysReg;
                            }
                        }
                        // 检查是否为定义
                        else if (std::find(instructionSpilledDefs.begin(), instructionSpilledDefs.end(), spilledVReg) != instructionSpilledDefs.end())
                        {
                            // 为定义分配临时寄存器
                            int tempPhysReg = -1;
                            if (isFloatReg && fpTempRegIndex < spillTempFPRegisters.size())
                            {
                                tempPhysReg = spillTempFPRegisters[fpTempRegIndex];
                                fpTempRegIndex++;
                            }
                            else if (!isFloatReg && intTempRegIndex < spillTempGPRegisters.size())
                            {
                                tempPhysReg = spillTempGPRegisters[intTempRegIndex];
                                intTempRegIndex++;
                            }

                            if (tempPhysReg != -1)
                            {
                                spilledDefToTempReg[spilledVReg] = tempPhysReg;

                                op = ARMOperand::createRegister(tempPhysReg, regType);

                                // 对于需要相同寄存器映射的指令，记录这个映射
                                if (needsSameRegMapping)
                                {
                                    sameRegInstructionTempRegMapping[spilledVReg] = tempPhysReg;
                                }
                            }
                        }
                    }
                    // 处理内存操作数中的基址寄存器
                    else if (op.isMemory() && spilledVRegs.count(op.getValue()) > 0)
                    {
                        int spilledVReg = op.getValue();
                        if (spilledUseToTempReg.count(spilledVReg) > 0)
                        {
                            int tempPhysReg = spilledUseToTempReg[spilledVReg];
                            op = ARMOperand::createMemory(tempPhysReg, op.getOffset());
                        }
                    }

                    newInst->addOperand(op);
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));

                // 为溢出寄存器的定义插入STR指令
                for (int spilledVReg : instructionSpilledDefs)
                {
                    if (spilledDefToTempReg.count(spilledVReg) > 0)
                    {
                        int tempPhysReg = spilledDefToTempReg[spilledVReg];
                        Target::ARM::ARMRegType regType = RegisterManager::getRegisterType(spilledVReg);

                        auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                        strInst->addOperand(ARMOperand::createRegister(tempPhysReg, regType));
                        strInst->addOperand(ARMOperand::createSpillSlotOperand(spilledVReg));

                        newInstructions.push_back(std::move(strInst));
                    }
                }
            }

            // 替换基本块中的指令
            bb->instructions.swap(newInstructions);
        }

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
                    // *** 调试信息：显示正在处理的指令 ***
                    // std::cout << "[DEBUG] Processing instruction with virtual registers: "
                            //   << static_cast<int>(armInst->getType()) << std::endl;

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

                                    // *** 调试信息 ***
                                    // std::cout << "[DEBUG] Replacing vreg " << vreg << " with physReg " << physReg << std::endl;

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

                    // *** 新增：优化无效的MOV指令 ***
                    // bool shouldSkipInstruction = false;
                    // if (newInst->getType() == ARMInstrType::MOV && newInst->getNumOperands() >= 2) {
                    //     const auto& dst = newInst->getOperand(0);
                    //     const auto& src = newInst->getOperand(1);

                    //     if (dst.isRegister() && src.isRegister() &&
                    //         dst.getValue() == src.getValue() && dst.getRegType() == src.getRegType()) {
                    //         // std::cout << "[DEBUG] Skipping redundant MOV instruction: "
                    //                   << dst.getValue() << " -> " << src.getValue() << std::endl;
                    //         shouldSkipInstruction = true;
                    //     }
                    // }

                    // if (!shouldSkipInstruction) {
                    //     newInstructions.push_back(std::move(newInst));
                    //     rewrittenInstructions++;
                    // }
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





    // ===== 预着色机制实现 =====

    void ARMRegisterAllocator::precolorFunctionArguments(ARMFunction* func) {
        // std::cout << "[DEBUG] precolorFunctionArguments called for function: " << func->getName() << std::endl;

        precoloredVRegs.clear();
        argumentVRegMapping.clear();

        // 获取MIR函数信息
        const MIR::MachineFunction* mirFunc = func->getMIRFunction();
        if (!mirFunc) {
            // std::cout << "[DEBUG] No MIR function found, skipping argument precoloring" << std::endl;
            return;  // 没有MIR函数信息，跳过预着色
        }

        // 获取精确的参数信息
        const auto& parameterVRegs = mirFunc->getParameterVRegs();     // 有序的寄存器参数虚拟寄存器列表
        const auto& parameterTypes = mirFunc->getParameterTypes();     // 有序的参数类型列表

        // std::cout << "[DEBUG] Found " << parameterVRegs.size() << " parameter vregs" << std::endl;
        // std::cout << "[DEBUG] Found " << parameterTypes.size() << " parameter types" << std::endl;

        // 按参数顺序进行精确预着色
        int intArgIndex = 0;
        int floatArgIndex = 0;
        size_t paramVRegIndex = 0;  // parameterVRegs的索引

        for (size_t i = 0; i < parameterTypes.size(); i++) {
            RegisterType paramType = parameterTypes[i];

            // 判断当前参数是否使用寄存器传递
            bool useRegister = false;
            if (paramType == RegisterType::FLOAT) {
                useRegister = (floatArgIndex < 8);
            } else {
                useRegister = (intArgIndex < 8);
            }

            if (useRegister) {
                // 寄存器参数：从parameterVRegs中获取对应的虚拟寄存器
                if (paramVRegIndex < parameterVRegs.size()) {
                    int vreg = parameterVRegs[paramVRegIndex];
                    paramVRegIndex++;

                    // 根据参数类型进行预着色
                    if (paramType == RegisterType::FLOAT) {
                        int physReg = RegisterManager::getPhysicalRegister(floatArgIndex, true);
                        fpColorMapping[vreg] = physReg;
                        precoloredVRegs.insert(vreg);
                        argumentVRegMapping[vreg] = physReg;
                        floatArgIndex++;
                    } else {
                        int physReg = RegisterManager::getPhysicalRegister(intArgIndex, false);
                        colorMapping[vreg] = physReg;
                        precoloredVRegs.insert(vreg);
                        argumentVRegMapping[vreg] = physReg;
                        intArgIndex++;
                    }
                }
            }
            // 栈参数：不处理，直接跳过
        }
    }

    void ARMRegisterAllocator::addPhysicalRegisterConflict(int vreg, int physReg) {
        if (physicalRegConflicts.find(vreg) == physicalRegConflicts.end()) {
            physicalRegConflicts[vreg] = std::set<int>();
        }
        physicalRegConflicts[vreg].insert(physReg);
    }

    int ARMRegisterAllocator::getColorIndexForPhysicalRegister(int physReg, bool isFloatReg) const {
        const auto& availableRegs = isFloatReg ? availableFPRegisters : availableGPRegisters;

        for (int i = 0; i < static_cast<int>(availableRegs.size()); ++i) {
            if (availableRegs[i] == physReg) {
                return i;
            }
        }
        return -1;  // 物理寄存器不在可分配列表中
    }

    void ARMRegisterAllocator::precolorReturnValues(ARMFunction* func) {
        // std::cout << "[DEBUG] precolorReturnValues called for function: " << func->getName() << std::endl;

        // 获取MIR函数信息
        const MIR::MachineFunction* mirFunc = func->getMIRFunction();
        if (!mirFunc) {
            // std::cout << "[DEBUG] No MIR function found, skipping return value precoloring" << std::endl;
            return;  // 没有MIR函数信息，跳过预着色
        }

        // 获取返回值虚拟寄存器列表
        const auto& returnValueVRegs = mirFunc->getReturnValueVRegs();
        // std::cout << "[DEBUG] Found " << returnValueVRegs.size() << " return value vregs" << std::endl;

        // 获取函数返回类型
        RegisterType returnType = mirFunc->getReturnType();
        // std::cout << "[DEBUG] Function return type: " << (returnType == RegisterType::FLOAT ? "FLOAT" :
                    //  returnType == RegisterType::INTEGER ? "INTEGER" : "POINTER") << std::endl;

        for (int vreg : returnValueVRegs) {
            // std::cout << "[DEBUG] Precoloring return value vreg " << vreg;

            // 根据函数返回类型预着色到对应的返回值寄存器
            if (returnType == RegisterType::FLOAT) {
                int physReg = RegisterManager::getReturnRegister(true);  // V0
                fpColorMapping[vreg] = physReg;
                precoloredVRegs.insert(vreg);
                // std::cout << " to V0 (physReg " << physReg << ")" << std::endl;
            } else {
                int physReg = RegisterManager::getReturnRegister(false); // X0
                colorMapping[vreg] = physReg;
                precoloredVRegs.insert(vreg);
                // std::cout << " to X0 (physReg " << physReg << ")" << std::endl;
            }
        }

        // std::cout << "[DEBUG] Total precolored vregs: " << precoloredVRegs.size() << std::endl;
    }

    void ARMRegisterAllocator::precolorCallReturnValues(ARMFunction* func) {
        // std::cout << "[DEBUG] precolorCallReturnValues called for function: " << func->getName() << std::endl;

        // 获取MIR函数信息
        const MIR::MachineFunction* mirFunc = func->getMIRFunction();
        if (!mirFunc) {
            // std::cout << "[DEBUG] No MIR function found, skipping call return value precoloring" << std::endl;
            return;  // 没有MIR函数信息，跳过预着色
        }

        // 获取函数调用返回值虚拟寄存器列表
        const auto& callReturnValueVRegs = mirFunc->getCallReturnValueVRegs();
        // std::cout << "[DEBUG] Found " << callReturnValueVRegs.size() << " call return value vregs" << std::endl;

        for (const auto& [vreg, regType] : callReturnValueVRegs) {
            // std::cout << "[DEBUG] Precoloring call return value vreg " << vreg;

            // 根据记录的返回类型预着色到对应的返回值寄存器
            if (regType == MIR::VRegType::FLOAT) {
                int physReg = RegisterManager::getReturnRegister(true);  // V0
                fpColorMapping[vreg] = physReg;
                precoloredVRegs.insert(vreg);
                // std::cout << " to V0 (physReg " << physReg << ")" << std::endl;
            } else {
                int physReg = RegisterManager::getReturnRegister(false); // X0
                colorMapping[vreg] = physReg;
                precoloredVRegs.insert(vreg);
                // std::cout << " to X0 (physReg " << physReg << ")" << std::endl;
            }
        }

        // std::cout << "[DEBUG] Total call return value precolored vregs: " << callReturnValueVRegs.size() << std::endl;
    }

    void ARMRegisterAllocator::precolorCallArguments(ARMFunction* func) {
        // std::cout << "[DEBUG] precolorCallArguments called for function: " << func->getName() << std::endl;

        // 获取MIR函数信息
        const MIR::MachineFunction* mirFunc = func->getMIRFunction();
        if (!mirFunc) {
            // std::cout << "[DEBUG] No MIR function found, skipping call argument precoloring" << std::endl;
            return;  // 没有MIR函数信息，跳过预着色
        }

        // 获取函数调用列表（按函数调用分组）
        const auto& functionCalls = mirFunc->getFunctionCalls();
        // std::cout << "[DEBUG] Found " << functionCalls.size() << " function calls" << std::endl;

        // 为每个函数调用分别处理参数预着色
        for (size_t callIndex = 0; callIndex < functionCalls.size(); callIndex++) {
            const auto& call = functionCalls[callIndex];
            // std::cout << "[DEBUG] Processing call " << callIndex << " with " << call.argumentVRegs.size() << " arguments" << std::endl;

            // 每个函数调用都从X0/V0开始
            int intArgIndex = 0;
            int floatArgIndex = 0;

            for (int vreg : call.argumentVRegs) {
                // 获取虚拟寄存器类型
                RegisterType vregType = RegisterManager::getRegisterType(vreg);

                // std::cout << "[DEBUG] Precoloring call " << callIndex << " argument vreg " << vreg;

                if (vregType == RegisterType::FLOAT) {
                    if (floatArgIndex < 8) {  // V0-V7
                        int physReg = RegisterManager::getPhysicalRegister(floatArgIndex, true);
                        fpColorMapping[vreg] = physReg;
                        precoloredVRegs.insert(vreg);
                        // std::cout << " to V" << floatArgIndex << " (physReg " << physReg << ")" << std::endl;
                        floatArgIndex++;
                    } else {
                        // std::cout << " - too many float arguments, skipping precoloring" << std::endl;
                    }
                } else {
                    if (intArgIndex < 8) {  // X0-X7
                        int physReg = RegisterManager::getPhysicalRegister(intArgIndex, false);
                        colorMapping[vreg] = physReg;
                        precoloredVRegs.insert(vreg);
                        // std::cout << " to X" << intArgIndex << " (physReg " << physReg << ")" << std::endl;
                        intArgIndex++;
                    } else {
                        // std::cout << " - too many int arguments, skipping precoloring" << std::endl;
                    }
                }
            }
        }

        // std::cout << "[DEBUG] Call arguments precolored for " << functionCalls.size() << " function calls" << std::endl;
    }

    // ===== 溢出候选选择优化相关方法实现 =====

    void ARMRegisterAllocator::collectVRegUsageStatistics(ARMFunction* func)
    {
        vregUseCount.clear();
        vregDefCount.clear();

        // 遍历所有基本块和指令
        for (auto& bb : func->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

                std::set<int> defs, uses;
                livenessAnalyzer->computeDefUse(armInst, defs, uses);

                // 统计使用次数
                for (int vreg : uses) {
                    if (RegisterManager::isAllocatedRegister(vreg)) {
                        vregUseCount[vreg]++;
                    }
                }

                // 统计定义次数
                for (int vreg : defs) {
                    if (RegisterManager::isAllocatedRegister(vreg)) {
                        vregDefCount[vreg]++;
                    }
                }
            }
        }
    }

    double ARMRegisterAllocator::calculateUseFrequency(int vreg) const
    {
        int uses = vregUseCount.count(vreg) ? vregUseCount.at(vreg) : 0;
        int defs = vregDefCount.count(vreg) ? vregDefCount.at(vreg) : 0;
        return static_cast<double>(uses + defs);
    }

    int ARMRegisterAllocator::calculateLifetimeLength(int vreg, ARMFunction* func) const
    {
        int firstUse = INT_MAX;
        int lastUse = -1;
        int instructionIndex = 0;

        // 遍历所有指令，找到第一次和最后一次使用
        for (auto& bb : func->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

                std::set<int> defs, uses;
                livenessAnalyzer->computeDefUse(armInst, defs, uses);

                if (uses.count(vreg) > 0 || defs.count(vreg) > 0) {
                    firstUse = std::min(firstUse, instructionIndex);
                    lastUse = std::max(lastUse, instructionIndex);
                }

                instructionIndex++;
            }
        }

        return (lastUse >= firstUse) ? (lastUse - firstUse + 1) : 1;
    }

    double ARMRegisterAllocator::calculateSpillCost(int vreg) const
    {
        double useFreq = calculateUseFrequency(vreg);

        // 基础溢出成本：每次使用需要load，每次定义需要store
        int uses = vregUseCount.count(vreg) ? vregUseCount.at(vreg) : 0;
        int defs = vregDefCount.count(vreg) ? vregDefCount.at(vreg) : 0;

        // 假设load和store的成本都是1个周期
        return static_cast<double>(uses + defs);
    }

    std::vector<ARMRegisterAllocator::SpillCandidate>
    ARMRegisterAllocator::selectBestSpillCandidates(const std::set<int>& remaining, bool isFloatReg) const
    {
        std::vector<SpillCandidate> candidates;

        for (int vreg : remaining) {
            SpillCandidate candidate;
            candidate.vreg = vreg;
            candidate.useFrequency = calculateUseFrequency(vreg);
            candidate.lifetimeLength = calculateLifetimeLength(vreg, currentFunc);
            candidate.spillCost = calculateSpillCost(vreg);
            // 在select阶段，计算与所有候选的干涉度数
            candidate.interfereDegree = calculateDegree(vreg, remaining, isFloatReg);

            candidates.push_back(candidate);
        }

        // 按评分排序，评分低的优先溢出
        std::sort(candidates.begin(), candidates.end(),
                  [](const SpillCandidate& a, const SpillCandidate& b) {
                      return a.calculateScore() < b.calculateScore();
                  });

        return candidates;
    }

} // namespace ARM
} // namespace Target
