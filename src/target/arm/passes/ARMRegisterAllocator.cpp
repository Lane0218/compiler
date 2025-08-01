/**
 * @file ARMRegisterAllocator.cpp
 * @brief 重构后的ARM寄存器分配器实现
 */

#include "passes/ARMRegisterAllocator.h"
#include "ARM.h"
#include "Debug.h"
#include "VirtualRegister.h"
#include <algorithm>
#include <chrono>
#include <memory>

namespace Target {
namespace ARM {

ARMRegisterAllocator::ARMRegisterAllocator()
    : spillSlotOffset(0), totalVirtualRegs(0), totalFPVirtualRegs(0),
      successfullyAllocated(0), successfullyAllocatedFP(0), spilledRegs(0), spilledFPRegs(0) {
    
    // 初始化分析器
    cfAnalyzer = std::make_unique<Analysis::ARMControlFlowAnalysis>();
    livenessAnalyzer = std::make_unique<Analysis::ARMLivenessAnalysis>();
    
    // 初始化可用寄存器
    initializeAvailableRegisters();
}

bool ARMRegisterAllocator::runOnFunction(ARMFunction* func) {
    if (!func) {
        Utils::Debug::error("ARMRegisterAllocator: 空函数指针");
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
    vregTypeMap.clear();
    spillSlotOffset = 0;
    totalVirtualRegs = 0;
    totalFPVirtualRegs = 0;
    successfullyAllocated = 0;
    successfullyAllocatedFP = 0;
    spilledRegs = 0;
    spilledFPRegs = 0;
    
    // 1. 控制流分析
    auto cfInfo = performControlFlowAnalysis(func);
    if (!cfInfo) {
        Utils::Debug::error("控制流分析失败");
        return false;
    }
    
    // 2. 活跃性分析
    auto livenessInfo = performLivenessAnalysis(func, *cfInfo);
    if (!livenessInfo) {
        Utils::Debug::error("活跃性分析失败");
        return false;
    }
    
    // 3. 寄存器分配（支持溢出处理）
    int maxAttempts = 100; // 增加最大尝试次数，支持更多溢出（处理极端复杂函数）
    int attempt = 1;
    bool success = false;

    // 添加计时机制：如果图着色算法运行超过10秒，则切换到fallback分配
    const int timeoutSeconds = 10;
    auto startTime = std::chrono::steady_clock::now();
    bool timedOut = false;

    while (attempt <= maxAttempts && !success && !timedOut) {
        // 检查是否超时
        auto currentTime = std::chrono::steady_clock::now();
        auto elapsedSeconds = std::chrono::duration_cast<std::chrono::seconds>(currentTime - startTime).count();
        if (elapsedSeconds >= timeoutSeconds) {
            Utils::Debug::warn("寄存器分配超时（" + std::to_string(elapsedSeconds) + "秒），切换到fallback分配");
            timedOut = true;
            break;
        }

        Utils::Debug::debug("寄存器分配尝试 " + std::to_string(attempt) + "（已用时 " + std::to_string(elapsedSeconds) + "秒）");
        Utils::Debug::debug("寄存器分配尝试 " + std::to_string(attempt));

        success = performRegisterAllocation(func, *livenessInfo, *cfInfo);

        if (!success) {
            // 分配失败，处理溢出
            if (!spilledVRegs.empty() || !spilledFPVRegs.empty()) {
                // 处理所有溢出的整数寄存器
                for (int spilledVReg : spilledVRegs) {
                    Utils::Debug::debug("寄存器分配失败：溢出整数虚拟寄存器 " + VRegPrinter::formatVReg(spilledVReg));
                    handleSpill(func, spilledVReg);
                }

                // 处理所有溢出的浮点寄存器
                for (int spilledVReg : spilledFPVRegs) {
                    Utils::Debug::debug("寄存器分配失败：溢出浮点虚拟寄存器 " + VRegPrinter::formatVReg(spilledVReg));
                    handleSpill(func, spilledVReg);
                }

                // 清空溢出集合，因为已经处理完毕
                spilledVRegs.clear();
                spilledFPVRegs.clear();

                // 重新分析活跃性信息（因为插入了新指令）
                Analysis::ARMLivenessAnalysis livenessAnalysis;
                livenessInfo = livenessAnalysis.analyze(func, *cfInfo);

                // 重新分析控制流信息
                Analysis::ARMControlFlowAnalysis cfAnalysis;
                cfInfo = cfAnalysis.analyze(func);

                // 准备下一轮分配
                attempt++;
            } else {
                Utils::Debug::error("寄存器分配失败但没有溢出候选");
                success = false;
                break; // 跳出循环，进入fallback处理
            }
        }
    }

    if (!success || timedOut) {
        if (timedOut) {
            Utils::Debug::error("寄存器分配超时（" + std::to_string(timeoutSeconds) + "秒），分配失败");
        } else {
            Utils::Debug::error("寄存器分配达到最大尝试次数 " + std::to_string(maxAttempts) + "，分配失败");
        }
        Utils::Debug::info("启用fallback寄存器分配策略");

        // 启用fallback策略：简单地为所有未分配的虚拟寄存器分配物理寄存器
        if (!performFallbackAllocation(func)) {
            Utils::Debug::error("Fallback寄存器分配也失败了");
            return false;
        }
        Utils::Debug::info("Fallback寄存器分配成功");
    }

    // 分配成功
    rewriteFunction(func);

    // 收集使用的callee-saved寄存器信息
    collectUsedCalleeSavedRegisters(func);

    // 收集使用的caller-saved寄存器信息
    collectUsedCallerSavedRegisters(func);

    Utils::Debug::debug("函数 " + func->getName() + " 寄存器分配成功");
    Utils::Debug::debug("统计: 总整数虚拟寄存器=" + std::to_string(totalVirtualRegs) +
                      ", 成功分配=" + std::to_string(successfullyAllocated) +
                      ", 溢出=" + std::to_string(spilledRegs) +
                      "; 总浮点虚拟寄存器=" + std::to_string(totalFPVirtualRegs) +
                      ", 成功分配=" + std::to_string(successfullyAllocatedFP) +
                      ", 溢出=" + std::to_string(spilledFPRegs));
    return true;
}

std::unique_ptr<Analysis::ARMControlFlowInfo> ARMRegisterAllocator::performControlFlowAnalysis(ARMFunction* func) {
    Utils::Debug::debug("执行控制流分析");
    return cfAnalyzer->analyze(func);
}

std::unique_ptr<Analysis::ARMLivenessInfo> ARMRegisterAllocator::performLivenessAnalysis(
    ARMFunction* func, const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("执行活跃性分析");
    return livenessAnalyzer->analyze(func, cfInfo);
}

bool ARMRegisterAllocator::performRegisterAllocation(ARMFunction* func,
                                                    const Analysis::ARMLivenessInfo& livenessInfo,
                                                    const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("执行寄存器分配");

    // 1. 收集虚拟寄存器并建立类型映射
    std::set<int> intVRegs, fpVRegs;
    collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);

    // 2. 构建干涉图（分别为整数和浮点寄存器）
    buildInterferenceGraph(func, livenessInfo, cfInfo);

    // 3. 排除已经溢出的寄存器
    std::set<int> intVRegsToAllocate, fpVRegsToAllocate;

    for (int vreg : intVRegs) {
        if (currentFunc->spilledRegs.count(vreg) == 0) {
            intVRegsToAllocate.insert(vreg);
        }
    }

    for (int vreg : fpVRegs) {
        if (currentFunc->spilledRegs.count(vreg) == 0) {
            fpVRegsToAllocate.insert(vreg);
        }
    }

    totalVirtualRegs = intVRegs.size();
    totalFPVirtualRegs = fpVRegs.size();

    Utils::Debug::debug("总整数虚拟寄存器: " + std::to_string(intVRegs.size()) +
                       ", 需要分配: " + std::to_string(intVRegsToAllocate.size()) +
                       ", 总浮点虚拟寄存器: " + std::to_string(fpVRegs.size()) +
                       ", 需要分配: " + std::to_string(fpVRegsToAllocate.size()) +
                       ", 已溢出: " + std::to_string(currentFunc->spilledRegs.size()));

    // 4. 分别进行图着色
    bool intSuccess = true;
    bool fpSuccess = true;

    if (!intVRegsToAllocate.empty()) {
        intSuccess = colorGraph(intVRegsToAllocate);
        successfullyAllocated = colorMapping.size();
    }

    if (!fpVRegsToAllocate.empty()) {
        fpSuccess = colorFPGraph(fpVRegsToAllocate);
        successfullyAllocatedFP = fpColorMapping.size();
    }

    return intSuccess && fpSuccess;
}

std::set<int> ARMRegisterAllocator::collectAllVirtualRegisters(ARMFunction* func) {
    std::set<int> allVirtualRegs;

    Utils::Debug::debug("收集所有虚拟寄存器（包括临时寄存器）");

    // 遍历所有基本块和指令，收集虚拟寄存器
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查所有操作数
            for (const auto& operand : armInst->getOperands()) {
                if (operand.isVirtualRegister()) {
                    int vreg = operand.getValue();
                    if (vreg >= 100) { // 只处理虚拟寄存器
                        allVirtualRegs.insert(vreg);
                    }
                } else if (operand.isMemory()) {
                    int baseReg = operand.getValue();
                    if (baseReg >= 100) { // 虚拟寄存器作为基址寄存器
                        allVirtualRegs.insert(baseReg);
                    }
                }
            }
        }
    }

    Utils::Debug::debug("收集到 " + std::to_string(allVirtualRegs.size()) + " 个虚拟寄存器");

    // 调试：打印所有收集到的虚拟寄存器
    if (Utils::Debug::shouldPrint(Utils::DebugLevel::VERBOSE)) {
        std::string regList = "";
        for (int vreg : allVirtualRegs) {
            regList += "vreg" + std::to_string(vreg) + " ";
        }
        Utils::Debug::verbose("收集到的虚拟寄存器: " + regList);
    }

    return allVirtualRegs;
}

void ARMRegisterAllocator::collectVirtualRegistersWithTypes(ARMFunction* func,
                                                          std::set<int>& intVRegs,
                                                          std::set<int>& fpVRegs) {
    Utils::Debug::debug("收集所有虚拟寄存器并建立类型映射");

    intVRegs.clear();
    fpVRegs.clear();
    vregTypeMap.clear();

    // 遍历所有基本块和指令，收集虚拟寄存器并获取类型信息
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查所有操作数
            for (const auto& operand : armInst->getOperands()) {
                if (operand.isVirtualRegister()) {
                    int vreg = operand.getValue();
                    if (vreg >= 100) { // 只处理虚拟寄存器
                        // 从ARM指令的MIR源获取类型信息
                        MIR::VRegType regType = MIR::VRegType::Integer; // 默认为整数类型

                        // 通过指令类型推断寄存器类型
                        if (isFPInstruction(armInst->getType())) {
                            // 对于浮点指令，所有寄存器操作数都应该是浮点类型
                            // 但是FMOV指令是特殊情况，需要根据操作数的实际类型来判断
                            if (armInst->getType() == ::ARM::Opcode::FMOV) {
                                // FMOV指令：根据操作数的ARM寄存器类型来判断
                                if (operand.getRegType() == ARMRegType::FLOAT) {
                                    regType = MIR::VRegType::Float;
                                } else {
                                    regType = MIR::VRegType::Integer;
                                }
                            } else {
                                regType = MIR::VRegType::Float;
                            }
                        } else if (armInst->getType() == ::ARM::Opcode::ADRP ||
                                  (armInst->getType() == ::ARM::Opcode::ADD &&
                                   armInst->getNumOperands() > 2 &&
                                   armInst->getOperand(2).isLo12Symbol())) {
                            // ADRP指令和ADD指令（用于地址计算）的寄存器必须是64位地址寄存器
                            regType = MIR::VRegType::Integer; // 在整数寄存器集合中分配，但重写时使用ADDR类型
                        } else {
                            // 对于非浮点指令，检查操作数的ARM寄存器类型
                            if (operand.getRegType() == ARMRegType::FLOAT) {
                                regType = MIR::VRegType::Float;
                            } else if (operand.getRegType() == ARMRegType::ADDR) {
                                // 地址寄存器类型保持为整数类型，但需要在重写时使用64位寄存器
                                regType = MIR::VRegType::Integer;
                            } else {
                                // ARMRegType::INT - 32位整数寄存器
                                regType = MIR::VRegType::Integer;
                            }
                        }

                        // 如果虚拟寄存器已经有类型映射，检查是否一致
                        auto existingTypeIt = vregTypeMap.find(vreg);
                        if (existingTypeIt != vregTypeMap.end()) {
                            // 如果已存在的类型是浮点，保持浮点类型
                            if (existingTypeIt->second == MIR::VRegType::Float) {
                                regType = MIR::VRegType::Float;
                            }
                            // 如果新推断的类型是浮点，更新为浮点类型
                            else if (regType == MIR::VRegType::Float) {
                                // 从整数集合中移除，添加到浮点集合
                                intVRegs.erase(vreg);
                                fpVRegs.insert(vreg);
                            }
                        }

                        vregTypeMap[vreg] = regType;

                        if (regType == MIR::VRegType::Integer) {
                            intVRegs.insert(vreg);
                        } else if (regType == MIR::VRegType::Float) {
                            fpVRegs.insert(vreg);
                        }
                    }
                } else if (operand.isMemory()) {
                    int baseReg = operand.getValue();
                    if (baseReg >= 100) { // 虚拟寄存器作为基址寄存器
                        // 基址寄存器通常是整数类型
                        vregTypeMap[baseReg] = MIR::VRegType::Integer;
                        intVRegs.insert(baseReg);
                    }
                }
            }
        }
    }

    Utils::Debug::debug("收集到 " + std::to_string(intVRegs.size()) + " 个整数虚拟寄存器和 " +
                       std::to_string(fpVRegs.size()) + " 个浮点虚拟寄存器");
}

MIR::VRegType ARMRegisterAllocator::getVRegType(int vreg) const {
    auto it = vregTypeMap.find(vreg);
    if (it != vregTypeMap.end()) {
        return it->second;
    }
    return MIR::VRegType::Integer; // 默认为整数类型
}

bool ARMRegisterAllocator::isFPInstruction(ARMInstrType instrType) const {
    // 判断指令是否为浮点指令
    // 注意：类型转换指令(FCVT, FCVTZS)需要特殊处理，不应该简单标记为浮点指令
    switch (instrType) {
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

bool ARMRegisterAllocator::isTypeConversionInstruction(ARMInstrType instrType) const {
    // 判断指令是否为类型转换指令，这些指令需要特殊的寄存器分配处理
    switch (instrType) {
        case ::ARM::Opcode::SCVTF:   // 有符号整数到浮点转换
        case ::ARM::Opcode::FCVTZS:  // 浮点到整数转换
            return true;
        default:
            return false;
    }
}

void ARMRegisterAllocator::buildInterferenceGraph(ARMFunction* func,
                                                 const Analysis::ARMLivenessInfo& livenessInfo,
                                                 const Analysis::ARMControlFlowInfo& cfInfo) {
    Utils::Debug::debug("构建干涉图");

    interferenceGraph.clear();
    moveInstructions.clear(); // 清空move指令列表
    fpInterferenceGraph.clear();

    // 1. 基于活跃性分析添加标准干涉边
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = livenessInfo.getBlockInfo(block);
        addStandardInterferences(block, blockInfo);
    }

    // 2. 添加临时寄存器的干涉边
    //addTemporaryRegisterInterferences(func, livenessInfo);

    // 3. 添加循环相关的干涉边
    //addLoopInterferences(cfInfo, livenessInfo);

    // 4. 添加函数参数的特殊干涉边
    addFunctionParameterInterferences(func, livenessInfo);

    // 统计干涉图信息
    int totalEdges = 0;
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        totalEdges += neighbors.size();
    }
    totalEdges /= 2; // 每条边被计算了两次

    int totalFPEdges = 0;
    for (const auto& [vreg, neighbors] : fpInterferenceGraph) {
        totalFPEdges += neighbors.size();
    }
    totalFPEdges /= 2; // 每条边被计算了两次

    Utils::Debug::debug("干涉图构建完成: 整数寄存器 " + std::to_string(interferenceGraph.size()) +
                      " 个节点, " + std::to_string(totalEdges) + " 条边; 浮点寄存器 " +
                      std::to_string(fpInterferenceGraph.size()) + " 个节点, " +
                      std::to_string(totalFPEdges) + " 条边");

    // 调试：打印干涉图的详细信息
    Utils::Debug::verbose("=== 整数寄存器干涉图详细信息 ===");
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        if (!neighbors.empty()) {
            std::string neighborsStr = "";
            for (int neighbor : neighbors) {
                neighborsStr += "vreg" + std::to_string(neighbor) + " ";
            }
            Utils::Debug::verbose("vreg" + std::to_string(vreg) + " -> [" + neighborsStr + "]");
        }
    }

    Utils::Debug::verbose("=== 浮点寄存器干涉图详细信息 ===");
    for (const auto& [vreg, neighbors] : fpInterferenceGraph) {
        if (!neighbors.empty()) {
            std::string neighborsStr = "";
            for (int neighbor : neighbors) {
                neighborsStr += "vreg" + std::to_string(neighbor) + " ";
            }
            Utils::Debug::verbose("FP vreg" + std::to_string(vreg) + " -> [" + neighborsStr + "]");
        }
    }
}

void ARMRegisterAllocator::addStandardInterferences(ARMBasicBlock* block,
                                                   const Analysis::BlockLivenessInfo& blockInfo) {
    // 在基本块出口处同时活跃的变量之间添加干涉边
    const auto& liveOut = blockInfo.liveOut;

    for (auto it1 = liveOut.begin(); it1 != liveOut.end(); ++it1) {
        for (auto it2 = std::next(it1); it2 != liveOut.end(); ++it2) {
            addInterference(*it1, *it2);
        }
    }

    // 增强的指令级干涉边构建：计算每条指令的精确活跃性
    const auto& instructions = block->getInstructions();
    int numInstructions = instructions.size();

    if (numInstructions == 0) return;

    // 使用活跃性分析器的统一接口计算指令级活跃性
    std::vector<std::set<int>> instructionLiveIn(numInstructions);
    std::vector<std::set<int>> instructionLiveOut(numInstructions);

    Utils::Debug::verbose("计算指令级活跃性信息，基本块: " + block->getName());

    // 调用活跃性分析器的统一方法
    livenessAnalyzer->computeInstructionLevelLiveness(block, blockInfo, instructionLiveIn, instructionLiveOut);

    // 为每条指令添加干涉边
    for (int i = 0; i < numInstructions; ++i) {
        ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

        std::set<int> defs, uses;
        livenessAnalyzer->computeDefUse(armInst, defs, uses);

        // 检查是否为move指令，如果是则记录下来
        if (armInst->getType() == ARMInstrType::MOV && defs.size() == 1 && uses.size() == 1) {
            int dst = *defs.begin();
            int src = *uses.begin();
            if (dst >= 100 && src >= 100) { // 都是虚拟寄存器
                moveInstructions.push_back({src, dst, armInst});
                Utils::Debug::verbose("记录move指令: vreg" + std::to_string(src) +
                                    " -> vreg" + std::to_string(dst));
            }
        }

        // 处理函数调用指令的预着色约束
        if (armInst->getType() == ARMInstrType::BL) {
            // 标记跨函数调用存活的虚拟寄存器
            markCrossCallLiveRegisters(armInst, instructionLiveOut[i]);

            // 添加预着色约束：caller-saved寄存器与活跃虚拟寄存器的干扰
            addCallerSavedInterferences(instructionLiveOut[i]);
        }

        // 1. 为指令执行前同时活跃的变量添加干涉边
        const auto& liveIn = instructionLiveIn[i];
        for (auto it1 = liveIn.begin(); it1 != liveIn.end(); ++it1) {
            for (auto it2 = std::next(it1); it2 != liveIn.end(); ++it2) {
                if (*it1 >= 100 && *it2 >= 100) {
                    addInterference(*it1, *it2);
                }
            }
        }

        // 2. 为指令执行后同时活跃的变量添加干涉边
        const auto& liveOut = instructionLiveOut[i];
        for (auto it1 = liveOut.begin(); it1 != liveOut.end(); ++it1) {
            for (auto it2 = std::next(it1); it2 != liveOut.end(); ++it2) {
                if (*it1 >= 100 && *it2 >= 100) {
                    addInterference(*it1, *it2);
                }
            }
        }

        // 3. 为每个被定义的变量添加干涉边（保留原有逻辑）
        for (int def : defs) {
            if (def >= 100) {
                // def与指令执行前活跃的变量冲突（除了它自己）
                for (int liveVar : instructionLiveIn[i]) {
                    if (liveVar != def) {
                        addInterference(def, liveVar);
                    }
                }

                // def与指令执行后活跃的变量冲突（除了它自己）
                for (int liveVar : instructionLiveOut[i]) {
                    if (liveVar != def) {
                        addInterference(def, liveVar);
                    }
                }

                // 同一指令中定义的变量互相冲突
                for (int otherDef : defs) {
                    if (otherDef != def && otherDef >= 100) {
                        addInterference(def, otherDef);
                    }
                }
            }
        }
    }
}



void ARMRegisterAllocator::markCrossCallLiveRegisters(ARMInstruction* callInst,
                                                     const std::set<int>& liveVRegs) {
    if (!callInst || callInst->getType() != ARMInstrType::BL) {
        return;
    }

    Utils::Debug::verbose("标记跨函数调用存活寄存器: " + std::to_string(liveVRegs.size()) + " 个活跃虚拟寄存器");

    // 将所有在函数调用时活跃的虚拟寄存器标记为跨函数调用存活
    for (int vreg : liveVRegs) {
        if (vreg >= 100) { // 只处理正常的虚拟寄存器
            crossCallLiveVRegs.insert(vreg);
            Utils::Debug::verbose("标记跨函数调用存活: vreg" + std::to_string(vreg));
        }
    }
}

bool ARMRegisterAllocator::isCrossCallLive(int vreg) const {
    return crossCallLiveVRegs.find(vreg) != crossCallLiveVRegs.end();
}

void ARMRegisterAllocator::addCallerSavedInterferences(const std::set<int>& liveVRegs) {
    Utils::Debug::verbose("添加caller-saved寄存器的预着色干扰，活跃虚拟寄存器数量: " +
                         std::to_string(liveVRegs.size()));

    // 获取所有caller-saved寄存器
    auto callerSavedRegs = ::ARM::RegisterInfo::getCallerSavedRegisters();

    // 为每个活跃的虚拟寄存器添加与caller-saved物理寄存器的干扰
    for (int vreg : liveVRegs) {
        if (vreg < 100) continue; // 只处理虚拟寄存器

        // 获取虚拟寄存器类型
        MIR::VRegType vregType = getVRegType(vreg);

        for (::ARM::Register physReg : callerSavedRegs) {
            // 检查物理寄存器类型是否匹配
            ::ARM::RegisterType physRegType = ::ARM::RegisterInfo::getType(physReg);

            bool typeMatch = false;
            if (vregType == MIR::VRegType::Integer && physRegType == ::ARM::RegisterType::GPR) {
                typeMatch = true;
            } else if (vregType == MIR::VRegType::Float && physRegType == ::ARM::RegisterType::FPR) {
                typeMatch = true;
            }

            if (typeMatch) {
                // 将物理寄存器编号转换为预着色虚拟寄存器编号
                // 使用负数来表示预着色的物理寄存器
                int precoloredVReg = -(static_cast<int>(physReg) + 1);

                // 添加干扰边
                if (vregType == MIR::VRegType::Integer) {
                    interferenceGraph[vreg].insert(precoloredVReg);
                    interferenceGraph[precoloredVReg].insert(vreg);
                } else if (vregType == MIR::VRegType::Float) {
                    fpInterferenceGraph[vreg].insert(precoloredVReg);
                    fpInterferenceGraph[precoloredVReg].insert(vreg);
                }

                Utils::Debug::verbose("添加预着色干扰: vreg" + std::to_string(vreg) +
                                    " <-> 物理寄存器" + std::to_string(static_cast<int>(physReg)) +
                                    " (预着色vreg" + std::to_string(precoloredVReg) + ")");
            }
        }
    }
}

bool ARMRegisterAllocator::isKnownLibraryFunction(const std::string& functionName) const {
    // 定义已知的库函数列表，这些函数有简单的调用约定，不需要完整的寄存器保护
    static const std::set<std::string> knownLibFunctions = {
        "putint",       // 输出整数
        "putch",        // 输出字符
        "putfloat",     // 输出浮点数
        "putarray",     // 输出数组
        "putfarray",    // 输出浮点数组
        "putf",         // 格式化输出
        "getint",       // 输入整数
        "getch",        // 输入字符
        "getfloat",     // 输入浮点数
        "getarray",     // 输入数组
        "getfarray",    // 输入浮点数组
        "_sysy_starttime", // 计时开始
        "_sysy_stoptime"   // 计时结束
    };

    return knownLibFunctions.find(functionName) != knownLibFunctions.end();
}

void ARMRegisterAllocator::collectUsedCalleeSavedRegisters(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::debug("收集函数 " + func->getName() + " 使用的callee-saved寄存器");

    // 清空之前的记录
    func->usedCalleesaved.clear();

    // 遍历整数寄存器colorMapping，找出使用的callee-saved寄存器
    for (const auto& [vreg, physReg] : colorMapping) {
        int regNum = static_cast<int>(physReg);

        // 检查是否为callee-saved寄存器 (X19-X28对应19-28)
        if (regNum >= 19 && regNum <= 28) {
            func->usedCalleesaved.insert(physReg);
            Utils::Debug::verbose("发现使用的整数callee-saved寄存器: vreg" + std::to_string(vreg) +
                                " -> x" + std::to_string(regNum));
        }
    }

    // 遍历浮点寄存器fpColorMapping，找出使用的callee-saved寄存器
    for (const auto& [vreg, physReg] : fpColorMapping) {
        int regNum = static_cast<int>(physReg);

        // 检查是否为浮点callee-saved寄存器 (V8-V15对应相应的枚举值)
        // 需要根据ARM.h中的寄存器枚举值来判断
        if ((regNum >= static_cast<int>(::ARM::Register::V8) && regNum <= static_cast<int>(::ARM::Register::V15))) {
            func->usedCalleesaved.insert(physReg);
            Utils::Debug::verbose("发现使用的浮点callee-saved寄存器: vreg" + std::to_string(vreg) +
                                " -> v" + std::to_string(regNum - static_cast<int>(::ARM::Register::V0)));
        }
    }

    Utils::Debug::debug("函数 " + func->getName() + " 使用了 " +
                       std::to_string(func->usedCalleesaved.size()) + " 个callee-saved寄存器");
}

void ARMRegisterAllocator::collectUsedCallerSavedRegisters(ARMFunction* func) {
    if (!func) return;

    Utils::Debug::debug("收集函数 " + func->getName() + " 使用的caller-saved寄存器");

    // 清空之前的记录
    func->usedCallersaved.clear();

    // 收集所有使用的caller-saved寄存器，用于ARMModule::addCallerSaved_and_adjustLocalVariable
    // 这个函数需要知道所有使用的caller-saved寄存器来正确处理函数调用时的保存和恢复
    for (const auto& [vreg, physReg] : colorMapping) {
        int regNum = static_cast<int>(physReg);

        // 检查是否为caller-saved寄存器 (X0-X18对应0-18)
        if (regNum >= 0 && regNum <= 18) {
            func->usedCallersaved.insert(physReg);
            Utils::Debug::verbose("发现使用的整数caller-saved寄存器: vreg" + std::to_string(vreg) +
                                " -> x" + std::to_string(regNum));
        }
    }

    // 遍历浮点寄存器fpColorMapping，找出使用的caller-saved寄存器
    for (const auto& [vreg, physReg] : fpColorMapping) {
        int regNum = static_cast<int>(physReg);

        // 检查是否为浮点caller-saved寄存器 (V0-V7对应相应的枚举值)
        if ((regNum >= static_cast<int>(::ARM::Register::V0) && regNum <= static_cast<int>(::ARM::Register::V7))) {
            func->usedCallersaved.insert(physReg);
            Utils::Debug::verbose("发现使用的浮点caller-saved寄存器: vreg" + std::to_string(vreg) +
                                " -> v" + std::to_string(regNum - static_cast<int>(::ARM::Register::V0)));
        }
    }

    Utils::Debug::debug("函数 " + func->getName() + " 使用了 " +
                       std::to_string(func->usedCallersaved.size()) + " 个caller-saved寄存器");
}

void ARMRegisterAllocator::addTemporaryRegisterInterferences(ARMFunction* func,
                                                           const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("添加临时寄存器干涉边（指令级别分析）");

    // 遍历所有基本块，进行指令级别的生命周期分析
    for (auto& bb : func->getBasicBlocks()) {
        ARMBasicBlock* block = bb.get();
        const auto& blockInfo = livenessInfo.getBlockInfo(block);

        // 计算指令级别活跃变量信息
        const auto& instructions = block->getInstructions();
        int numInstructions = instructions.size();

        if (numInstructions == 0) continue;

        std::vector<std::set<int>> instructionLiveIn(numInstructions);
        std::vector<std::set<int>> instructionLiveOut(numInstructions);

        // 使用活跃性分析器的统一接口
        livenessAnalyzer->computeInstructionLevelLiveness(block, blockInfo, instructionLiveIn, instructionLiveOut);

        // 遍历基本块中的所有指令，添加临时寄存器干涉边
        for (int i = 0; i < numInstructions; ++i) {
            ARMInstruction* armInst = static_cast<ARMInstruction*>(instructions[i].get());

            std::set<int> defs, uses;
            // 使用活跃性分析器计算def/use
            livenessAnalyzer->computeDefUse(armInst, defs, uses);

            // 为临时寄存器添加精确的干涉边
            for (int def : defs) {
                if (VirtualRegisterManager::isARMTempRegister(def)) { // ARM临时寄存器
                    Utils::Debug::verbose("处理临时寄存器 " + VRegPrinter::formatVReg(def) +
                                        " 在指令 " + std::to_string(i) + " 的干涉边");

                    // 临时寄存器与指令执行前活跃的变量冲突
                    for (int liveVar : instructionLiveIn[i]) {
                        if (liveVar != def && liveVar >= 100) {
                            addInterference(def, liveVar);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(liveVar) + " (指令前活跃)");
                        }
                    }

                    // 临时寄存器与指令执行后活跃的变量冲突
                    for (int liveVar : instructionLiveOut[i]) {
                        if (liveVar != def && liveVar >= 100) {
                            addInterference(def, liveVar);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(liveVar) + " (指令后活跃)");
                        }
                    }

                    // 临时寄存器与同一指令中的其他def/use冲突
                    for (int otherReg : defs) {
                        if (otherReg != def && otherReg >= 100) {
                            addInterference(def, otherReg);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(otherReg) + " (同指令def)");
                        }
                    }

                    for (int otherReg : uses) {
                        if (otherReg != def && otherReg >= 100) {
                            addInterference(def, otherReg);
                            Utils::Debug::verbose("添加干涉边: vreg" + std::to_string(def) +
                                                " <-> vreg" + std::to_string(otherReg) + " (同指令use)");
                        }
                    }
                }
            }
        }
    }
}



std::string ARMRegisterAllocator::setToString(const std::set<int>& regSet) {
    std::string result = "";
    for (int reg : regSet) {
        if (!result.empty()) result += " ";
        result += "vreg" + std::to_string(reg);
    }
    return result;
}

void ARMRegisterAllocator::addLoopInterferences(const Analysis::ARMControlFlowInfo& cfInfo,
                                               const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::debug("添加循环相关干涉边");
    
    // 对每个循环进行处理
    for (const auto& loop : cfInfo.getLoops()) {
        // 收集循环中定义和使用的变量
        std::set<int> loopVars;
        
        for (ARMBasicBlock* block : loop->blocks) {
            const auto& blockInfo = livenessInfo.getBlockInfo(block);
            loopVars.insert(blockInfo.defs.begin(), blockInfo.defs.end());
            loopVars.insert(blockInfo.uses.begin(), blockInfo.uses.end());
        }
        
        // 循环变量之间可能需要额外的干涉边
        // 这里采用保守策略：如果两个变量都在循环中活跃，且一个在循环头定义，另一个在循环体中使用
        ARMBasicBlock* header = loop->header;
        const auto& headerInfo = livenessInfo.getBlockInfo(header);
        
        for (int headerDef : headerInfo.defs) {
            for (ARMBasicBlock* block : loop->blocks) {
                if (block == header) continue;
                
                const auto& blockInfo = livenessInfo.getBlockInfo(block);
                for (int blockUse : blockInfo.uses) {
                    if (headerDef != blockUse) {
                        addInterference(headerDef, blockUse);
                    }
                }
            }
        }
    }
}

void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    if (vreg1 == vreg2 || vreg1 < 100 || vreg2 < 100) {
        return; // 忽略物理寄存器和自干涉
    }

    // 跳过已溢出的寄存器
    if (currentFunc->spilledRegs.count(vreg1) > 0 || currentFunc->spilledRegs.count(vreg2) > 0) {
        return; // 已溢出的寄存器不参与干涉图构建
    }

    // 获取寄存器类型
    MIR::VRegType type1 = getVRegType(vreg1);
    MIR::VRegType type2 = getVRegType(vreg2);

    // 只有同类型寄存器才会干涉
    if (type1 == type2) {
        if (type1 == MIR::VRegType::Integer) {
            interferenceGraph[vreg1].insert(vreg2);
            interferenceGraph[vreg2].insert(vreg1);

            // 调试：验证干涉边是否真的被添加
            Utils::Debug::verbose("整数干涉边已添加到图中: vreg" + std::to_string(vreg1) +
                                 " <-> vreg" + std::to_string(vreg2) +
                                 " (图中度数: " + std::to_string(interferenceGraph[vreg1].size()) +
                                 ", " + std::to_string(interferenceGraph[vreg2].size()) + ")");
        } else if (type1 == MIR::VRegType::Float) {
            fpInterferenceGraph[vreg1].insert(vreg2);
            fpInterferenceGraph[vreg2].insert(vreg1);

            // 调试：验证干涉边是否真的被添加
            Utils::Debug::verbose("浮点干涉边已添加到图中: vreg" + std::to_string(vreg1) +
                                 " <-> vreg" + std::to_string(vreg2) +
                                 " (图中度数: " + std::to_string(fpInterferenceGraph[vreg1].size()) +
                                 ", " + std::to_string(fpInterferenceGraph[vreg2].size()) + ")");
        }
    }
}

void ARMRegisterAllocator::initializeAvailableRegisters() {
    // 初始化可用的通用寄存器，遵循ARM64调用约定
    availableGPRegisters = {
        // 临时寄存器 (X9-X15) - 调用者保存，适合短期使用
        ::ARM::Register::X9, ::ARM::Register::X10, ::ARM::Register::X11, ::ARM::Register::X12,
        ::ARM::Register::X13, ::ARM::Register::X14, ::ARM::Register::X15,
        // 被调用者保存寄存器 (X19-X28) - 适合局部变量，跨函数调用保持
        ::ARM::Register::X19, ::ARM::Register::X20, ::ARM::Register::X21, ::ARM::Register::X22,
        ::ARM::Register::X23, ::ARM::Register::X24, ::ARM::Register::X25, ::ARM::Register::X26,
        ::ARM::Register::X27, ::ARM::Register::X28
    };

    // 初始化可用的浮点寄存器，遵循ARM64调用约定
    availableFPRegisters = {
        // 临时浮点寄存器 (V16-V31) - 调用者保存，适合短期使用
        ::ARM::Register::V16, ::ARM::Register::V17, ::ARM::Register::V18, ::ARM::Register::V19,
        ::ARM::Register::V20, ::ARM::Register::V21, ::ARM::Register::V22, ::ARM::Register::V23,
        ::ARM::Register::V24, ::ARM::Register::V25, ::ARM::Register::V26, ::ARM::Register::V27,
        ::ARM::Register::V28, ::ARM::Register::V29, ::ARM::Register::V30, ::ARM::Register::V31,
        // 被调用者保存浮点寄存器 (V8-V15) - 适合局部变量，跨函数调用保持
        ::ARM::Register::V8, ::ARM::Register::V9, ::ARM::Register::V10, ::ARM::Register::V11,
        ::ARM::Register::V12, ::ARM::Register::V13, ::ARM::Register::V14, ::ARM::Register::V15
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

    Utils::Debug::debug("初始化了 " + std::to_string(availableGPRegisters.size()) +
                       " 个可用整数寄存器和 " + std::to_string(availableFPRegisters.size()) +
                       " 个可用浮点寄存器，遵循ARM64调用约定");
}

int ARMRegisterAllocator::getNumColors() const {
    return availableGPRegisters.size();
}

int ARMRegisterAllocator::getNumFPColors() const {
    return availableFPRegisters.size();
}

bool ARMRegisterAllocator::colorGraph(const std::set<int>& virtualRegs) {
    Utils::Debug::debug("开始图着色");

    // 注意：不要清空colorMapping，因为溢出候选的颜色映射需要保留
    spilledVRegs.clear();

    // 1. 简化阶段
    std::stack<int> simplifyStack;
    std::set<int> spillCandidates = simplify(virtualRegs, simplifyStack);

    // 2. 选择阶段
    if (!select(simplifyStack, spillCandidates)) {
        return false; // 需要溢出
    }

    Utils::Debug::debug("图着色成功，分配了 " + std::to_string(colorMapping.size()) + " 个寄存器");
    return true;
}

bool ARMRegisterAllocator::colorFPGraph(const std::set<int>& fpVirtualRegs) {
    Utils::Debug::debug("开始浮点寄存器图着色");

    // 注意：不要清空fpColorMapping，因为溢出候选的颜色映射需要保留
    spilledFPVRegs.clear();

    // 1. 简化阶段
    std::stack<int> simplifyStack;
    std::set<int> spillCandidates = simplifyFP(fpVirtualRegs, simplifyStack);

    // 2. 选择阶段
    if (!selectFP(simplifyStack, spillCandidates)) {
        return false; // 需要溢出
    }

    Utils::Debug::debug("浮点寄存器图着色成功，分配了 " + std::to_string(fpColorMapping.size()) + " 个寄存器");
    return true;
}

std::set<int> ARMRegisterAllocator::simplify(const std::set<int>& virtualRegs, std::stack<int>& simplifyStack) {
    std::set<int> remaining = virtualRegs;
    std::set<int> spillCandidates;

    bool changed = true;
    while (changed) {
        changed = false;

        // 查找度数 < K 的节点
        for (auto it = remaining.begin(); it != remaining.end(); ) {
            int vreg = *it;

            // 计算当前度数（只考虑剩余节点中的邻居）
            int currentDegree = 0;
            auto graphIt = interferenceGraph.find(vreg);
            if (graphIt != interferenceGraph.end()) {
                const auto& neighbors = graphIt->second;
                for (int neighbor : neighbors) {
                    if (remaining.find(neighbor) != remaining.end()) {
                        currentDegree++;
                    }
                }
            }
            // 如果寄存器不在干涉图中，度数为0，可以直接分配

            if (currentDegree < getNumColors()) {
                // 度数小于K，可以安全移除
                simplifyStack.push(vreg);
                it = remaining.erase(it);
                changed = true;

                Utils::Debug::verbose("移除低度数节点 " + VRegPrinter::formatVReg(vreg) +
                                    " (度数=" + std::to_string(currentDegree) + ")");
            } else {
                ++it;
            }
        }
    }

    // 剩余的节点是潜在的溢出候选
    spillCandidates = remaining;

    if (!spillCandidates.empty()) {
        Utils::Debug::debug("发现 " + std::to_string(spillCandidates.size()) + " 个高度数节点");
    }

    return spillCandidates;
}

bool ARMRegisterAllocator::select(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates) {
    // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
    while (!simplifyStack.empty()) {
        int vreg = simplifyStack.top();
        simplifyStack.pop();

        std::set<int> usedColors = getUsedColorIndices(vreg);

        // 调试：打印已使用的颜色索引
        std::string usedColorsStr = "";
        for (int color : usedColors) {
            usedColorsStr += std::to_string(color) + " ";
        }
        Utils::Debug::verbose("寄存器 " + VRegPrinter::formatVReg(vreg) +
                             " 的冲突颜色索引: [" + usedColorsStr + "]");

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 首先检查是否可以通过move指令合并来分配颜色
        Utils::Debug::verbose("检查寄存器 vreg" + std::to_string(vreg) + " 的move指令合并机会");
        for (const auto& moveInst : moveInstructions) {
            Utils::Debug::verbose("检查move指令: vreg" + std::to_string(moveInst.src) +
                                " -> vreg" + std::to_string(moveInst.dst));
            if (moveInst.dst == vreg && colorMapping.count(moveInst.src) > 0) {
                // 这是move指令的目标，尝试使用源寄存器的颜色
                ::ARM::Register srcPhysReg = colorMapping[moveInst.src];
                int srcColorIndex = -1;
                for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i) {
                    if (availableGPRegisters[i] == srcPhysReg) {
                        srcColorIndex = i;
                        break;
                    }
                }
                if (srcColorIndex != -1 && usedColors.find(srcColorIndex) == usedColors.end()) {
                    assignedColorIndex = srcColorIndex;
                    Utils::Debug::verbose("通过move指令合并为寄存器 vreg" + std::to_string(vreg) +
                                        " 分配颜色 " + std::to_string(assignedColorIndex) +
                                        " (与源寄存器 vreg" + std::to_string(moveInst.src) + " 合并)");
                    break;
                }
            } else if (moveInst.src == vreg && colorMapping.count(moveInst.dst) > 0) {
                // 这是move指令的源，尝试使用目标寄存器的颜色
                ::ARM::Register dstPhysReg = colorMapping[moveInst.dst];
                int dstColorIndex = -1;
                for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i) {
                    if (availableGPRegisters[i] == dstPhysReg) {
                        dstColorIndex = i;
                        break;
                    }
                }
                if (dstColorIndex != -1 && usedColors.find(dstColorIndex) == usedColors.end()) {
                    assignedColorIndex = dstColorIndex;
                    Utils::Debug::verbose("通过move指令合并为寄存器 vreg" + std::to_string(vreg) +
                                        " 分配颜色 " + std::to_string(assignedColorIndex) +
                                        " (与目标寄存器 vreg" + std::to_string(moveInst.dst) + " 合并)");
                    break;
                }
            }
        }

        // 如果move指令合并失败，使用常规分配策略
        if (assignedColorIndex == -1) {

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
            for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的寄存器 " + VRegPrinter::formatVReg(vreg) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 7; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的寄存器 " + VRegPrinter::formatVReg(vreg) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        } // 结束常规分配策略的if语句

        if (assignedColorIndex == -1) {
            // 这不应该发生，因为这些节点的度数 < K
            Utils::Debug::error("无法为低度数节点 " + VRegPrinter::formatVReg(vreg) + " 分配颜色");
            return false;
        }

        // 将颜色索引映射到物理寄存器
        ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
        colorMapping[vreg] = physReg;
        Utils::Debug::verbose("为寄存器 " + VRegPrinter::formatVReg(vreg) +
                            " 分配颜色 " + std::to_string(assignedColorIndex));
    }

    // 然后尝试为溢出候选分配颜色
    for (int vreg : spillCandidates) {
        // 跳过已经溢出的寄存器
        if (currentFunc->spilledRegs.count(vreg) > 0) {
            Utils::Debug::debug("跳过已溢出的寄存器 " + VRegPrinter::formatVReg(vreg));
            continue;
        }

        std::set<int> usedColors = getUsedColorIndices(vreg);

        // 调试：打印已使用的颜色索引
        std::string usedColorsStr = "";
        for (int color : usedColors) {
            usedColorsStr += std::to_string(color) + " ";
        }
        Utils::Debug::verbose("溢出候选 " + VRegPrinter::formatVReg(vreg) +
                             " 的冲突颜色索引: [" + usedColorsStr + "]");

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLive(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved寄存器 (索引7-13对应X19-X28)
            for (int colorIndex = 7; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的溢出候选 " + VRegPrinter::formatVReg(vreg) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 7; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的溢出候选 " + VRegPrinter::formatVReg(vreg) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableGPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        if (assignedColorIndex == -1) {
            // 无法分配颜色，需要溢出
            spilledVRegs.insert(vreg);
            Utils::Debug::debug("选择虚拟寄存器 " + VRegPrinter::formatVReg(vreg) + " 进行溢出");
            Utils::Debug::debug("寄存器 " + VRegPrinter::formatVReg(vreg) + " 需要溢出");
        } else {
            // 将颜色索引映射到物理寄存器
            ::ARM::Register physReg = availableGPRegisters[assignedColorIndex];
            colorMapping[vreg] = physReg;
            Utils::Debug::verbose("为寄存器 " + VRegPrinter::formatVReg(vreg) +
                                " 分配颜色 " + std::to_string(assignedColorIndex));
        }
    }

    // 如果有溢出，返回失败
    if (!spilledVRegs.empty()) {
        return false;
    }

    return true;
}

std::set<int> ARMRegisterAllocator::simplifyFP(const std::set<int>& fpVirtualRegs, std::stack<int>& simplifyStack) {
    std::set<int> remaining = fpVirtualRegs;
    std::set<int> spillCandidates;

    bool changed = true;
    while (changed) {
        changed = false;

        // 查找度数 < K 的节点
        for (auto it = remaining.begin(); it != remaining.end(); ) {
            int vreg = *it;

            // 计算当前度数（只考虑剩余节点中的邻居）
            int currentDegree = 0;
            auto graphIt = fpInterferenceGraph.find(vreg);
            if (graphIt != fpInterferenceGraph.end()) {
                const auto& neighbors = graphIt->second;
                for (int neighbor : neighbors) {
                    if (remaining.find(neighbor) != remaining.end()) {
                        currentDegree++;
                    }
                }
            }
            // 如果寄存器不在干涉图中，度数为0，可以直接分配

            if (currentDegree < getNumFPColors()) {
                // 度数小于K，可以安全移除
                simplifyStack.push(vreg);
                it = remaining.erase(it);
                changed = true;

                Utils::Debug::verbose("移除低度数浮点节点 " + VRegPrinter::formatVReg(vreg) +
                                    " (度数=" + std::to_string(currentDegree) + ")");
            } else {
                ++it;
            }
        }
    }

    // 剩余的节点是潜在的溢出候选
    spillCandidates = remaining;

    if (!spillCandidates.empty()) {
        Utils::Debug::debug("发现 " + std::to_string(spillCandidates.size()) + " 个高度数浮点节点");
    }

    return spillCandidates;
}

bool ARMRegisterAllocator::selectFP(std::stack<int>& simplifyStack, const std::set<int>& spillCandidates) {
    // 首先为简化栈中的节点分配颜色（这些是低度数节点，应该能够成功分配）
    while (!simplifyStack.empty()) {
        int vreg = simplifyStack.top();
        simplifyStack.pop();

        std::set<int> usedColors = getUsedFPColorIndices(vreg);

        // 调试：打印已使用的颜色索引
        std::string usedColorsStr = "";
        for (int color : usedColors) {
            usedColorsStr += std::to_string(color) + " ";
        }
        Utils::Debug::verbose("浮点寄存器 " + VRegPrinter::formatVReg(vreg) +
                             " 的冲突颜色索引: [" + usedColorsStr + "]");

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLiveFP(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved浮点寄存器 (索引16-23对应V8-V15)
            for (int colorIndex = 16; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的浮点寄存器 " + VRegPrinter::formatVReg(vreg) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 16; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的浮点寄存器 " + VRegPrinter::formatVReg(vreg) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        if (assignedColorIndex == -1) {
            // 无法分配颜色，需要溢出
            spilledFPVRegs.insert(vreg);
            Utils::Debug::debug("选择浮点虚拟寄存器 " + VRegPrinter::formatVReg(vreg) + " 进行溢出");
        } else {
            // 将颜色索引映射到物理寄存器
            ::ARM::Register physReg = availableFPRegisters[assignedColorIndex];
            fpColorMapping[vreg] = physReg;
            Utils::Debug::verbose("为浮点寄存器 " + VRegPrinter::formatVReg(vreg) +
                                " 分配颜色 " + std::to_string(assignedColorIndex));
        }
    }

    // 处理溢出候选
    for (int vreg : spillCandidates) {
        std::set<int> usedColors = getUsedFPColorIndices(vreg);

        // 查找可用颜色索引，优先考虑调用约定
        int assignedColorIndex = -1;

        // 检查是否为跨函数调用存活的寄存器
        bool isCrossCall = isCrossCallLiveFP(vreg);

        if (isCrossCall) {
            // 优先分配callee-saved浮点寄存器 (索引16-23对应V8-V15)
            for (int colorIndex = 16; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    Utils::Debug::verbose("为跨函数调用存活的浮点溢出候选 " + VRegPrinter::formatVReg(vreg) +
                                        " 分配callee-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                    break;
                }
            }
            // 如果callee-saved寄存器不够，再考虑caller-saved寄存器
            if (assignedColorIndex == -1) {
                for (int colorIndex = 0; colorIndex < 16; ++colorIndex) {
                    if (usedColors.find(colorIndex) == usedColors.end()) {
                        assignedColorIndex = colorIndex;
                        Utils::Debug::warn("跨函数调用存活的浮点溢出候选 " + VRegPrinter::formatVReg(vreg) +
                                         " 被迫分配caller-saved寄存器 (颜色" + std::to_string(colorIndex) + ")");
                        break;
                    }
                }
            }
        } else {
            // 正常分配，优先使用caller-saved寄存器
            for (int colorIndex = 0; colorIndex < static_cast<int>(availableFPRegisters.size()); ++colorIndex) {
                if (usedColors.find(colorIndex) == usedColors.end()) {
                    assignedColorIndex = colorIndex;
                    break;
                }
            }
        }

        if (assignedColorIndex == -1) {
            // 无法分配颜色，需要溢出
            spilledFPVRegs.insert(vreg);
            Utils::Debug::debug("选择浮点虚拟寄存器 " + VRegPrinter::formatVReg(vreg) + " 进行溢出");
        } else {
            // 将颜色索引映射到物理寄存器
            ::ARM::Register physReg = availableFPRegisters[assignedColorIndex];
            fpColorMapping[vreg] = physReg;
            Utils::Debug::verbose("为浮点寄存器 " + VRegPrinter::formatVReg(vreg) +
                                " 分配颜色 " + std::to_string(assignedColorIndex));
        }
    }

    // 如果有溢出，返回失败
    if (!spilledFPVRegs.empty()) {
        return false;
    }

    return true;
}

int ARMRegisterAllocator::getDegree(int vreg) const {
    auto it = interferenceGraph.find(vreg);
    return (it != interferenceGraph.end()) ? it->second.size() : 0;
}

std::set<::ARM::Register> ARMRegisterAllocator::getUsedColors(int vreg) const {
    std::set<::ARM::Register> usedColors;

    auto it = interferenceGraph.find(vreg);
    if (it != interferenceGraph.end()) {
        for (int neighbor : it->second) {
            auto colorIt = colorMapping.find(neighbor);
            if (colorIt != colorMapping.end()) {
                usedColors.insert(colorIt->second);
            }
        }
    }

    return usedColors;
}

std::set<int> ARMRegisterAllocator::getUsedColorIndices(int vreg) const {
    std::set<int> usedColorIndices;

    auto it = interferenceGraph.find(vreg);
    if (it != interferenceGraph.end()) {
        Utils::Debug::verbose("检查寄存器 " + VRegPrinter::formatVReg(vreg) + " 的干涉邻居:");
        for (int neighbor : it->second) {
            Utils::Debug::verbose("  邻居: " + VRegPrinter::formatVReg(neighbor));

            // 处理预着色的寄存器（负数编号）
            if (neighbor < 0) {
                // 预着色寄存器：从负数编号恢复物理寄存器编号
                int physRegNum = -(neighbor + 1);
                ::ARM::Register physReg = static_cast<::ARM::Register>(physRegNum);

                // 查找该物理寄存器在可用寄存器列表中的索引
                for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i) {
                    if (availableGPRegisters[i] == physReg) {
                        usedColorIndices.insert(i);
                        Utils::Debug::verbose("    预着色寄存器冲突，颜色: " + std::to_string(i) +
                                            " (物理寄存器" + std::to_string(physRegNum) + ")");
                        break;
                    }
                }
            } else {
                // 普通虚拟寄存器：查找其已分配的颜色
                auto colorIt = colorMapping.find(neighbor);
                if (colorIt != colorMapping.end()) {
                    // 找到物理寄存器对应的颜色索引
                    ::ARM::Register physReg = colorIt->second;
                    for (int i = 0; i < static_cast<int>(availableGPRegisters.size()); ++i) {
                        if (availableGPRegisters[i] == physReg) {
                            usedColorIndices.insert(i);
                            Utils::Debug::verbose("    已分配颜色: " + std::to_string(i));
                            break;
                        }
                    }
                } else {
                    Utils::Debug::verbose("    未分配颜色");
                }
            }
        }
    } else {
        Utils::Debug::verbose("寄存器 " + VRegPrinter::formatVReg(vreg) + " 不在干涉图中");
    }

    return usedColorIndices;
}

std::set<::ARM::Register> ARMRegisterAllocator::getUsedFPColors(int vreg) const {
    std::set<::ARM::Register> usedColors;

    auto it = fpInterferenceGraph.find(vreg);
    if (it != fpInterferenceGraph.end()) {
        for (int neighbor : it->second) {
            // 处理预着色的浮点寄存器（负数编号）
            if (neighbor < 0) {
                // 预着色寄存器：从负数编号恢复物理寄存器编号
                int physRegNum = -(neighbor + 1);
                ::ARM::Register physReg = static_cast<::ARM::Register>(physRegNum);
                usedColors.insert(physReg);
            } else {
                // 普通虚拟寄存器：查找其已分配的颜色
                auto colorIt = fpColorMapping.find(neighbor);
                if (colorIt != fpColorMapping.end()) {
                    usedColors.insert(colorIt->second);
                }
            }
        }
    }

    return usedColors;
}

std::set<int> ARMRegisterAllocator::getUsedFPColorIndices(int vreg) const {
    std::set<int> usedColorIndices;

    auto it = fpInterferenceGraph.find(vreg);
    if (it != fpInterferenceGraph.end()) {
        Utils::Debug::verbose("检查浮点寄存器 " + VRegPrinter::formatVReg(vreg) + " 的干涉邻居:");
        for (int neighbor : it->second) {
            Utils::Debug::verbose("  邻居: " + VRegPrinter::formatVReg(neighbor));

            // 处理预着色的浮点寄存器（负数编号）
            if (neighbor < 0) {
                // 预着色寄存器：从负数编号恢复物理寄存器编号
                int physRegNum = -(neighbor + 1);
                ::ARM::Register physReg = static_cast<::ARM::Register>(physRegNum);

                // 查找该物理寄存器在可用浮点寄存器列表中的索引
                for (int i = 0; i < static_cast<int>(availableFPRegisters.size()); ++i) {
                    if (availableFPRegisters[i] == physReg) {
                        usedColorIndices.insert(i);
                        Utils::Debug::verbose("    预着色浮点寄存器冲突，颜色: " + std::to_string(i) +
                                            " (物理寄存器" + std::to_string(physRegNum) + ")");
                        break;
                    }
                }
            } else {
                // 普通虚拟寄存器：查找其已分配的颜色
                auto colorIt = fpColorMapping.find(neighbor);
                if (colorIt != fpColorMapping.end()) {
                    // 找到物理寄存器对应的颜色索引
                    ::ARM::Register physReg = colorIt->second;
                    for (int i = 0; i < static_cast<int>(availableFPRegisters.size()); ++i) {
                        if (availableFPRegisters[i] == physReg) {
                            usedColorIndices.insert(i);
                            Utils::Debug::verbose("    已分配颜色: " + std::to_string(i));
                            break;
                        }
                    }
                } else {
                    Utils::Debug::verbose("    未分配颜色");
                }
            }
        }
    } else {
        Utils::Debug::verbose("浮点寄存器 " + VRegPrinter::formatVReg(vreg) + " 不在干涉图中");
    }

    return usedColorIndices;
}

bool ARMRegisterAllocator::isCrossCallLiveFP(int vreg) const {
    return crossCallLiveFPVRegs.find(vreg) != crossCallLiveFPVRegs.end();
}

void ARMRegisterAllocator::handleSpill(ARMFunction* func, int spilledVReg) {
    // 判断是整数还是浮点寄存器
    MIR::VRegType regType = getVRegType(spilledVReg);
    bool isFloatReg = (regType == MIR::VRegType::Float);

    Utils::Debug::debug("处理溢出" + std::string(isFloatReg ? "浮点" : "整数") +
                       "寄存器 " + VRegPrinter::formatVReg(spilledVReg));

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
    if (isFloatReg) {
        this->spilledFPRegs++;
    } else {
        this->spilledRegs++;
    }

    Utils::Debug::debug("溢出" + std::string(isFloatReg ? "浮点" : "整数") +
                       "寄存器 " + VRegPrinter::formatVReg(spilledVReg) +
                       " 分配栈偏移 " + std::to_string(offset));

    // 注意：不在这里从溢出集合中移除，因为调用者会统一清空集合
}

void ARMRegisterAllocator::analyzeDefUse(ARMInstruction* inst, std::map<int,int>& defs, std::map<int,int>& uses) {
    defs.clear();
    uses.clear();

    if (!inst) return;

    // 参考旧实现的cmpdefUse逻辑
    std::set<int> specialPhysicalRegs = {19, 20, 29};

    ::ARM::Opcode type = inst->getType();

    switch (type) {
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCVT:
        case ::ARM::Opcode::FCVTZS:
            // 第一个操作数是定义
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum] = 0;
                    }
                }
            }

            // 其余操作数是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            // 所有操作数都是使用
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            // 比较指令：所有操作数都是使用，不定义任何寄存器
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;

        default:
            // 对于其他指令，保守处理：假设第一个操作数是定义，其余是使用
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs[regNum] = 0;
                    }
                }
            }

            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() ||
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses[regNum] = i;
                    }
                }
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 ||
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses[baseReg] = i;
                    }
                }
            }
            break;
    }
}

void ARMRegisterAllocator::insertSpillInstructions(ARMFunction* func, int vreg, int stackOffset) {
    Utils::Debug::debug("为虚拟寄存器 vreg" + std::to_string(vreg) +
                       " 记录溢出信息，栈偏移: " + std::to_string(stackOffset));

    // 只记录溢出信息，实际的load/store指令插入在rewriteFunction中统一处理
    func->setSpillSlot(vreg, stackOffset);

    Utils::Debug::debug("记录虚拟寄存器 vreg" + std::to_string(vreg) +
                       " 的栈槽映射: " + std::to_string(stackOffset));
}

void ARMRegisterAllocator::rewriteFunction(ARMFunction* func) {
    Utils::Debug::debug("重写函数中的虚拟寄存器，整数映射表大小: " + std::to_string(colorMapping.size()) +
                       ", 浮点映射表大小: " + std::to_string(fpColorMapping.size()));

    // 调试：打印可用寄存器列表
    Utils::Debug::debug("可用整数寄存器列表大小: " + std::to_string(availableGPRegisters.size()));
    for (size_t i = 0; i < availableGPRegisters.size() && i < 10; ++i) {
        Utils::Debug::debug("availableGPRegisters[" + std::to_string(i) + "] = " +
                           std::to_string(static_cast<int>(availableGPRegisters[i])));
    }

    Utils::Debug::debug("可用浮点寄存器列表大小: " + std::to_string(availableFPRegisters.size()));
    for (size_t i = 0; i < availableFPRegisters.size() && i < 10; ++i) {
        Utils::Debug::debug("availableFPRegisters[" + std::to_string(i) + "] = " +
                           std::to_string(static_cast<int>(availableFPRegisters[i])));
    }

    // 调试：打印整数映射表内容
    for (const auto& mapping : colorMapping) {
        int vreg = mapping.first;
        ::ARM::Register physReg = mapping.second;
        Utils::Debug::debug("整数映射: vreg" + std::to_string(vreg) + " -> " +
                           std::to_string(static_cast<int>(physReg)) + " (枚举值)");
    }

    // 调试：打印浮点映射表内容
    for (const auto& mapping : fpColorMapping) {
        int vreg = mapping.first;
        ::ARM::Register physReg = mapping.second;
        Utils::Debug::debug("浮点映射: vreg" + std::to_string(vreg) + " -> " +
                           std::to_string(static_cast<int>(physReg)) + " (枚举值)");
    }

    // 首先处理跨函数调用存活的caller-saved寄存器
    insertCallerSavedPreservationCode(func);

    int totalInstructions = 0;
    int rewrittenInstructions = 0;

    // 统一处理溢出寄存器的load/store插入
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

        // 用于条件标志位保护的状态跟踪
        bool conditionFlagsLive = false;
        std::vector<std::unique_ptr<ARMInstruction>> pendingStores;

        for (size_t instIndex = 0; instIndex < bb->getInstructions().size(); ++instIndex) {
            auto& inst = bb->getInstructions()[instIndex];
            totalInstructions++;
            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查下一条指令是否使用条件标志位
            bool nextInstUsesFlags = false;
            if (instIndex + 1 < bb->getInstructions().size()) {
                ARMInstruction* nextInst = static_cast<ARMInstruction*>(bb->getInstructions()[instIndex + 1].get());
                nextInstUsesFlags = usesConditionFlags(nextInst);
            }

            // 检查指令是否包含虚拟寄存器（包括内存操作数中的基址寄存器）
            bool hasVirtualReg = false;
            bool hasSpilledReg = false;

            for (const auto& op : armInst->getOperands()) {
                if (op.isVirtualRegister()) {
                    hasVirtualReg = true;
                    if (currentFunc->spilledRegs.count(op.getValue()) > 0) {
                        hasSpilledReg = true;
                    }
                }
                // 检查内存操作数中的虚拟寄存器基址
                else if (op.isMemory() && op.getValue() >= 100) {
                    hasVirtualReg = true;
                    if (currentFunc->spilledRegs.count(op.getValue()) > 0) {
                        hasSpilledReg = true;
                    }
                }
            }

            // 检查当前指令是否设置条件标志位
            bool currentInstSetsFlags = setsConditionFlags(armInst);
            bool currentInstUsesFlags = usesConditionFlags(armInst);

            if (hasSpilledReg) {
                // 处理包含溢出寄存器的指令
                const int TEMP_REG = 17; // 使用X17避免与ARMAsmPrinter的X16冲突

                // 分析指令的def/use
                std::map<int, int> defs, uses;
                analyzeDefUse(armInst, defs, uses);

                // 检查溢出寄存器的使用和定义
                std::vector<int> spilledUses, spilledDefs;
                for (const auto& use : uses) {
                    if (currentFunc->spilledRegs.count(use.first) > 0) {
                        spilledUses.push_back(use.first);
                    }
                }
                for (const auto& def : defs) {
                    if (currentFunc->spilledRegs.count(def.first) > 0) {
                        spilledDefs.push_back(def.first);
                    }
                }

                // 为溢出寄存器的使用插入LDR指令（但不包括同时被定义的寄存器）
                for (int spilledVReg : spilledUses) {
                    // 如果这个寄存器在同一指令中也被定义，则不需要加载
                    bool alsoDefed = std::find(spilledDefs.begin(), spilledDefs.end(), spilledVReg) != spilledDefs.end();
                    if (alsoDefed) {
                        Utils::Debug::verbose("跳过LDR for vreg" + std::to_string(spilledVReg) + " (同时被定义)");
                        continue;
                    }

                    int stackOffset = func->getSpillSlot(spilledVReg);
                    if (stackOffset != -1) {
                        auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                        // 根据溢出寄存器的原始类型确定加载的寄存器类型
                        MIR::VRegType spilledRegType = getVRegType(spilledVReg);
                        ARMRegType loadRegType = (spilledRegType == MIR::VRegType::Float) ? ARMRegType::FLOAT : ARMRegType::ADDR;
                        ldrInst->addOperand(ARMOperand::createRegister(TEMP_REG, false, loadRegType));

                        // 检查偏移量是否超出ARM64立即数范围
                        if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095) {
                                if (stackOffset >= 0) {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                } else {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            } else {
                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                            Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        } else {
                            ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        newInstructions.push_back(std::move(ldrInst));

                        Utils::Debug::verbose("插入LDR: x" + std::to_string(TEMP_REG) +
                                            " <- [x29, #" + std::to_string(stackOffset) + "] for vreg" + std::to_string(spilledVReg));
                    }
                }

                // 重写原始指令
                rewriteInstruction(armInst);

                // 复制重写后的指令
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                    newInst->addOperand(armInst->getOperand(i));
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));

                // 为溢出寄存器的定义创建STR指令
                for (int spilledVReg : spilledDefs) {
                    int stackOffset = func->getSpillSlot(spilledVReg);
                    if (stackOffset != -1) {
                        auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                        // 根据溢出寄存器的原始类型确定存储的寄存器类型
                        MIR::VRegType spilledRegType = getVRegType(spilledVReg);
                        ARMRegType storeRegType = (spilledRegType == MIR::VRegType::Float) ? ARMRegType::FLOAT : ARMRegType::ADDR;
                        strInst->addOperand(ARMOperand::createRegister(TEMP_REG, false, storeRegType));

                        // 检查偏移量是否超出ARM64立即数范围
                        if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                            // 偏移量超出范围，需要分解为基址+偏移量
                            // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                            const int TEMP_BASE_REG = 16;

                            // 1. 计算新的基址：ADD x16, x29, #stackOffset
                            if (stackOffset >= -4095 && stackOffset <= 4095) {
                                if (stackOffset >= 0) {
                                    auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                    addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                    addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                    newInstructions.push_back(std::move(addInst));
                                } else {
                                    auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                    subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                    subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                    newInstructions.push_back(std::move(subInst));
                                }
                            } else {
                                auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                                movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(movInst));

                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                                newInstructions.push_back(std::move(addInst));
                            }

                            // 2. 使用新的基址寄存器，偏移量为0
                            strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                            Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) +
                                             " 超出范围，分解为基址计算+零偏移访问");
                        } else {
                            strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                        }

                        // 条件标志位保护：如果当前指令设置了条件标志位且下一条指令使用条件标志位，
                        // 则延迟存储指令直到条件分支指令之后
                        if (currentInstSetsFlags && nextInstUsesFlags) {
                            Utils::Debug::info("延迟STR指令以保护条件标志位: vreg" + std::to_string(spilledVReg));
                            pendingStores.push_back(std::move(strInst));
                            conditionFlagsLive = true;
                        } else {
                            newInstructions.push_back(std::move(strInst));
                            Utils::Debug::verbose("插入STR: w" + std::to_string(TEMP_REG) +
                                                " -> [x29, #" + std::to_string(stackOffset) + "] for vreg" + std::to_string(spilledVReg));
                        }
                    }
                }

                rewrittenInstructions++;
            } else if (hasVirtualReg) {
                // 处理普通虚拟寄存器
                rewriteInstruction(armInst);

                // 复制重写后的指令
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                    newInst->addOperand(armInst->getOperand(i));
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));

                rewrittenInstructions++;
            } else {
                // 不包含虚拟寄存器的指令，直接复制
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                    newInst->addOperand(armInst->getOperand(i));
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));
            }

            // 如果当前指令使用条件标志位，在其后插入之前延迟的存储指令
            if (currentInstUsesFlags && !pendingStores.empty()) {
                Utils::Debug::info("条件分支指令后插入延迟的存储指令");
                for (auto& store : pendingStores) {
                    newInstructions.push_back(std::move(store));
                }
                pendingStores.clear();
                conditionFlagsLive = false;
            }

            // 更新条件标志位状态
            if (currentInstSetsFlags) {
                conditionFlagsLive = true;
            } else if (!currentInstUsesFlags && mayCorruptConditionFlags(armInst)) {
                // 如果指令不使用条件标志位但可能破坏它们，清除条件标志位状态
                conditionFlagsLive = false;
                // 插入之前延迟的存储指令
                if (!pendingStores.empty()) {
                    Utils::Debug::info("条件标志位被破坏，插入延迟的存储指令");
                    for (auto& store : pendingStores) {
                        newInstructions.push_back(std::move(store));
                    }
                    pendingStores.clear();
                }
            }
        }

        // 在基本块结束时插入剩余的延迟存储指令
        if (!pendingStores.empty()) {
            Utils::Debug::info("基本块结束，插入剩余的延迟存储指令");
            for (auto& store : pendingStores) {
                newInstructions.push_back(std::move(store));
            }
            pendingStores.clear();
        }

        // 替换基本块中的指令
        bb->instructions.swap(newInstructions);
    }

    Utils::Debug::debug("重写完成: 总指令数=" + std::to_string(totalInstructions) +
                       ", 重写指令数=" + std::to_string(rewrittenInstructions));
}

bool ARMRegisterAllocator::setsConditionFlags(ARMInstruction* inst) {
    if (!inst) return false;

    // 检查设置条件标志位的指令
    switch (inst->getType()) {
        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            return true;
        // 注意：在这个编译器实现中，算术指令默认不设置条件标志位
        // 只有比较指令会设置条件标志位
        default:
            return false;
    }
}

bool ARMRegisterAllocator::usesConditionFlags(ARMInstruction* inst) {
    if (!inst) return false;

    // 检查使用条件标志位的指令
    switch (inst->getType()) {
        case ::ARM::Opcode::BCOND:
            return true;
        // 条件执行指令
        case ::ARM::Opcode::CSET:
            return true;
        case ::ARM::Opcode::CBZ:
        case ::ARM::Opcode::CBNZ:
            return true;
        default:
            // 检查是否有条件码（非AL条件）
            if (inst->getCondition() != ARMCondition::AL) {
                return true;
            }
            return false;
    }
}

bool ARMRegisterAllocator::mayCorruptConditionFlags(ARMInstruction* inst) {
    if (!inst) return false;

    // 在ARM64中，大多数指令都不会破坏条件标志位，除非明确设计为这样做
    // 只有比较指令和带S后缀的算术指令会设置条件标志位
    switch (inst->getType()) {
        // 这些指令不会破坏条件标志位
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::LDP:
        case ::ARM::Opcode::STP:
        case ::ARM::Opcode::MOV:
        case ::ARM::Opcode::MOVZ:
        case ::ARM::Opcode::MOVK:
        case ::ARM::Opcode::MOVN:
        case ::ARM::Opcode::ADD:
        case ::ARM::Opcode::SUB:
        case ::ARM::Opcode::MUL:
        case ::ARM::Opcode::ADRP:
        case ::ARM::Opcode::B:
        case ::ARM::Opcode::BL:
        case ::ARM::Opcode::RET:
            return false;
        // 比较指令会设置条件标志位，但这是预期的行为
        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            return false;
        // 条件分支指令使用条件标志位但不破坏它们
        case ::ARM::Opcode::BCOND:
        case ::ARM::Opcode::CBZ:
        case ::ARM::Opcode::CBNZ:
        case ::ARM::Opcode::CSET:
            return false;
        default:
            // 保守策略：对于未知指令假设可能破坏条件标志位
            return true;
    }
}

void ARMRegisterAllocator::rewriteInstruction(ARMInstruction* inst) {
    if (!inst) return;

    // 重写指令中的虚拟寄存器操作数
    auto& operands = inst->getOperands();
    bool hasRewrite = false;

    // 检查指令类型
    bool isFPInst = isFPInstruction(inst->getType());
    bool isTypeConvInst = isTypeConversionInstruction(inst->getType());
    Utils::Debug::debug("指令类型: " + std::to_string(static_cast<int>(inst->getType())) +
                         ", 是否为浮点指令: " + (isFPInst ? "是" : "否") +
                         ", 是否为类型转换指令: " + (isTypeConvInst ? "是" : "否"));
    if (isFPInst) {
        Utils::Debug::verbose("处理浮点指令: " + std::to_string(static_cast<int>(inst->getType())));
    }
    if (isTypeConvInst) {
        Utils::Debug::verbose("处理类型转换指令: " + std::to_string(static_cast<int>(inst->getType())));
    }

    for (size_t i = 0; i < operands.size(); ++i) {
        auto& operand = operands[i];
        // 处理寄存器操作数中的虚拟寄存器
        if (operand.isVirtualRegister()) {
            int vreg = operand.getValue();

            // 判断寄存器类型
            MIR::VRegType vregType = getVRegType(vreg);
            bool isFloatReg = (vregType == MIR::VRegType::Float);

            // 特殊处理类型转换指令
            if (isTypeConvInst) {
                if (inst->getType() == ::ARM::Opcode::SCVTF) {
                    // SCVTF: 有符号整数到浮点转换
                    // 第一个操作数(目标)是浮点寄存器，第二个操作数(源)是整数寄存器
                    if (i == 0) {
                        // 目标操作数：强制使用浮点寄存器
                        if (fpColorMapping.find(vreg) != fpColorMapping.end()) {
                            isFloatReg = true;
                            Utils::Debug::verbose("SCVTF目标操作数强制使用浮点寄存器: vreg" + std::to_string(vreg));
                        }
                    } else if (i == 1) {
                        // 源操作数：强制使用整数寄存器
                        if (colorMapping.find(vreg) != colorMapping.end()) {
                            isFloatReg = false;
                            Utils::Debug::verbose("SCVTF源操作数强制使用整数寄存器: vreg" + std::to_string(vreg));
                        }
                    }
                } else if (inst->getType() == ::ARM::Opcode::FCVTZS) {
                    // FCVTZS: 浮点到整数转换
                    // 第一个操作数(目标)是整数寄存器，第二个操作数(源)是浮点寄存器
                    if (i == 0) {
                        // 目标操作数：强制使用整数寄存器
                        if (colorMapping.find(vreg) != colorMapping.end()) {
                            isFloatReg = false;
                            Utils::Debug::verbose("FCVTZS目标操作数强制使用整数寄存器: vreg" + std::to_string(vreg));
                        }
                    } else if (i == 1) {
                        // 源操作数：强制使用浮点寄存器
                        if (fpColorMapping.find(vreg) != fpColorMapping.end()) {
                            isFloatReg = true;
                            Utils::Debug::verbose("FCVTZS源操作数强制使用浮点寄存器: vreg" + std::to_string(vreg));
                        }
                    }
                }
            }
            // 对于普通浮点指令，强制所有寄存器操作数都使用浮点寄存器
            else if (isFPInst && fpColorMapping.find(vreg) != fpColorMapping.end()) {
                Utils::Debug::verbose("浮点指令强制使用浮点寄存器: vreg" + std::to_string(vreg));
                isFloatReg = true;
            }

            // 根据寄存器类型选择相应的映射表
            auto it = isFloatReg ? fpColorMapping.find(vreg) : colorMapping.find(vreg);
            auto mappingEnd = isFloatReg ? fpColorMapping.end() : colorMapping.end();

            if (it != mappingEnd) {
                // 找到了分配的物理寄存器，进行替换
                ARMRegType regType = operand.getRegType();
                int physReg = static_cast<int>(it->second);

                if (isFloatReg) {
                    // 浮点寄存器使用FLOAT类型
                    operand = ARMOperand::createRegister(physReg, false, ARMRegType::FLOAT);
                    Utils::Debug::verbose("重写浮点寄存器: vreg" + std::to_string(vreg) +
                                        " -> s" + std::to_string(physReg));
                } else {
                    // 特殊处理地址计算指令：其操作数必须是64位地址寄存器
                    if ((inst->getType() == ::ARM::Opcode::ADRP && i == 0) ||
                        (inst->getType() == ::ARM::Opcode::ADD &&
                         inst->getNumOperands() > 2 &&
                         inst->getOperand(2).isLo12Symbol())) {
                        // ADRP指令的目标寄存器和ADD地址计算指令的寄存器必须是64位地址寄存器
                        operand = ARMOperand::createRegister(physReg, false, ARMRegType::ADDR);
                        Utils::Debug::verbose("重写地址计算寄存器: vreg" + std::to_string(vreg) +
                                            " -> x" + std::to_string(physReg));
                    } else if (regType == ARMRegType::INT) {
                        // 如果原来是32位整数类型，保持不变
                        operand = ARMOperand::createRegister(physReg, false, ARMRegType::INT);
                        Utils::Debug::verbose("重写32位整数寄存器: vreg" + std::to_string(vreg) +
                                            " -> w" + std::to_string(physReg));
                    } else {
                        // 对于地址类型或其他类型，使用64位地址类型
                        operand = ARMOperand::createRegister(physReg, false, ARMRegType::ADDR);
                        Utils::Debug::verbose("重写64位地址寄存器: vreg" + std::to_string(vreg) +
                                            " -> x" + std::to_string(physReg));
                    }
                }
                hasRewrite = true;
            } else if (currentFunc->spilledRegs.count(vreg) > 0) {
                // 已溢出的寄存器：使用临时寄存器X17
                const int TEMP_REG = 17; // 使用X17避免与ARMAsmPrinter的X16冲突
                // 保持原始寄存器类型，确保地址寄存器使用64位
                ARMRegType tempRegType = operand.getRegType();
                if (tempRegType == ARMRegType::INT) {
                    // 对于32位整数，保持INT类型
                    operand = ARMOperand::createRegister(TEMP_REG, false, ARMRegType::INT);
                    Utils::Debug::verbose("重写溢出寄存器: vreg" + std::to_string(vreg) +
                                         " -> w" + std::to_string(TEMP_REG));
                } else {
                    // 对于地址类型，使用ADDR类型
                    operand = ARMOperand::createRegister(TEMP_REG, false, ARMRegType::ADDR);
                    Utils::Debug::verbose("重写溢出寄存器: vreg" + std::to_string(vreg) +
                                         " -> x" + std::to_string(TEMP_REG));
                }
                hasRewrite = true;
            } else {
                // 既未分配也未溢出的寄存器：使用默认寄存器作为fallback
                Utils::Debug::warn(std::string(isFloatReg ? "浮点" : "整数") + "虚拟寄存器 vreg" +
                                   std::to_string(vreg) +
                                   " 既未分配也未溢出，使用默认寄存器作为fallback");

                // 使用默认寄存器：整数使用X9，浮点使用D0
                if (isFloatReg) {
                    operand = ARMOperand::createRegister(0, false, operand.getRegType()); // D0
                } else {
                    operand = ARMOperand::createRegister(9, false, operand.getRegType()); // X9/W9
                }
                hasRewrite = true;
            }
        }
        // 处理内存操作数中的虚拟寄存器基址
        else if (operand.isMemory()) {
            int baseReg = operand.getValue();
            if (baseReg >= 100) { // 虚拟寄存器作为基址寄存器
                auto it = colorMapping.find(baseReg);
                if (it != colorMapping.end()) {
                    int physReg = static_cast<int>(it->second);
                    // 创建新的内存操作数，使用物理寄存器作为基址
                    operand = ARMOperand::createMemory(physReg, operand.getOffset());

                    Utils::Debug::verbose("重写内存基址: vreg" + std::to_string(baseReg) +
                                        " -> x" + std::to_string(physReg) + " (内存操作数基址)");
                    hasRewrite = true;
                } else if (currentFunc->spilledRegs.count(baseReg) > 0) {
                    // 已溢出的寄存器：需要使用临时寄存器
                    // 这种情况需要在指令前插入LDR指令来加载溢出的基址寄存器
                    const int TEMP_REG = 17; // 使用X17作为临时寄存器
                    operand = ARMOperand::createMemory(TEMP_REG, operand.getOffset());
                    Utils::Debug::verbose("重写内存操作数中的溢出基址寄存器: vreg" + std::to_string(baseReg) +
                                        " -> x" + std::to_string(TEMP_REG) + " (需要预先加载)");
                    hasRewrite = true;
                } else {
                    // 既未分配也未溢出的寄存器：使用默认寄存器作为fallback
                    Utils::Debug::warn("内存操作数中的虚拟寄存器 vreg" + std::to_string(baseReg) +
                                       " 既未分配也未溢出，使用X9作为fallback");
                    operand = ARMOperand::createMemory(9, operand.getOffset()); // 使用X9作为基址寄存器
                    hasRewrite = true;
                }
            }
        }
    }

    if (!hasRewrite) {
        Utils::Debug::verbose("指令无需重写（无虚拟寄存器）");
    }
}

void ARMRegisterAllocator::handleSpilledRegistersInFunction(ARMFunction* func) {
    Utils::Debug::debug("开始处理函数中的溢出寄存器");

    // 新策略：使用单个临时寄存器(X17)动态处理所有溢出寄存器
    const int TEMP_REG = 17; // 使用X17作为临时寄存器，避免与ARMAsmPrinter的X16冲突

    // 遍历所有基本块和指令，处理溢出寄存器
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

        for (auto& inst : bb->getInstructions()) {
            if (!inst) continue;

            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());
            std::map<int, int> defs, uses;
            analyzeDefUse(armInst, defs, uses);

            // 检查是否有溢出寄存器的使用和定义
            std::vector<int> spilledUses, spilledDefs;
            for (const auto& use : uses) {
                if (currentFunc->spilledRegs.count(use.first) > 0) {
                    spilledUses.push_back(use.first);
                }
            }
            for (const auto& def : defs) {
                if (currentFunc->spilledRegs.count(def.first) > 0) {
                    spilledDefs.push_back(def.first);
                }
            }

            // 为溢出寄存器的使用插入LDR指令（但不包括同时被定义的寄存器）
            for (int spilledVReg : spilledUses) {
                // 如果这个寄存器在同一指令中也被定义，则不需要加载
                bool alsoDefed = std::find(spilledDefs.begin(), spilledDefs.end(), spilledVReg) != spilledDefs.end();
                if (alsoDefed) {
                    Utils::Debug::verbose("跳过LDR for vreg" + std::to_string(spilledVReg) + " (同时被定义)");
                    continue;
                }

                int stackOffset = func->getSpillSlot(spilledVReg);
                if (stackOffset != -1) {
                    auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                    // 根据溢出寄存器的原始类型确定加载的寄存器类型
                    MIR::VRegType spilledRegType = getVRegType(spilledVReg);
                    ARMRegType loadRegType = (spilledRegType == MIR::VRegType::Float) ? ARMRegType::FLOAT : ARMRegType::ADDR;
                    ldrInst->addOperand(ARMOperand::createRegister(TEMP_REG, false, loadRegType));

                    // 检查偏移量是否超出ARM64立即数范围
                    if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                        const int TEMP_BASE_REG = 16;

                        // 1. 计算新的基址：ADD x16, x29, #stackOffset
                        if (stackOffset >= -4095 && stackOffset <= 4095) {
                            if (stackOffset >= 0) {
                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                newInstructions.push_back(std::move(subInst));
                            }
                        } else {
                            auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                            movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                            newInstructions.push_back(std::move(movInst));

                            auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                            addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                        Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    } else {
                        ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                    }

                    newInstructions.push_back(std::move(ldrInst));

                    Utils::Debug::verbose("插入LDR: w" + std::to_string(TEMP_REG) +
                                        " <- [x29, #" + std::to_string(stackOffset) + "]");
                }
            }

            // 复制并修改原始指令，将溢出寄存器替换为临时寄存器
            auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
            for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                ARMOperand op = armInst->getOperand(i);

                if (op.isVirtualRegister()) {
                    int vreg = op.getValue();
                    if (currentFunc->spilledRegs.count(vreg) > 0) {
                        // 替换为临时寄存器
                        op = ARMOperand::createRegister(TEMP_REG, false, op.getRegType());
                        Utils::Debug::verbose("替换溢出寄存器: vreg" + std::to_string(vreg) +
                                            " -> w" + std::to_string(TEMP_REG));
                    }
                }
                // 处理内存操作数中的虚拟寄存器基址
                else if (op.isMemory()) {
                    int baseReg = op.getValue();
                    if (baseReg >= 100 && currentFunc->spilledRegs.count(baseReg) > 0) {
                        // 内存操作数中的基址寄存器也被溢出了，需要替换为临时寄存器
                        op = ARMOperand::createMemory(TEMP_REG, op.getOffset());
                        Utils::Debug::verbose("替换内存操作数中的溢出基址寄存器: vreg" + std::to_string(baseReg) +
                                            " -> x" + std::to_string(TEMP_REG));
                    }
                }

                newInst->addOperand(op);
            }
            newInst->setCondition(armInst->getCondition());
            newInstructions.push_back(std::move(newInst));

            // 为溢出寄存器的定义插入STR指令
            for (int spilledVReg : spilledDefs) {
                int stackOffset = func->getSpillSlot(spilledVReg);
                if (stackOffset != -1) {
                    auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                    // 根据溢出寄存器的原始类型确定存储的寄存器类型
                    MIR::VRegType spilledRegType = getVRegType(spilledVReg);
                    ARMRegType storeRegType = (spilledRegType == MIR::VRegType::Float) ? ARMRegType::FLOAT : ARMRegType::ADDR;
                    strInst->addOperand(ARMOperand::createRegister(TEMP_REG, false, storeRegType));

                    // 检查偏移量是否超出ARM64立即数范围
                    if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                        const int TEMP_BASE_REG = 16;

                        // 1. 计算新的基址：ADD x16, x29, #stackOffset
                        if (stackOffset >= -4095 && stackOffset <= 4095) {
                            if (stackOffset >= 0) {
                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                newInstructions.push_back(std::move(subInst));
                            }
                        } else {
                            auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                            movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                            newInstructions.push_back(std::move(movInst));

                            auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                            addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                        Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    } else {
                        strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                    }

                    newInstructions.push_back(std::move(strInst));

                    Utils::Debug::verbose("插入STR: w" + std::to_string(TEMP_REG) +
                                        " -> [x29, #" + std::to_string(stackOffset) + "]");
                }
            }
        }

        // 替换基本块中的指令
        bb->instructions.swap(newInstructions);
    }

    Utils::Debug::debug("溢出寄存器处理完成");
}

void ARMRegisterAllocator::insertCallerSavedPreservationCode(ARMFunction* func) {
    Utils::Debug::debug("开始处理跨函数调用存活的caller-saved寄存器");

    // 收集被分配给caller-saved寄存器的跨函数调用存活变量
    std::map<int, ::ARM::Register> crossCallCallerSavedRegs;

    for (const auto& [vreg, physReg] : colorMapping) {
        bool isCrossCall = isCrossCallLive(vreg);
        int regNum = static_cast<int>(physReg);



        if (isCrossCall) {
            // 检查是否为caller-saved寄存器 (X0-X18对应0-18)
            if (regNum >= 0 && regNum <= 18) {
                crossCallCallerSavedRegs[vreg] = physReg;
                Utils::Debug::debug("发现跨函数调用存活的caller-saved寄存器: vreg" + std::to_string(vreg) +
                                   " -> x" + std::to_string(regNum));
            }
        }
    }

    if (crossCallCallerSavedRegs.empty()) {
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
    int baseOffset = -112;  // 从溢出寄存器空间之后开始，避免冲突
    for (const auto& [vreg, physReg] : crossCallCallerSavedRegs) {
        regToStackOffset[vreg] = baseOffset;
        baseOffset -= 8;
        Utils::Debug::debug("为caller-saved寄存器vreg" + std::to_string(vreg) +
                           "分配栈槽偏移: " + std::to_string(regToStackOffset[vreg]) +
                           " (避免与溢出寄存器冲突)");
    }

    // 为每个基本块处理函数调用
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<std::unique_ptr<ARMInstruction>> newInstructions;

        for (auto& inst : bb->getInstructions()) {
            if (!inst) continue;

            ARMInstruction* armInst = static_cast<ARMInstruction*>(inst.get());

            // 检查是否为函数调用指令
            if (armInst->getType() == ::ARM::Opcode::BL) {
                // 获取函数调用的目标函数名
                std::string targetFunction = "";
                if (armInst->getNumOperands() > 0) {
                    const auto& targetOp = armInst->getOperand(0);
                    if (targetOp.isLabel()) {
                        targetFunction = targetOp.getLabel();
                    }
                }

                // 如果是已知的库函数，跳过寄存器保护，直接复制指令
                if (isKnownLibraryFunction(targetFunction)) {
                    Utils::Debug::verbose("跳过库函数 " + targetFunction + " 的寄存器保护");
                    // 直接复制函数调用指令，不进行寄存器保存/恢复
                    auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                        newInst->addOperand(armInst->getOperand(i));
                    }
                    newInst->setCondition(armInst->getCondition());
                    newInstructions.push_back(std::move(newInst));
                } else {
                    // 用户定义函数，需要完整的寄存器保护
                    Utils::Debug::verbose("为用户函数 " + targetFunction + " 进行寄存器保护");

                    // 在函数调用前保存caller-saved寄存器（跳过r0，因为它是参数寄存器）
                    for (const auto& [vreg, physReg] : crossCallCallerSavedRegs) {
                    int regNum = static_cast<int>(physReg);

                    // 跳过r0，因为它用于传递函数参数
                    if (regNum == 0) {
                        Utils::Debug::verbose("跳过保存r0（参数寄存器）");
                        continue;
                    }

                    int stackOffset = regToStackOffset[vreg]; // 使用固定的栈槽

                    // 保存寄存器到栈
                    auto strInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
                    strInst->addOperand(ARMOperand::createRegister(regNum, false, ARMRegType::INT));

                    // 检查偏移量是否超出ARM64立即数范围
                    if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                        const int TEMP_BASE_REG = 16;

                        // 1. 计算新的基址：ADD x16, x29, #stackOffset
                        if (stackOffset >= -4095 && stackOffset <= 4095) {
                            if (stackOffset >= 0) {
                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                newInstructions.push_back(std::move(subInst));
                            }
                        } else {
                            auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                            movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                            newInstructions.push_back(std::move(movInst));

                            auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                            addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        strInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                        Utils::Debug::info("[大偏移量处理] STR指令偏移量 " + std::to_string(stackOffset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    } else {
                        strInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                    }

                    newInstructions.push_back(std::move(strInst));

                    Utils::Debug::verbose("在函数调用前保存: x" + std::to_string(regNum) +
                                        " -> [x29, #" + std::to_string(stackOffset) + "]");
                }

                // 复制函数调用指令
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                    newInst->addOperand(armInst->getOperand(i));
                }
                newInst->setCondition(armInst->getCondition());
                newInstructions.push_back(std::move(newInst));

                // 在函数调用后恢复caller-saved寄存器（跳过r0，因为它包含返回值）
                for (const auto& [vreg, physReg] : crossCallCallerSavedRegs) {
                    int regNum = static_cast<int>(physReg);

                    // 跳过r0，因为它包含函数返回值
                    if (regNum == 0) {
                        Utils::Debug::verbose("跳过恢复r0（返回值寄存器）");
                        continue;
                    }

                    int stackOffset = regToStackOffset[vreg]; // 使用相同的固定栈槽

                    // 从栈恢复寄存器
                    auto ldrInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
                    ldrInst->addOperand(ARMOperand::createRegister(regNum, false, ARMRegType::INT));

                    // 检查偏移量是否超出ARM64立即数范围
                    if (stackOffset < -256 || stackOffset > 252 || (stackOffset % 4 != 0)) {
                        // 偏移量超出范围，需要分解为基址+偏移量
                        // 使用x16（IP0）作为临时寄存器，这是ARM64 ABI中专门为此类目的设计的寄存器
                        const int TEMP_BASE_REG = 16;

                        // 1. 计算新的基址：ADD x16, x29, #stackOffset
                        if (stackOffset >= -4095 && stackOffset <= 4095) {
                            if (stackOffset >= 0) {
                                auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                                addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                addInst->addOperand(ARMOperand::createImmediate(stackOffset));
                                newInstructions.push_back(std::move(addInst));
                            } else {
                                auto subInst = std::make_unique<ARMInstruction>(::ARM::Opcode::SUB);
                                subInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                                subInst->addOperand(ARMOperand::createImmediate(-stackOffset));
                                newInstructions.push_back(std::move(subInst));
                            }
                        } else {
                            auto movInst = std::make_unique<ARMInstruction>(::ARM::Opcode::MOV);
                            movInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            movInst->addOperand(ARMOperand::createImmediate(stackOffset));
                            newInstructions.push_back(std::move(movInst));

                            auto addInst = std::make_unique<ARMInstruction>(::ARM::Opcode::ADD);
                            addInst->addOperand(ARMOperand::createRegister(TEMP_BASE_REG, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(29, false, ARMRegType::ADDR));
                            addInst->addOperand(ARMOperand::createRegister(17, false, ARMRegType::ADDR));
                            newInstructions.push_back(std::move(addInst));
                        }

                        // 2. 使用新的基址寄存器，偏移量为0
                        ldrInst->addOperand(ARMOperand::createMemory(TEMP_BASE_REG, 0));

                        Utils::Debug::info("[大偏移量处理] LDR指令偏移量 " + std::to_string(stackOffset) +
                                         " 超出范围，分解为基址计算+零偏移访问");
                    } else {
                        ldrInst->addOperand(ARMOperand::createMemory(29, stackOffset));
                    }

                    newInstructions.push_back(std::move(ldrInst));

                    Utils::Debug::verbose("在函数调用后恢复: [x29, #" + std::to_string(stackOffset) +
                                        "] -> x" + std::to_string(regNum));
                }
                } // 结束用户函数的寄存器保护处理
            } else {
                // 非函数调用指令，直接复制
                auto newInst = std::make_unique<ARMInstruction>(armInst->getType());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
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

void ARMRegisterAllocator::addFunctionParameterInterferences(ARMFunction* func,
                                                           const Analysis::ARMLivenessInfo& livenessInfo) {
    Utils::Debug::verbose("添加函数参数的特殊干涉边");

    // 收集函数参数（通常是mir0, mir1, mir2等）
    std::set<int> functionParams;

    // 查找函数入口基本块中定义的参数
    auto& blocks = func->getBasicBlocks();
    if (!blocks.empty()) {
        ARMBasicBlock* entryBlock = blocks[0].get();
        const auto& entryInfo = livenessInfo.getBlockInfo(entryBlock);

        // 函数参数通常是mir0-mir9范围内的寄存器
        for (int def : entryInfo.defs) {
            if (def >= 10000 && def < 10010) { // mir0-mir9
                functionParams.insert(def);
            }
        }
    }

    if (functionParams.empty()) {
        Utils::Debug::verbose("未找到函数参数");
        return;
    }

    // 为每个函数参数找到最后使用的基本块
    std::map<int, ARMBasicBlock*> paramLastUseBlock;

    for (int param : functionParams) {
        ARMBasicBlock* lastUseBlock = nullptr;

        // 遍历所有基本块，找到参数的最后使用
        for (auto& bb : blocks) {
            ARMBasicBlock* block = bb.get();
            const auto& blockInfo = livenessInfo.getBlockInfo(block);

            if (blockInfo.uses.count(param) > 0) {
                lastUseBlock = block;
            }
        }

        if (lastUseBlock) {
            paramLastUseBlock[param] = lastUseBlock;
        }
    }

    // 对每个函数参数，添加与其生命周期内定义的所有变量的干涉边
    for (int param : functionParams) {
        if (paramLastUseBlock.find(param) == paramLastUseBlock.end()) {
            continue; // 参数未被使用
        }

        Utils::Debug::verbose("为参数 " + VRegPrinter::formatVReg(param) + " 添加特殊干涉边");

        // 遍历所有基本块，找到在参数生命周期内定义的变量
        for (auto& bb : blocks) {
            ARMBasicBlock* block = bb.get();
            const auto& blockInfo = livenessInfo.getBlockInfo(block);

            // 检查这个基本块是否在参数的生命周期内
            // 简化处理：如果基本块定义了任何变量，且参数在某个地方被使用，就添加干涉边
            for (int def : blockInfo.defs) {
                if (def >= 100 && def != param) { // 排除物理寄存器和参数自身
                    // 添加干涉边
                    addInterference(param, def);
                    Utils::Debug::verbose("添加函数参数干涉边: " + VRegPrinter::formatVReg(param) +
                                        " <-> " + VRegPrinter::formatVReg(def));
                }
            }
        }
    }
}

void ARMRegisterAllocator::addPhiInterferences(ARMFunction* func) {
    Utils::Debug::verbose("为phi指令的目标寄存器添加干涉边");

    // 收集每个基本块中的phi指令目标寄存器
    for (auto& bb : func->getBasicBlocks()) {
        std::vector<int> phiTargets;

        Utils::Debug::verbose("检查基本块 " + bb->getName() + " 中的move指令");

        // 查找基本块中的move指令（phi指令的实现）
        for (auto& inst : bb->getInstructions()) {
            if (inst->getType() == ARMInstrType::MOV) {
                // 直接检查操作数，不依赖于livenessAnalyzer
                if (inst->getNumOperands() >= 2) {
                    auto& dstOp = inst->getOperand(0);
                    auto& srcOp = inst->getOperand(1);

                    // 检查是否为虚拟寄存器到虚拟寄存器的move
                    if (dstOp.isVirtualRegister() && srcOp.isVirtualRegister()) {
                        int dst = dstOp.getValue();
                        int src = srcOp.getValue();

                        // 检查是否为phi指令的move（虚拟寄存器到虚拟寄存器）
                        if (dst >= 100 && src >= 100) {
                            phiTargets.push_back(dst);
                            Utils::Debug::verbose("发现phi目标寄存器: vreg" + std::to_string(dst) +
                                                " (来源: vreg" + std::to_string(src) + ")");
                        }
                    }
                }
            }
        }

        // 为同一基本块中的phi目标寄存器之间添加干涉边
        if (phiTargets.size() > 1) {
            Utils::Debug::verbose("在基本块 " + bb->getName() + " 中发现 " +
                                std::to_string(phiTargets.size()) + " 个phi目标寄存器");

            for (size_t i = 0; i < phiTargets.size(); ++i) {
                for (size_t j = i + 1; j < phiTargets.size(); ++j) {
                    int reg1 = phiTargets[i];
                    int reg2 = phiTargets[j];

                    // 添加干涉边
                    addInterference(reg1, reg2);
                    Utils::Debug::verbose("为phi目标寄存器添加干涉边: vreg" + std::to_string(reg1) +
                                        " <-> vreg" + std::to_string(reg2));
                }
            }
        }
    }
}



bool ARMRegisterAllocator::performFallbackAllocation(ARMFunction* func) {
    Utils::Debug::debug("开始执行fallback寄存器分配");

    // 收集所有虚拟寄存器
    std::set<int> intVRegs, fpVRegs;
    collectVirtualRegistersWithTypes(func, intVRegs, fpVRegs);

    // 为所有未分配的整数虚拟寄存器分配物理寄存器
    int nextRegIndex = 0;
    for (int vreg : intVRegs) {
        // 跳过已经分配的寄存器
        if (colorMapping.find(vreg) != colorMapping.end()) {
            continue;
        }

        // 跳过已经溢出的寄存器
        if (currentFunc->spilledRegs.count(vreg) > 0) {
            continue;
        }

        // 简单地顺序分配可用寄存器，不循环重复使用
        if (nextRegIndex < static_cast<int>(availableGPRegisters.size())) {
            ::ARM::Register physReg = availableGPRegisters[nextRegIndex];
            colorMapping[vreg] = physReg;
            Utils::Debug::debug("Fallback分配: vreg" + std::to_string(vreg) +
                               " -> " + std::to_string(static_cast<int>(physReg)));
            nextRegIndex++; // 不使用模运算，避免重复分配
        } else {
            // 如果没有足够的物理寄存器，将其标记为溢出
            Utils::Debug::debug("Fallback溢出: vreg" + std::to_string(vreg));
            handleSpill(func, vreg);
        }
    }

    // 为所有未分配的浮点虚拟寄存器分配物理寄存器
    int nextFPRegIndex = 0;
    for (int vreg : fpVRegs) {
        // 跳过已经分配的寄存器
        if (fpColorMapping.find(vreg) != fpColorMapping.end()) {
            continue;
        }

        // 跳过已经溢出的寄存器
        if (currentFunc->spilledRegs.count(vreg) > 0) {
            continue;
        }

        // 简单地顺序分配可用寄存器，不循环重复使用
        if (nextFPRegIndex < static_cast<int>(availableFPRegisters.size())) {
            ::ARM::Register physReg = availableFPRegisters[nextFPRegIndex];
            fpColorMapping[vreg] = physReg;
            Utils::Debug::debug("Fallback浮点分配: vreg" + std::to_string(vreg) +
                               " -> " + std::to_string(static_cast<int>(physReg)));
            nextFPRegIndex++; // 不使用模运算，避免重复分配
        } else {
            // 如果没有足够的物理寄存器，将其标记为溢出
            Utils::Debug::debug("Fallback浮点溢出: vreg" + std::to_string(vreg));
            handleSpill(func, vreg);
        }
    }

    Utils::Debug::debug("Fallback分配完成，整数映射: " + std::to_string(colorMapping.size()) +
                       ", 浮点映射: " + std::to_string(fpColorMapping.size()));

    return true;
}

} // namespace ARM
} // namespace Target
