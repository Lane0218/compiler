/**
 * @file ARMRegisterAllocator.cpp
 * @brief ARM寄存器分配器实现
 */
#include "ARMRegisterAllocator.h"
#include "ARM.h"
#include "ARMRegisterInfo.h"
#include "ARMInstruction.h"
#include "Debug.h"
#include <algorithm>
#include <cassert>
#include <queue>
#include <stack>

namespace Target {
namespace ARM {

// 使用ARM::Register类型
using Register = ::ARM::Register;
using RegisterType = ::ARM::RegisterType;
using CallingConvention = ::ARM::CallingConvention;

ARMRegisterAllocator::ARMRegisterAllocator() 
    : allocAttempt(0), currentFunc(nullptr) {
    initAvailableRegisters();
}

bool ARMRegisterAllocator::runOnFunction(ARMFunction* func) {
    Utils::Debug::info("Running register allocator on function: " + func->getName());
    
    // 保存当前处理的函数引用，用于溢出处理
    currentFunc = func;
    
    // 重置状态
    interferenceGraph.clear();
    colorMapping.clear();
    spilledVRegs.clear();
    liveIn.clear();
    liveOut.clear();
    usedCalleeSavedRegs.clear();
    usedCallerSavedRegs.clear();
    allocAttempt = 0;
    
    // 初始化可用寄存器
    initAvailableRegisters();
    
    bool success = false;
    // 尝试最多3次，如果仍然失败，则报错
    while (!success && allocAttempt < 20) {
        allocAttempt++;
        Utils::Debug::verbose("Register allocation attempt #" + std::to_string(allocAttempt));
        
        // 1. 构建活跃性分析，计算每个程序点的活跃变量
        computeLiveness(func);
        
        // 2. 构建干涉图
        buildInterferenceGraph(func);
        
        // 3. 执行图着色
        success = colorGraph(func);
        
        if (!success) {
            // 图着色失败，需要处理溢出
            if (!spilledVRegs.empty()) {
                int spilledVReg = *spilledVRegs.begin();
                Utils::Debug::info("Spilling virtual register v" + std::to_string(spilledVReg));
                handleSpill(spilledVReg);
                // 在下一轮循环中重试
            } else {
                Utils::Debug::error("Register allocation failed, but no register to spill");
                return false;
            }
        }
    }
    
    if (!success) {
        Utils::Debug::info("Register allocation reached " + std::to_string(allocAttempt) + " attempts with spilling");
        return false;
    }
    
    // 打印最终的着色结果
    Utils::Debug::debug("图着色结果:");
    std::set<Register> usedRegs;
    for (const auto& [vreg, preg] : colorMapping) {
        Utils::Debug::info("  虚拟寄存器 v" + std::to_string(vreg - 100) + 
                         " -> " + ::ARM::RegisterInfo::getName(preg) + 
                         " (" + std::to_string(static_cast<int>(preg)) + ")");
        usedRegs.insert(preg);
        
        // 记录使用的被调用者保存寄存器
        if (calleeSavedRegs.find(preg) != calleeSavedRegs.end()) {
            usedCalleeSavedRegs.insert(preg);
        }
    }
    
    Utils::Debug::debug("使用的物理寄存器数量: " + std::to_string(usedRegs.size()));
    
    // 检查是否有未分配的虚拟寄存器
    std::set<int> allVregs;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
                for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                    const auto& op = armInst->getOperand(i);
                    // 只收集非alloca的寄存器操作数
                    if ((op.isRegister() || op.isMemory()) && op.getValue() >= 100 && 
                        !(op.isRegister() && op.isAlloca())) {
                        allVregs.insert(op.getValue());
                    }
                }
            }
    }
    
    // 检查是否有虚拟寄存器未被分配
    for (int vreg : allVregs) {
        if (colorMapping.find(vreg) == colorMapping.end()) {
            // 检查这个寄存器是否是alloca操作数
            bool isAllocaOperand = false;
            for (auto& bb : func->getBasicBlocks()) {
                for (auto& inst : bb->getInstructions()) {
                    auto armInst = static_cast<ARMInstruction*>(inst.get());
                    for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                        const auto& op = armInst->getOperand(i);
                        if (op.isRegister() && op.getValue() == vreg && op.isAlloca()) {
                            isAllocaOperand = true;
                            break;
                        }
                    }
                    if (isAllocaOperand) break;
                }
                if (isAllocaOperand) break;
            }

            if (!isAllocaOperand) {
                // 如果不是alloca操作数但未被分配，这表明图着色算法有问题
                Utils::Debug::error("虚拟寄存器 v" + std::to_string(vreg - 100) +
                                  " 未被图着色算法分配，这表明算法存在bug");
                return false;
            } else {
                Utils::Debug::info("跳过分配: 虚拟寄存器 v" + std::to_string(vreg - 100) +
                                " 是alloca操作数，不需要分配物理寄存器");
            }
        }
    }
    
    // 用物理寄存器替换所有指令中的虚拟寄存器
    Utils::Debug::debug("替换虚拟寄存器为物理寄存器");
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            
            // 调用指令的替换方法
            armInst->replaceVirtualRegisters(colorMapping);
        }
    }
    
    // 再次验证整个函数中是否还有未替换的虚拟寄存器
    Utils::Debug::debug("验证虚拟寄存器替换结果");
    bool hasUnreplacedVreg = false;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                const auto& op = armInst->getOperand(i);
                if ((op.isRegister() || op.isMemory()) && op.getValue() >= 100) {
                    hasUnreplacedVreg = true;
                    Utils::Debug::error("发现未替换的虚拟寄存器: v" + std::to_string(op.getValue() - 100));
                }
            }
        }
    }
    
    if (!hasUnreplacedVreg) {
        Utils::Debug::debug("所有虚拟寄存器已成功替换");
    } else {
        // 尝试再次替换所有虚拟寄存器，确保不遗漏任何寄存器
        Utils::Debug::warn("尝试再次替换未分配的虚拟寄存器");
        for (auto& bb : func->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                auto armInst = static_cast<ARMInstruction*>(inst.get());
                armInst->replaceVirtualRegisters(colorMapping);
            }
        }
    }
    
    // 插入保存和恢复被调用者保存寄存器的代码
    insertCalleeSavedRegisterCode(func);
    for(auto reg=usedCallerSavedRegs.begin();reg!=usedCallerSavedRegs.end();++reg)
    {
        func->usedCallersaved.insert(*reg);
    }
    
    Utils::Debug::info("Register allocation completed successfully");
    return true;
}

void ARMRegisterAllocator::computeLiveness(ARMFunction* func) {
    Utils::Debug::debug("Computing liveness information");
    
    // 清空先前的活跃分析数据
    liveIn.clear();
    liveOut.clear();
    std::set<int> specialPhysicalRegs = {19, 20, 29};

    // 初始化活跃信息
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            liveIn[inst.get()] = std::set<int>();
            liveOut[inst.get()] = std::set<int>();
        }
    }
    
    // 活跃性分析的迭代算法 - 修复临时变量跨基本块传播问题
    bool changed = true;
    int iterationCount = 0;
    const int MAX_ITERATIONS = 200; // 增加最大迭代次数，确保嵌套循环收敛

    while (changed && iterationCount < MAX_ITERATIONS) {
        changed = false;
        iterationCount++;

        Utils::Debug::verbose("活跃性分析迭代 " + std::to_string(iterationCount));

        // 反向遍历所有基本块
        for (auto bbIt = func->getBasicBlocks().rbegin(); bbIt != func->getBasicBlocks().rend(); ++bbIt) {
            auto& bb = *bbIt;

            // 如果基本块为空，跳过
            if (bb->getInstructions().empty()) {
                continue;
            }

            // 计算基本块出口的活跃变量集合 (所有后继基本块入口的并集)
            std::set<int> blockLiveOut;
            for (auto& succ : bb->getSuccessors()) {
                if (!succ->getInstructions().empty()) {
                    auto& firstInst = succ->getInstructions().front();
                    blockLiveOut.insert(liveIn[firstInst.get()].begin(), liveIn[firstInst.get()].end());
                }
            }

            // 保留基本的循环处理，但移除过度的活跃性传播
            std::string bbName = bb->getName();

            // 对于while条件块，适度考虑循环体内的活跃变量
            if (bbName.find("while.cond") != std::string::npos) {
                // 获取循环层级
                std::string loopPrefix = bbName.substr(0, bbName.find(".cond"));

                // 只收集直接相关的循环体基本块的活跃变量
                for (auto& otherBB : func->getBasicBlocks()) {
                    std::string otherName = otherBB->getName();
                    if (otherName.find(loopPrefix + ".body") != std::string::npos) {
                        if (!otherBB->getInstructions().empty()) {
                            auto& lastInst = otherBB->getInstructions().back();
                            blockLiveOut.insert(liveOut[lastInst.get()].begin(), liveOut[lastInst.get()].end());
                        }
                    }
                }
            }


            
            // 反向遍历基本块中的指令
            std::set<int> currentLive = blockLiveOut;  // 当前活跃变量集合
            
            for (auto instIt = bb->getInstructions().rbegin(); instIt != bb->getInstructions().rend(); ++instIt) {
                auto& inst = *instIt;
                auto armInst = static_cast<ARMInstruction*>(inst.get());
                
                // 获取指令的定义和使用集合
                std::set<int> defs, uses;
                computeDefUse(armInst, defs, uses);
                
                // 保存旧的活跃出口，用于检测变化
                std::set<int> oldLiveOut = liveOut[inst.get()];
                liveOut[inst.get()] = currentLive;
                
                // 如果活跃出口有变化，标记为需要继续迭代
                if (oldLiveOut != liveOut[inst.get()]) {
                    changed = true;
                }
                
                // 计算活跃入口: (liveOut - def) U use
                std::set<int> newLiveIn = liveOut[inst.get()];
                for (int def : defs) {
                    newLiveIn.erase(def);
                }
                newLiveIn.insert(uses.begin(), uses.end());
                
                // 保存旧的活跃入口，用于检测变化
                std::set<int> oldLiveIn = liveIn[inst.get()];
                liveIn[inst.get()] = newLiveIn;
                
                // 如果活跃入口有变化，标记为需要继续迭代
                if (oldLiveIn != liveIn[inst.get()]) {
                    changed = true;
                }
                
                // 更新当前活跃变量集合，用于下一条指令
                currentLive = newLiveIn;
                
                // 调试输出
                if (Utils::Debug::getDebugLevel() >= Utils::DebugLevel::VERBOSE) {
                    // 输出指令信息
                    Utils::Debug::verbose("  指令类型: " + std::to_string(static_cast<int>(armInst->getType())));
                    
                    // 输出def和use
                    std::string defStr, useStr;
                    for (int def : defs) {
                        if (!defStr.empty()) defStr += ", ";
                        defStr += "v" + std::to_string(def - 100);
                    }
                    for (int use : uses) {
                        if (!useStr.empty()) useStr += ", ";
                        useStr += "v" + std::to_string(use - 100);
                    }
                    
                    Utils::Debug::verbose("  定义: " + (defStr.empty() ? "无" : defStr));
                    Utils::Debug::verbose("  使用: " + (useStr.empty() ? "无" : useStr));
                    
                    // 输出活跃入口和出口
                    std::string liveInStr, liveOutStr;
                    for (int reg : liveIn[inst.get()]) {
                        if (!liveInStr.empty()) liveInStr += ", ";
                        liveInStr += (reg >= 100? "v" + std::to_string(reg - 100) : "x" + std::to_string(reg));
                    }
                    for (int reg : liveOut[inst.get()]) {
                        if (!liveOutStr.empty()) liveOutStr += ", ";
                        liveOutStr += (reg >= 100? "v" + std::to_string(reg - 100) : "x" + std::to_string(reg));
                    }
                    
                    Utils::Debug::verbose("  活跃入口: " + (liveInStr.empty() ? "无" : liveInStr));
                    Utils::Debug::verbose("  活跃出口: " + (liveOutStr.empty() ? "无" : liveOutStr));
                }
            }
        }
        
        Utils::Debug::verbose("活跃性分析迭代 #" + std::to_string(iterationCount) + " 完成，状态: " + 
                           (changed ? "有变化" : "无变化"));
    }
    
    Utils::Debug::debug("活跃性分析完成，共迭代 " + std::to_string(iterationCount) + " 次");

    // 嵌套循环寄存器分配优化
    optimizeNestedLoopRegisterAllocation(func);

    // 输出每条指令的活跃信息统计
    Utils::Debug::debug("=============== 活跃性分析结果统计 ===============");
    int maxLiveIn = 0;
    int maxLiveOut = 0;
    ARMInstruction* maxLiveInInst = nullptr;
    ARMInstruction* maxLiveOutInst = nullptr;
    
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            int liveInSize = liveIn[inst.get()].size();
            int liveOutSize = liveOut[inst.get()].size();
            
            if (liveInSize > maxLiveIn) {
                maxLiveIn = liveInSize;
                maxLiveInInst = static_cast<ARMInstruction*>(inst.get());
            }
            
            if (liveOutSize > maxLiveOut) {
                maxLiveOut = liveOutSize;
                maxLiveOutInst = static_cast<ARMInstruction*>(inst.get());
            }
        }
    }
    
    Utils::Debug::debug("最大活跃入口变量数: " + std::to_string(maxLiveIn));
    if (maxLiveInInst) {
        std::string liveInStr = "";
        for (int reg : liveIn[maxLiveInInst]) {
            if (!liveInStr.empty()) liveInStr += ", ";
            liveInStr += "v" + std::to_string(reg - 100);
        }
        Utils::Debug::debug("最大活跃入口指令类型: " + std::to_string(static_cast<int>(maxLiveInInst->getType())));
        Utils::Debug::debug("活跃入口变量: " + liveInStr);
    }
    
    Utils::Debug::debug("最大活跃出口变量数: " + std::to_string(maxLiveOut));
    if (maxLiveOutInst) {
        std::string liveOutStr = "";
        for (int reg : liveOut[maxLiveOutInst]) {
            if (!liveOutStr.empty()) liveOutStr += ", ";
            liveOutStr += "v" + std::to_string(reg - 100);
        }
        Utils::Debug::debug("最大活跃出口指令类型: " + std::to_string(static_cast<int>(maxLiveOutInst->getType())));
        Utils::Debug::debug("活跃出口变量: " + liveOutStr);
    }
    Utils::Debug::debug("===============================================");
}


void ARMRegisterAllocator::computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses) {
    // 清空集合
    defs.clear();
    uses.clear();
    
    // 需要跟踪的特殊物理寄存器列表 (x19, x20, x29等)
    std::set<int> specialPhysicalRegs = {};
    
    // 获取指令类型
    ::ARM::Opcode type = inst->getType();
    
    // 根据指令类型判断def和use
    switch (type) {
        // 内存加载指令：第一个操作数是定义，其他是使用
        case ::ARM::Opcode::LDR:
        case ::ARM::Opcode::FMOV:
        case ::ARM::Opcode::FCVT:
        case ::ARM::Opcode::FCVTZS:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs.insert(regNum);
                    }
                }
            }
            // 其余操作数都是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses.insert(baseReg);
                    }
                }
            }
            break;
        
        // 内存存储指令：所有操作数都是使用
        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses.insert(baseReg);
                    }
                }
            }
            break;
        
        // 比较指令：所有操作数都是使用
        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
            }
            break;
        
        // 分支指令：所有操作数都是使用
        case ::ARM::Opcode::B:
        case ::ARM::Opcode::BCOND:
        case ::ARM::Opcode::BL:
        case ::ARM::Opcode::CBZ:
        case ::ARM::Opcode::CBNZ:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
            }
            break;
        
        // 返回指令：可能有一个返回值寄存器作为使用
        case ::ARM::Opcode::RET:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
            }
            break;
        
        // 算术运算指令和逻辑运算指令：第一个操作数通常是定义，其他是使用
        case ::ARM::Opcode::ADD:
        case ::ARM::Opcode::SUB:
        case ::ARM::Opcode::MUL:
        case ::ARM::Opcode::SDIV:
        case ::ARM::Opcode::FADD:
        case ::ARM::Opcode::FSUB:
        case ::ARM::Opcode::FMUL:
        case ::ARM::Opcode::FDIV:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs.insert(regNum);
                    }
                }
            }
            // 其余操作数都是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
            }
            break;
        
        // 移动指令：第一个操作数是定义，第二个是使用
        case ::ARM::Opcode::MOV:
        case ::ARM::Opcode::MOVZ:
        case ::ARM::Opcode::MOVK:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        defs.insert(regNum);
                    }
                }
            }
            if (inst->getNumOperands() > 1) {
                const auto& op = inst->getOperand(1);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        uses.insert(regNum);
                    }
                }
            }
            break;
        
        // 所有其他指令：默认处理方式
        default:
            // 安全的默认处理：假设第一个寄存器操作数是def，其余是use
            bool foundDef = false;
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                // 跳过被标记为alloca的操作数
                if (op.isRegister() && !op.isAlloca()) {
                    int regNum = static_cast<int>(op.getValue());
                    if (op.isVirtualRegister() || 
                        (regNum >= 0 && regNum < 100 && specialPhysicalRegs.count(regNum) > 0)) {
                        if (!foundDef) {
                            defs.insert(regNum);
                            foundDef = true;
                        } else {
                            uses.insert(regNum);
                        }
                    }
                }
                // 检查内存操作数中的基址寄存器
                else if (op.isMemory()) {
                    int baseReg = static_cast<int>(op.getValue());
                    if (baseReg >= 100 || 
                        (baseReg >= 0 && baseReg < 100 && specialPhysicalRegs.count(baseReg) > 0)) {
                        uses.insert(baseReg);
                    }
                }
            }
            
            // 如果指令没有操作数但有特殊def/use要求，可以在这里添加额外逻辑
            
            // 输出未知指令类型的警告
            Utils::Debug::warn("未知指令类型: " + std::to_string(static_cast<int>(type)) + 
                              " 在computeDefUse中");
            break;
    }
    
    // 新增：输出指令的def和use统计
    std::string defsStr = "";
    std::string usesStr = "";
    
    for (int def : defs) {
        if (!defsStr.empty()) defsStr += ", ";
        if (def >= 100) {
            // 虚拟寄存器，以v前缀标识
            defsStr += "v" + std::to_string(def - 100);
        } else {
            // 物理寄存器，以x前缀标识
            defsStr += "x" + std::to_string(def);
        }
    }

    for (int use : uses) {
        if (!usesStr.empty()) usesStr += ", ";
        if (use >= 100) {
            // 虚拟寄存器，以v前缀标识
            usesStr += "v" + std::to_string(use - 100);
        } else {
            // 物理寄存器，以x前缀标识
            usesStr += "x" + std::to_string(use);
        }
    }
    
    if (Utils::Debug::getDebugLevel() >= Utils::DebugLevel::DEBUG) {
        Utils::Debug::debug("指令: " + inst->toString() + 
                          " def: [" + (defsStr.empty() ? "无" : defsStr) + "] " +
                          "use: [" + (usesStr.empty() ? "无" : usesStr) + "]");
    }
}

void ARMRegisterAllocator::buildInterferenceGraph(ARMFunction* func) {
    Utils::Debug::debug("Building interference graph");
    
    // 清空上次构建的图
    interferenceGraph.clear();
    
    // 收集所有虚拟寄存器
    std::set<int> allVirtualRegs;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            
            // 获取指令的定义和使用集合
            std::set<int> defs, uses;
            computeDefUse(armInst, defs, uses);
            
            // 添加所有虚拟寄存器
            allVirtualRegs.insert(defs.begin(), defs.end());
            allVirtualRegs.insert(uses.begin(), uses.end());
        }
    }
    
    // 为所有虚拟寄存器创建节点
    for (int vreg : allVirtualRegs) {
        interferenceGraph[vreg] = std::set<int>();
    }
    
    // 基于活跃性分析结果构建干涉图
    for (auto& bb : func->getBasicBlocks()) {
        // 反向遍历基本块中的指令
        for (auto instIt = bb->getInstructions().rbegin(); instIt != bb->getInstructions().rend(); ++instIt) {
            auto& inst = *instIt;
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            
            // 获取指令的定义和使用集合
            std::set<int> defs, uses;
            computeDefUse(armInst, defs, uses);
            
            // 获取指令的活跃出口和活跃入口
            const auto& liveOut = this->liveOut[inst.get()];
            const auto& liveIn = this->liveIn[inst.get()];

            // 对于每个被定义的寄存器，它与所有活跃出口中的寄存器冲突
            for (int def : defs) {
                for (int live : liveOut) {
                    if (def != live) { // 寄存器不与自身冲突
                        addInterference(def, live);
                        Utils::Debug::verbose("添加干涉边(定义与活跃出口): v" + std::to_string(def - 100) +
                                         " <-> v" + std::to_string(live - 100));
                    }
                }

                // 同一条指令中定义的寄存器之间也互相冲突
                for (int otherDef : defs) {
                    if (def != otherDef) {
                        addInterference(def, otherDef);
                        Utils::Debug::verbose("添加干涉边(同指令定义): v" + std::to_string(def - 100) +
                                         " <-> v" + std::to_string(otherDef - 100));
                    }
                }

                // 修复：定义的寄存器也与活跃入口中的寄存器冲突（除了它自己使用的）
                for (int live : liveIn) {
                    if (def != live && uses.find(live) == uses.end()) {
                        addInterference(def, live);
                        Utils::Debug::verbose("添加干涉边(定义与活跃入口): v" + std::to_string(def - 100) +
                                         " <-> v" + std::to_string(live - 100));
                    }
                }
            }

            // 修复：活跃入口中同时活跃的寄存器之间也应该互相冲突
            // 这是干涉图构建的关键规则，确保在指令执行前同时活跃的寄存器不会被分配到同一物理寄存器
            std::vector<int> liveInVec(liveIn.begin(), liveIn.end());
            for (size_t i = 0; i < liveInVec.size(); ++i) {
                for (size_t j = i + 1; j < liveInVec.size(); ++j) {
                    int reg1 = liveInVec[i];
                    int reg2 = liveInVec[j];
                    addInterference(reg1, reg2);
                    Utils::Debug::verbose("添加干涉边(活跃入口同时活跃): v" + std::to_string(reg1 - 100) +
                                     " <-> v" + std::to_string(reg2 - 100));
                }
            }

            // 修复：活跃出口中同时活跃的寄存器之间也应该互相冲突
            // 这是干涉图构建的关键规则，确保在指令执行后同时活跃的寄存器不会被分配到同一物理寄存器
            std::vector<int> liveOutVec(liveOut.begin(), liveOut.end());
            for (size_t i = 0; i < liveOutVec.size(); ++i) {
                for (size_t j = i + 1; j < liveOutVec.size(); ++j) {
                    int reg1 = liveOutVec[i];
                    int reg2 = liveOutVec[j];
                    addInterference(reg1, reg2);
                    Utils::Debug::verbose("添加干涉边(活跃出口同时活跃): v" + std::to_string(reg1 - 100) +
                                     " <-> v" + std::to_string(reg2 - 100));
                }
            }
        }
    }

    // 修复：为长生存期临时变量添加与基本变量的干涉边
    // 这是专门处理临时变量寄存器分配问题的补丁
    addTemporaryVariableInterferences();

    // 注意：嵌套循环优化已在活跃性分析阶段完成，这里不需要重复处理

    // 打印干涉图信息
    Utils::Debug::debug("干涉图构建完成，节点和边的信息如下:");
    for (const auto& entry : interferenceGraph) {
        int vreg = entry.first;
        const auto& neighbors = entry.second;
        
        Utils::Debug::verbose("虚拟寄存器 v" + std::to_string(vreg - 100) + 
                           " 有 " + std::to_string(neighbors.size()) + 
                           " 个冲突节点");
        
        std::string neighborsStr = "";
        for (int neighbor : neighbors) {
            if (!neighborsStr.empty()) neighborsStr += ", ";
            neighborsStr += "v" + std::to_string(neighbor - 100);
        }
        
        if (!neighborsStr.empty()) {
            Utils::Debug::verbose("  冲突节点: " + neighborsStr);
        }
    }
}

void ARMRegisterAllocator::addTemporaryVariableInterferences() {
    // 识别基本变量（通常是v0-v3，对应程序中的基本变量）
    std::set<int> basicVariables;
    for (int i = 100; i <= 103; ++i) { // v0, v1, v2, v3
        if (interferenceGraph.find(i) != interferenceGraph.end()) {
            basicVariables.insert(i);
        }
    }

    // 识别临时变量（通常是v4及以上的虚拟寄存器）
    std::set<int> temporaryVariables;
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        if (vreg >= 104) { // v4及以上
            temporaryVariables.insert(vreg);
        }
    }

    // 为每个临时变量与所有基本变量添加干涉边
    // 这确保临时变量不会与基本变量共享物理寄存器
    for (int tempVar : temporaryVariables) {
        for (int basicVar : basicVariables) {
            // 检查是否已经存在干涉边
            if (interferenceGraph[tempVar].find(basicVar) == interferenceGraph[tempVar].end()) {
                addInterference(tempVar, basicVar);
                Utils::Debug::verbose("添加临时变量干涉边: v" + std::to_string(tempVar - 100) +
                                   " <-> v" + std::to_string(basicVar - 100));
            }
        }
    }

    Utils::Debug::debug("临时变量干涉边添加完成，处理了 " + std::to_string(temporaryVariables.size()) +
                       " 个临时变量和 " + std::to_string(basicVariables.size()) + " 个基本变量");
}

void ARMRegisterAllocator::optimizeNestedLoopRegisterAllocation(ARMFunction* func) {
    Utils::Debug::debug("开始系统性嵌套循环寄存器分配优化");

    // 1. 构建精确的控制流图
    auto cfg = buildControlFlowGraph(func);

    // 2. 计算基本块执行顺序
    computeExecutionOrder(cfg);

    // 3. 收集所有变量的精确生命周期信息
    auto preciseLifetimes = collectPreciseLifetimes(func, cfg);

    // 4. 系统性修复嵌套循环活跃性分析
    systematicNestedLoopLivenessFix(func, preciseLifetimes, cfg);

    // 5. 基于生命周期重叠构建系统性干涉边
    buildSystematicInterferences(preciseLifetimes);

    Utils::Debug::debug("系统性嵌套循环寄存器分配优化完成");
}

std::map<std::string, ARMRegisterAllocator::CFGNode>
ARMRegisterAllocator::buildControlFlowGraph(ARMFunction* func) {
    std::map<std::string, CFGNode> cfg;

    // 1. 初始化所有基本块节点
    for (auto& bb : func->getBasicBlocks()) {
        std::string bbName = bb->getName();
        CFGNode node;
        node.blockName = bbName;
        node.executionOrder = -1; // 待计算
        node.nestingLevel = calculateNestingLevel(bbName);

        // 2. 构建后继关系
        for (auto& succ : bb->getSuccessors()) {
            node.successors.push_back(succ->getName());
        }

        cfg[bbName] = node;
    }

    // 3. 构建前驱关系
    for (auto& [blockName, node] : cfg) {
        for (const std::string& succName : node.successors) {
            if (cfg.find(succName) != cfg.end()) {
                cfg[succName].predecessors.push_back(blockName);
            }
        }
    }

    Utils::Debug::verbose("构建控制流图完成，包含 " + std::to_string(cfg.size()) + " 个基本块");
    return cfg;
}

void ARMRegisterAllocator::computeExecutionOrder(std::map<std::string, CFGNode>& cfg) {
    Utils::Debug::verbose("开始动态计算执行顺序");

    // 1. 收集所有循环层级
    std::set<int> loopLevels;
    for (const auto& [blockName, node] : cfg) {
        int level = extractLoopLevel(blockName);
        if (level >= 0) {
            loopLevels.insert(level);
        }
    }

    // 2. 动态构建执行顺序
    int order = 0;

    // 首先处理入口块
    assignOrderToMatchingBlocks(cfg, "entry", order);

    // 然后按层级处理嵌套循环
    for (int level : loopLevels) {
        // 条件块
        assignOrderToMatchingBlocks(cfg, "while.cond." + std::to_string(level), order);
        // 循环体块
        assignOrderToMatchingBlocks(cfg, "while.body." + std::to_string(level), order);
    }

    // 最后按逆序处理退出块（从最内层到最外层）
    std::vector<int> reversedLevels(loopLevels.rbegin(), loopLevels.rend());
    for (int level : reversedLevels) {
        assignOrderToMatchingBlocks(cfg, "while.exit." + std::to_string(level), order);
    }

    // 处理其他未分配的块
    for (auto& [blockName, node] : cfg) {
        if (node.executionOrder == -1) {
            node.executionOrder = order++;
            Utils::Debug::verbose("基本块 " + blockName + " 执行顺序: " + std::to_string(node.executionOrder));
        }
    }

    Utils::Debug::verbose("动态计算执行顺序完成，支持 " + std::to_string(loopLevels.size()) + " 层嵌套循环");
}

int ARMRegisterAllocator::calculateNestingLevel(const std::string& blockName) {
    // 动态计算基本块的嵌套层级深度
    int level = extractLoopLevel(blockName);
    return (level >= 0) ? level + 1 : 0; // 转换为嵌套深度（0表示非循环块）
}

int ARMRegisterAllocator::extractLoopLevel(const std::string& blockName) {
    // 从基本块名称中提取循环层级编号
    // 支持格式：while.cond.N, while.body.N, while.exit.N

    if (blockName.find("while.") == std::string::npos) {
        return -1; // 非循环块
    }

    // 查找最后一个点后的数字
    size_t lastDot = blockName.find_last_of('.');
    if (lastDot != std::string::npos && lastDot + 1 < blockName.length()) {
        try {
            std::string levelStr = blockName.substr(lastDot + 1);
            return std::stoi(levelStr);
        } catch (const std::exception&) {
            // 解析失败，可能是非标准格式
        }
    }

    return -1;
}

void ARMRegisterAllocator::assignOrderToMatchingBlocks(std::map<std::string, CFGNode>& cfg,
                                                      const std::string& pattern,
                                                      int& order) {
    // 为匹配指定模式的基本块分配执行顺序
    for (auto& [blockName, node] : cfg) {
        if (blockName.find(pattern) != std::string::npos && node.executionOrder == -1) {
            node.executionOrder = order++;
            Utils::Debug::verbose("基本块 " + blockName + " 执行顺序: " + std::to_string(node.executionOrder) +
                               " (模式: " + pattern + ")");
        }
    }
}

std::vector<ARMRegisterAllocator::PreciseLifetime>
ARMRegisterAllocator::collectPreciseLifetimes(ARMFunction* func,
                                             const std::map<std::string, CFGNode>& cfg) {
    std::vector<PreciseLifetime> preciseLifetimes;
    std::map<int, PreciseLifetime> varMap;

    // 收集所有变量的定义和使用信息
    for (auto& bb : func->getBasicBlocks()) {
        std::string bbName = bb->getName();
        auto cfgIt = cfg.find(bbName);
        if (cfgIt == cfg.end()) continue;

        int blockOrder = cfgIt->second.executionOrder;
        int nestingLevel = cfgIt->second.nestingLevel;

        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            std::set<int> defs, uses;
            computeDefUse(armInst, defs, uses);

            // 处理定义
            for (int def : defs) {
                if (def >= 100) { // 只处理虚拟寄存器
                    if (varMap.find(def) == varMap.end()) {
                        varMap[def] = {def, blockOrder, -1, {}, nestingLevel >= 2};
                    }
                    varMap[def].defOrder = blockOrder;
                    varMap[def].isNestedLoopVar = (nestingLevel >= 2);

                    Utils::Debug::verbose("变量 v" + std::to_string(def - 100) +
                                       " 定义在 " + bbName + " (顺序:" + std::to_string(blockOrder) +
                                       ", 层级:" + std::to_string(nestingLevel) + ")");
                }
            }

            // 处理使用
            for (int use : uses) {
                if (use >= 100 && varMap.find(use) != varMap.end()) {
                    varMap[use].useOrder = blockOrder;

                    Utils::Debug::verbose("变量 v" + std::to_string(use - 100) +
                                       " 使用在 " + bbName + " (顺序:" + std::to_string(blockOrder) + ")");
                }
            }
        }
    }

    // 转换为vector并计算生命周期路径
    for (auto& [var, lifetime] : varMap) {
        if (lifetime.useOrder != -1) { // 只处理有使用的变量
            // 计算从定义到使用的路径
            computeLifetimePath(lifetime, cfg);
            preciseLifetimes.push_back(lifetime);
        }
    }

    Utils::Debug::verbose("收集到 " + std::to_string(preciseLifetimes.size()) + " 个变量的精确生命周期信息");
    return preciseLifetimes;
}

void ARMRegisterAllocator::computeLifetimePath(PreciseLifetime& lifetime,
                                              const std::map<std::string, CFGNode>& cfg) {
    // 保守方案：如果定义和使用的执行顺序跨越多个基本块，
    // 则认为变量在中间的所有基本块中都是活跃的

    if (lifetime.defOrder < lifetime.useOrder) {
        for (const auto& [blockName, node] : cfg) {
            if (node.executionOrder > lifetime.defOrder &&
                node.executionOrder < lifetime.useOrder) {
                lifetime.livePath.push_back(blockName);
            }
        }
    }

    Utils::Debug::verbose("变量 v" + std::to_string(lifetime.virtualReg - 100) +
                       " 生命周期路径包含 " + std::to_string(lifetime.livePath.size()) + " 个基本块");
}

void ARMRegisterAllocator::systematicNestedLoopLivenessFix(ARMFunction* func,
                                                          const std::vector<PreciseLifetime>& lifetimes,
                                                          const std::map<std::string, CFGNode>& cfg) {
    Utils::Debug::debug("开始系统性嵌套循环活跃性修复");

    // 为所有跨基本块的嵌套循环变量修复活跃性
    for (const auto& lifetime : lifetimes) {
        if (lifetime.livePath.empty()) continue; // 跳过同基本块内的变量

        Utils::Debug::verbose("修复变量 v" + std::to_string(lifetime.virtualReg - 100) + " 的活跃性");

        // 在生命周期路径上的所有基本块中添加活跃性
        for (const std::string& pathBlock : lifetime.livePath) {
            auto bbIt = std::find_if(func->getBasicBlocks().begin(), func->getBasicBlocks().end(),
                                   [&pathBlock](const std::unique_ptr<ARMBasicBlock>& bb) {
                                       return bb->getName() == pathBlock;
                                   });

            if (bbIt != func->getBasicBlocks().end()) {
                auto& bb = *bbIt;

                // 在该基本块的所有指令中添加变量的活跃性
                for (auto& inst : bb->getInstructions()) {
                    liveIn[inst.get()].insert(lifetime.virtualReg);
                    liveOut[inst.get()].insert(lifetime.virtualReg);
                }

                Utils::Debug::verbose("  在基本块 " + pathBlock + " 中添加活跃性");
            }
        }
    }

    Utils::Debug::debug("系统性嵌套循环活跃性修复完成");
}

void ARMRegisterAllocator::buildSystematicInterferences(const std::vector<PreciseLifetime>& lifetimes) {
    Utils::Debug::debug("开始构建系统性干涉边");

    // 为所有生命周期重叠的变量对添加干涉边
    for (size_t i = 0; i < lifetimes.size(); ++i) {
        for (size_t j = i + 1; j < lifetimes.size(); ++j) {
            const auto& var1 = lifetimes[i];
            const auto& var2 = lifetimes[j];

            // 检查生命周期是否重叠
            if (hasLifetimeOverlap(var1, var2)) {
                addInterference(var1.virtualReg, var2.virtualReg);

                Utils::Debug::verbose("添加系统性干涉边: v" + std::to_string(var1.virtualReg - 100) +
                                   " <-> v" + std::to_string(var2.virtualReg - 100) +
                                   " (生命周期重叠)");
            }
        }
    }

    Utils::Debug::debug("系统性干涉边构建完成");
}

bool ARMRegisterAllocator::hasLifetimeOverlap(const PreciseLifetime& var1, const PreciseLifetime& var2) {
    // 检查两个变量的生命周期是否重叠
    // 生命周期重叠的条件：
    // 1. var1的定义在var2的使用之前，且var1的使用在var2的定义之后
    // 2. 或者反之

    bool overlap1 = (var1.defOrder <= var2.useOrder && var1.useOrder >= var2.defOrder);
    bool overlap2 = (var2.defOrder <= var1.useOrder && var2.useOrder >= var1.defOrder);

    // 特别处理嵌套循环变量：如果都是嵌套循环变量，更保守地认为它们可能重叠
    if (var1.isNestedLoopVar && var2.isNestedLoopVar) {
        return true;
    }

    return overlap1 || overlap2;
}

bool ARMRegisterAllocator::hasControlFlowPath(const std::string& fromBlock,
                                             const std::string& toBlock,
                                             ARMFunction* func) {
    // 实现基于基本块后继关系的路径查找
    // 使用广度优先搜索来确定是否存在从fromBlock到toBlock的控制流路径

    if (fromBlock == toBlock) {
        return true;
    }

    std::queue<std::string> queue;
    std::set<std::string> visited;

    queue.push(fromBlock);
    visited.insert(fromBlock);

    while (!queue.empty()) {
        std::string currentBlock = queue.front();
        queue.pop();

        // 查找当前基本块
        ARMBasicBlock* currentBB = nullptr;
        for (auto& bb : func->getBasicBlocks()) {
            if (bb->getName() == currentBlock) {
                currentBB = bb.get();
                break;
            }
        }

        if (!currentBB) {
            continue;
        }

        // 检查所有后继基本块
        for (auto& successor : currentBB->getSuccessors()) {
            std::string succName = successor->getName();

            if (succName == toBlock) {
                return true; // 找到路径
            }

            if (visited.find(succName) == visited.end()) {
                visited.insert(succName);
                queue.push(succName);

                // 防止在循环中无限搜索，限制搜索深度
                if (visited.size() > 20) {
                    Utils::Debug::verbose("控制流路径搜索达到深度限制");
                    return false;
                }
            }
        }
    }

    return false; // 未找到路径
}

void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    // 添加双向边
    interferenceGraph[vreg1].insert(vreg2);
    interferenceGraph[vreg2].insert(vreg1);
}

bool ARMRegisterAllocator::colorGraph(ARMFunction* func) {
    Utils::Debug::debug("Coloring the interference graph");
    
    // 清空溢出集合
    spilledVRegs.clear();
    
    // 清空上次的着色映射
    colorMapping.clear();
    
    // 记录各节点的度数
    std::map<int, int> nodeDegree;
    for (const auto& entry : interferenceGraph) {
        nodeDegree[entry.first] = entry.second.size();
    }
    
    // 构建工作列表（按度数从高到低排序）
    std::vector<int> workList;
    for (const auto& entry : nodeDegree) {
        workList.push_back(entry.first);
    }
    std::sort(workList.begin(), workList.end(),
              [&nodeDegree](int a, int b) { return nodeDegree[a] > nodeDegree[b]; });
    
    // 输出排序后的工作列表
    std::string workListStr = "";
    for (int vreg : workList) {
        if (!workListStr.empty()) workListStr += ", ";
        workListStr += "v" + std::to_string(vreg - 100) + "(" + std::to_string(nodeDegree[vreg]) + ")";
    }
    Utils::Debug::debug("工作列表(按度数排序): " + workListStr);
    
    // 使用贪婪着色算法
    for (int vreg : workList) {
        // 获取该节点的所有邻居已分配的物理寄存器
        std::set<Register> usedColors;
        for (int neighbor : interferenceGraph[vreg]) {
            if (colorMapping.find(neighbor) != colorMapping.end()) {
                usedColors.insert(colorMapping[neighbor]);
            }
        }
        
        // 寻找可用的物理寄存器
        Register selectedColor = Register::INVALID_REG;
        
        // 尝试分配适当的物理寄存器
        for (Register color : availableGPRegisters) {
            if (usedColors.find(color) == usedColors.end()) {
                selectedColor = color;
                break;
            }
        }
        
        // 如果找不到可用的物理寄存器，则需要溢出
        if (selectedColor == Register::INVALID_REG) {
            Utils::Debug::info("无法为虚拟寄存器 v" + std::to_string(vreg - 100) + 
                            " 分配颜色，需要溢出");
            for(int spillreg : workList)
            {
                if(func->spilledRegs.count(spillreg)==0&&spillreg!=29)
                {
                    spilledVRegs.insert(spillreg);
                    break;
                }
            }

            return false;
        }
        
        // 为虚拟寄存器分配物理寄存器
        colorMapping[vreg] = selectedColor;
        
        // 如果使用了被调用者保存的寄存器，记录下来
        if (calleeSavedRegs.find(selectedColor) != calleeSavedRegs.end()) {
            usedCalleeSavedRegs.insert(selectedColor);
        }
        if (callerSavedRegs.find(selectedColor) != callerSavedRegs.end()) {
            usedCallerSavedRegs.insert(selectedColor);
        }
        
        std::string regName = ::ARM::RegisterInfo::getName(selectedColor);
        Utils::Debug::verbose("虚拟寄存器 v" + std::to_string(vreg - 100) + 
                           " 被分配为物理寄存器 " + regName);
    }
    
    // 打印着色结果
    Utils::Debug::info("图着色成功完成，着色映射如下:");
    for (const auto& entry : colorMapping) {
        int vreg = entry.first;
        Register physReg = entry.second;
        std::string regName = ::ARM::RegisterInfo::getName(physReg);
        Utils::Debug::info("  虚拟寄存器 v" + std::to_string(vreg - 100) + 
                        " -> " + regName + 
                        " (" + std::to_string(static_cast<int>(physReg)) + ")");
    }
    
    std::set<Register> usedRegColors;
    for (const auto& entry : colorMapping) {
        usedRegColors.insert(entry.second);
    }
    
    Utils::Debug::debug("图着色完成，共使用 " + 
                      std::to_string(usedRegColors.size()) + " 个不同的物理寄存器");
    
    return true;
}

void ARMRegisterAllocator::handleSpill(int spilledVReg) {
    Utils::Debug::info("Handling spill for virtual register v" + std::to_string(spilledVReg));
    
    // 溢出处理逻辑
    // 1. 为溢出的寄存器分配栈空间
    // 2. 在每个使用点前插入加载指令
    // 3. 在每个定义点后插入存储指令
    
    // 记录溢出寄存器，供后续栈布局使用
    if (currentFunc && currentFunc->getParent()) {
        auto module = static_cast<ARMModule*>(currentFunc->getParent());
        int size=8;
        module->recordSpilledReg(currentFunc, spilledVReg, size); // 假设所有寄存器溢出使用8字节
        currentFunc->insertSpillInst(spilledVReg,size);
    }
    
    // 标记此虚拟寄存器已处理，实际处理将在下一次尝试中进行
    spilledVRegs.erase(spilledVReg);
}

void ARMRegisterAllocator::insertCalleeSavedRegisterCode(ARMFunction* func) {
    Utils::Debug::debug("Inserting callee-saved register code");
    
    // 如果没有使用被调用者保存寄存器，则不需要插入代码
    if (usedCalleeSavedRegs.empty()) {
        Utils::Debug::verbose("No callee-saved registers used");
        return;
    }
    
    // 获取函数的入口和出口基本块
    ARMBasicBlock* entryBB = func->getBasicBlocks().front().get();
    ARMBasicBlock* exitBB = nullptr;
    
    // 查找包含RET指令的出口基本块
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (static_cast<ARMInstruction*>(inst.get())->getType() == ::ARM::Opcode::RET) {
                exitBB = bb.get();
                break;
            }
        }
        if (exitBB) break;
    }
    
    if (!exitBB) {
        Utils::Debug::info("No exit block found for callee-saved register restoration");
        return;
    }
    
    // 计算保存寄存器所需的栈空间
    int registerSaveSpace = usedCalleeSavedRegs.size() * 8; // 每个寄存器8字节
    
    // 在入口插入保存寄存器的指令
    int offset = -1*currentFunc->currentStackSize;
    for (Register reg : usedCalleeSavedRegs) {
        auto saveInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
        saveInst->addOperand(ARMOperand::createRegister(static_cast<int>(reg)));
        saveInst->addOperand(ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), offset));
        
        // 插入到序言之后
        entryBB->insertInstAfterPrologue(std::move(saveInst));
        
        offset -= 8; // 移动到下一个寄存器位置
    }

    
    // 在出口插入恢复寄存器的指令(在返回指令之前)
    offset = -1*currentFunc->currentStackSize;
    for (Register reg : usedCalleeSavedRegs) {
        auto loadInst = std::make_unique<ARMInstruction>(::ARM::Opcode::LDR);
        loadInst->addOperand(ARMOperand::createRegister(static_cast<int>(reg)));
        loadInst->addOperand(ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), offset));
        
        // 查找返回指令并在其之前插入
        for (auto it = exitBB->getInstructions().begin(); it != exitBB->getInstructions().end(); ++it) {
            if (static_cast<ARMInstruction*>(it->get())->getType() == ::ARM::Opcode::RET) {
                exitBB->insertInstBefore(it, std::move(loadInst));
                break;
            }
        }
        
        offset -= 8;
    }
    currentFunc->currentStackSize=-1*offset;
    
    Utils::Debug::info("Inserted code for " + std::to_string(usedCalleeSavedRegs.size()) + 
                     " callee-saved registers");
}

void ARMRegisterAllocator::initAvailableRegisters() {
    // 清空之前的寄存器池
    availableGPRegisters.clear();
    availableFPRegisters.clear();
    
    // 初始化通用寄存器池
    // X0-X7：参数传递和返回值，调⽤者保存
    // X8：间接结果寄存器，通常⽤于系统调⽤号
    // X9-X15：临时寄存器，调⽤者保存
    // X16-X18：平台专⽤寄存器，不要在编译器中使⽤
    // X19-X28：局部变量寄存器，被调⽤者保存
    // X29(FP)：帧指针
    // X30(LR)：链接寄存器（返回地址）
    // SP：栈指针
    

    
    // 可用于分配的临时寄存器（调用者保存）
    for (int i = 9; i <= 15; i++) {
        availableGPRegisters.push_back(static_cast<::ARM::Register>(i));
    }
    
    // 添加x19-x28作为被调用者保存寄存器（适合局部变量）
    for (int i = 19; i <= 28; i++) {
        availableGPRegisters.push_back(static_cast<::ARM::Register>(i));
    }
    
    // 输出可用的物理寄存器列表
    std::string availableRegsStr = "";
    for (Register reg : availableGPRegisters) {
        if (!availableRegsStr.empty()) availableRegsStr += ", ";
        availableRegsStr += ::ARM::RegisterInfo::getName(reg);
    }
    Utils::Debug::debug("可用于分配的物理寄存器: " + availableRegsStr + 
                      " (共" + std::to_string(availableGPRegisters.size()) + "个)");
    
    // 初始化浮点寄存器池
    for (int i = 0; i <= 31; i++) {
        availableFPRegisters.push_back(static_cast<::ARM::Register>(
            static_cast<int>(::ARM::Register::V0) + i));
    }
    
    // 初始化被调用者保存的寄存器集合
    calleeSavedRegs.clear();
    for (int i = 19; i <= 28; i++) {
        calleeSavedRegs.insert(static_cast<::ARM::Register>(i));
    }
    callerSavedRegs.clear();
    for (int i = 9; i <= 15; i++) {
        callerSavedRegs.insert(static_cast<::ARM::Register>(i));
    }
}

int ARMRegisterAllocator::getNumColors() const {
    // 返回可用物理寄存器的数量（颜色数）
    return availableGPRegisters.size();
}

} // namespace ARM
} // namespace Target
