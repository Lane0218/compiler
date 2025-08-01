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
    Utils::Debug::debug("Computing liveness information using standard basic block level analysis");

    // 清空先前的活跃分析数据
    liveIn.clear();
    liveOut.clear();

    // 基本块级别的活跃性信息
    std::map<ARMBasicBlock*, std::set<int>> bbLiveIn;
    std::map<ARMBasicBlock*, std::set<int>> bbLiveOut;
    std::map<ARMBasicBlock*, std::set<int>> bbUse;
    std::map<ARMBasicBlock*, std::set<int>> bbDef;

    // 第一步：计算每个基本块的Use和Def集合
    for (auto& bb : func->getBasicBlocks()) {
        std::set<int> use, def;

        // 正向遍历指令计算Use/Def
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            std::set<int> instDefs, instUses;
            computeDefUse(armInst, instDefs, instUses);

            // Use: 在本基本块中被使用但之前未被定义的变量
            for (int reg : instUses) {
                if (def.find(reg) == def.end()) {
                    use.insert(reg);
                }
            }

            // Def: 在本基本块中被定义的变量
            def.insert(instDefs.begin(), instDefs.end());
        }

        bbUse[bb.get()] = use;
        bbDef[bb.get()] = def;
        bbLiveIn[bb.get()] = std::set<int>();
        bbLiveOut[bb.get()] = std::set<int>();

        Utils::Debug::verbose("基本块 " + bb->getName() +
                           " Use: " + std::to_string(use.size()) +
                           " Def: " + std::to_string(def.size()));
    }

    // 第二步：使用工作列表算法计算LiveIn和LiveOut
    std::queue<ARMBasicBlock*> worklist;
    std::set<ARMBasicBlock*> inWorklist;

    // 初始化工作列表（所有基本块）
    for (auto& bb : func->getBasicBlocks()) {
        worklist.push(bb.get());
        inWorklist.insert(bb.get());
    }

    int iterationCount = 0;
    const int MAX_ITERATIONS = 50; // 标准算法通常很快收敛

    while (!worklist.empty() && iterationCount < MAX_ITERATIONS) {
        iterationCount++;
        ARMBasicBlock* bb = worklist.front();
        worklist.pop();
        inWorklist.erase(bb);

        // 计算LiveOut[B] = ∪(s∈succ[B]) LiveIn[s]
        std::set<int> newLiveOut;
        for (auto& succ : bb->getSuccessors()) {
            const auto& succLiveIn = bbLiveIn[succ];
            newLiveOut.insert(succLiveIn.begin(), succLiveIn.end());
        }

        // 计算LiveIn[B] = Use[B] ∪ (LiveOut[B] - Def[B])
        std::set<int> newLiveIn = bbUse[bb];
        std::set<int> temp;
        std::set_difference(newLiveOut.begin(), newLiveOut.end(),
                           bbDef[bb].begin(), bbDef[bb].end(),
                           std::inserter(temp, temp.begin()));
        newLiveIn.insert(temp.begin(), temp.end());

        // 如果LiveIn发生变化，将前驱加入工作列表
        if (newLiveIn != bbLiveIn[bb]) {
            bbLiveIn[bb] = newLiveIn;

            // 将前驱基本块加入工作列表
            for (auto& pred : bb->getPredecessors()) {
                if (inWorklist.find(pred) == inWorklist.end()) {
                    worklist.push(pred);
                    inWorklist.insert(pred);
                }
            }
        }

        bbLiveOut[bb] = newLiveOut;
    }

    Utils::Debug::debug("活跃性分析收敛，迭代次数: " + std::to_string(iterationCount));

    // 第三步：将基本块级别的活跃性信息传播到指令级别（用于干涉图构建）
    for (auto& bb : func->getBasicBlocks()) {
        if (bb->getInstructions().empty()) continue;

        std::set<int> currentLive = bbLiveOut[bb.get()];

        // 反向遍历指令，计算每条指令的LiveIn和LiveOut
        for (auto instIt = bb->getInstructions().rbegin(); instIt != bb->getInstructions().rend(); ++instIt) {
            auto& inst = *instIt;
            auto armInst = static_cast<ARMInstruction*>(inst.get());

            // 设置指令的LiveOut
            liveOut[inst.get()] = currentLive;

            // 计算指令的LiveIn
            std::set<int> defs, uses;
            computeDefUse(armInst, defs, uses);

            std::set<int> instLiveIn = currentLive;
            for (int def : defs) {
                instLiveIn.erase(def);
            }
            instLiveIn.insert(uses.begin(), uses.end());

            liveIn[inst.get()] = instLiveIn;
            currentLive = instLiveIn;
        }
    }

    // 输出活跃性分析统计信息
    Utils::Debug::debug("=============== 活跃性分析结果统计 ===============");
    for (auto& bb : func->getBasicBlocks()) {
        Utils::Debug::verbose("基本块 " + bb->getName() +
                           " LiveIn: " + std::to_string(bbLiveIn[bb.get()].size()) +
                           " LiveOut: " + std::to_string(bbLiveOut[bb.get()].size()));
    }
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
                    if (op.isAllocatedRegister() || 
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
    Utils::Debug::debug("Building interference graph using standard algorithm");

    // 清空干涉图
    interferenceGraph.clear();

    // 收集所有虚拟寄存器并初始化干涉图节点
    std::set<int> allVirtualRegs;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            std::set<int> defs, uses;
            computeDefUse(armInst, defs, uses);
            allVirtualRegs.insert(defs.begin(), defs.end());
            allVirtualRegs.insert(uses.begin(), uses.end());
        }
    }

    for (int vreg : allVirtualRegs) {
        interferenceGraph[vreg] = std::set<int>();
    }

    // 标准干涉图构建：遍历所有指令，应用标准规则
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            addStandardInterferences(armInst);
        }
    }

    // 打印干涉图统计信息
    Utils::Debug::debug("干涉图构建完成，共 " + std::to_string(interferenceGraph.size()) + " 个节点");
    for (const auto& [vreg, neighbors] : interferenceGraph) {
        if (!neighbors.empty()) {
            Utils::Debug::verbose("v" + std::to_string(vreg - 100) + " 冲突: " +
                               std::to_string(neighbors.size()) + " 个节点");
        }
    }
}

void ARMRegisterAllocator::addStandardInterferences(ARMInstruction* inst) {
    std::set<int> defs, uses;
    computeDefUse(inst, defs, uses);

    // 获取指令的活跃性信息
    const auto& liveOut = this->liveOut[inst];

    // 标准规则：每个被定义的变量与LiveOut中的所有变量冲突
    for (int def : defs) {
        for (int live : liveOut) {
            if (def != live) {
                // Move指令优化：源和目标可以共享寄存器
                if (isCoalescableMove(inst, def, live)) {
                    continue;
                }
                addInterference(def, live);
            }
        }

        // 同一指令中定义的变量互相冲突
        for (int otherDef : defs) {
            if (def != otherDef) {
                addInterference(def, otherDef);
            }
        }
    }
}

bool ARMRegisterAllocator::isCoalescableMove(ARMInstruction* inst, int def, int use) {
    // 检查是否为可合并的Move指令
    if (inst->getType() != ::ARM::Opcode::MOV) {
        return false;
    }

    std::set<int> defs, uses;
    computeDefUse(inst, defs, uses);

    // 简单的Move指令：一个定义，一个使用
    return (defs.size() == 1 && uses.size() == 1 &&
            defs.count(def) && uses.count(use));
}

void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    if (vreg1 >= 100 && vreg2 >= 100) { // 只处理虚拟寄存器
        interferenceGraph[vreg1].insert(vreg2);
        interferenceGraph[vreg2].insert(vreg1);
    }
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
