/**
 * @file ARMRegisterAllocator.cpp
 * @brief ARM寄存器分配器实现
 */
#include "target/arm/ARMRegisterAllocator.h"
#include "target/arm/ARM.h"
#include "target/arm/ARMRegisterInfo.h"
#include "target/arm/ARMInstruction.h"
#include "utils/Debug.h"
#include <algorithm>
#include <cassert>
#include <queue>
#include <stack>

namespace Target {
namespace ARM {

// 使用ARM::Register类型
using ::ARM::Register;
using ::ARM::RegisterType;
using ::ARM::CallingConvention;

ARMRegisterAllocator::ARMRegisterAllocator() 
    : allocAttempt(0) {
    initAvailableRegisters();
}

bool ARMRegisterAllocator::runOnFunction(ARMFunction* func) {
    Utils::Debug::info("Running register allocator on function: " + func->getName());
    
    // 清空上次分配的状态
    interferenceGraph.clear();
    colorMapping.clear();
    liveIn.clear();
    liveOut.clear();
    usedCalleeSavedRegs.clear();
    spilledVRegs.clear();
    
    // 重置尝试次数
    allocAttempt = 0;
    
    bool success = false;
    // 尝试最多3次，如果仍然失败，则报错
    while (!success && allocAttempt < 3) {
        allocAttempt++;
        Utils::Debug::verbose("Register allocation attempt #" + std::to_string(allocAttempt));
        
        // 1. 构建活跃性分析，计算每个程序点的活跃变量
        computeLiveness(func);
        
        // 2. 构建干涉图
        buildInterferenceGraph(func);
        
        // 3. 执行图着色
        success = colorGraph();
        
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
        Utils::Debug::error("Register allocation failed after " + std::to_string(allocAttempt) + " attempts");
        return false;
    }
    
    // 4. 根据着色结果分配寄存器
    allocateRegisters(func);
    
    // 5. 插入保存和恢复被调用者保存寄存器的代码
    insertCalleeSavedRegisterCode(func);
    
    Utils::Debug::info("Register allocation completed successfully");
    return true;
}

void ARMRegisterAllocator::computeLiveness(ARMFunction* func) {
    Utils::Debug::debug("Computing liveness information");
    
    // 清空上一次的活跃性信息
    liveIn.clear();
    liveOut.clear();
    
    // 初始化活跃性集合
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            liveIn[inst.get()] = std::set<int>();
            liveOut[inst.get()] = std::set<int>();
        }
    }
    
    // 迭代计算直到不再变化
    bool changed;
    int iterationCount = 0;
    const int MAX_ITERATIONS = 100; // 防止无限循环
    
    do {
        changed = false;
        iterationCount++;
        
        if (iterationCount > MAX_ITERATIONS) {
            Utils::Debug::warn("活跃性分析超过最大迭代次数，强制退出");
            break;
        }
        
        Utils::Debug::verbose("活跃性分析迭代 #" + std::to_string(iterationCount));
        
        // 反向遍历所有基本块
        for (auto bbIt = func->getBasicBlocks().rbegin(); bbIt != func->getBasicBlocks().rend(); ++bbIt) {
            auto bb = bbIt->get();
            
            Utils::Debug::verbose("处理基本块: " + bb->getName());
            
            // 反向遍历基本块中的指令
            for (auto instIt = bb->getInstructions().rbegin(); instIt != bb->getInstructions().rend(); ++instIt) {
                auto inst = instIt->get();
                auto armInst = static_cast<ARMInstruction*>(inst);
                
                // 计算当前指令的定义和使用
                std::set<int> defs, uses;
                computeDefUse(armInst, defs, uses);
                
                // 保存原来的活跃集合大小以检测变化
                size_t oldInSize = liveIn[inst].size();
                size_t oldOutSize = liveOut[inst].size();
                
                // 计算liveOut
                if (instIt == bb->getInstructions().rbegin()) {
                    // 如果是基本块的最后一条指令，需要包含所有后继基本块的第一条指令的liveIn
                    for (auto succ : bb->getSuccessors()) {
                        if (!succ->getInstructions().empty()) {
                            auto firstInst = succ->getInstructions().front().get();
                            const auto& succLiveIn = liveIn[firstInst];
                            liveOut[inst].insert(succLiveIn.begin(), succLiveIn.end());
                        }
                    }
                } else {
                    // 否则，liveOut等于下一条指令的liveIn
                    auto nextInst = std::prev(instIt)->get();
                    liveOut[inst] = liveIn[nextInst];
                }
                
                // 计算liveIn = uses ∪ (liveOut - defs)
                liveIn[inst] = uses;  // 首先包括当前指令使用的虚拟寄存器
                
                // 添加(liveOut - defs)部分
                for (int vreg : liveOut[inst]) {
                    if (defs.find(vreg) == defs.end()) {
                        liveIn[inst].insert(vreg);
                    }
                }
                
                // 检查是否有变化
                if (liveIn[inst].size() != oldInSize || liveOut[inst].size() != oldOutSize) {
                    changed = true;
                }
                
                // 如果开启了详细日志，输出指令的活跃信息
                if (Utils::Debug::getDebugLevel() >= Utils::DebugLevel::VERBOSE) {
                    std::string instStr = armInst->toString();
                    std::string defsStr = "";
                    std::string usesStr = "";
                    std::string liveInStr = "";
                    std::string liveOutStr = "";
                    
                    for (int def : defs) {
                        if (!defsStr.empty()) defsStr += ", ";
                        defsStr += "v" + std::to_string(def - 100);
                    }
                    
                    for (int use : uses) {
                        if (!usesStr.empty()) usesStr += ", ";
                        usesStr += "v" + std::to_string(use - 100);
                    }
                    
                    for (int reg : liveIn[inst]) {
                        if (!liveInStr.empty()) liveInStr += ", ";
                        liveInStr += "v" + std::to_string(reg - 100);
                    }
                    
                    for (int reg : liveOut[inst]) {
                        if (!liveOutStr.empty()) liveOutStr += ", ";
                        liveOutStr += "v" + std::to_string(reg - 100);
                    }
                    
                    Utils::Debug::verbose("指令: " + instStr);
                    Utils::Debug::verbose("  定义: " + (defsStr.empty() ? "无" : defsStr));
                    Utils::Debug::verbose("  使用: " + (usesStr.empty() ? "无" : usesStr));
                    Utils::Debug::verbose("  活跃入口: " + (liveInStr.empty() ? "无" : liveInStr));
                    Utils::Debug::verbose("  活跃出口: " + (liveOutStr.empty() ? "无" : liveOutStr));
                }
            }
        }
        
        Utils::Debug::verbose("活跃性分析迭代 #" + std::to_string(iterationCount) + " 完成，状态: " + 
                           (changed ? "有变化" : "无变化"));
        
    } while (changed);
    
    Utils::Debug::debug("活跃性分析完成，共迭代 " + std::to_string(iterationCount) + " 次");
}

void ARMRegisterAllocator::computeDefUse(ARMInstruction* inst, std::set<int>& defs, std::set<int>& uses) {
    // 清空集合
    defs.clear();
    uses.clear();
    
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
                if (op.isRegister() && op.isVirtualRegister()) {
                    defs.insert(static_cast<int>(op.getValue()));
                }
            }
            // 其余操作数都是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 内存存储指令：所有操作数都是使用
        case ::ARM::Opcode::STR:
        case ::ARM::Opcode::STP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 比较指令：所有操作数都是使用
        case ::ARM::Opcode::CMP:
        case ::ARM::Opcode::FCMP:
            for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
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
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 返回指令：可能有一个返回值寄存器作为使用
        case ::ARM::Opcode::RET:
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 标准算术和逻辑指令：第一个操作数是定义，其他是使用
        case ::ARM::Opcode::ADD:
        case ::ARM::Opcode::SUB:
        case ::ARM::Opcode::MUL:
        case ::ARM::Opcode::SDIV:
        case ::ARM::Opcode::MOV:
        case ::ARM::Opcode::MOVZ:
        case ::ARM::Opcode::MOVK:
        case ::ARM::Opcode::FADD:
        case ::ARM::Opcode::FSUB:
        case ::ARM::Opcode::FMUL:
        case ::ARM::Opcode::FDIV:
        case ::ARM::Opcode::FABS:
        case ::ARM::Opcode::FNEG:
            // 第一个操作数是定义
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && op.isVirtualRegister()) {
                    defs.insert(static_cast<int>(op.getValue()));
                }
            }
            // 其余操作数都是使用
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 对寄存器对操作的指令（如LDP）：前两个操作数是定义，其他是使用
        case ::ARM::Opcode::LDP:
            // 前两个操作数是定义
            for (size_t i = 0; i < std::min((size_t)2, inst->getNumOperands()); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    defs.insert(static_cast<int>(op.getValue()));
                }
            }
            // 其余操作数都是使用
            for (size_t i = 2; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
        
        // 对于其他未明确处理的指令类型，使用保守策略：
        // 如果是内存操作数，处理其基址寄存器
        default:
            // 第一个操作数通常是目标寄存器
            if (inst->getNumOperands() > 0) {
                const auto& op = inst->getOperand(0);
                if (op.isRegister() && op.isVirtualRegister()) {
                    defs.insert(static_cast<int>(op.getValue()));
                }
            }
            
            // 其余操作数通常是源操作数
            for (size_t i = 1; i < inst->getNumOperands(); ++i) {
                const auto& op = inst->getOperand(i);
                if (op.isRegister() && op.isVirtualRegister()) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
                // 处理内存操作数中的基址寄存器
                else if (op.isMemory() && op.getValue() >= 100) {
                    uses.insert(static_cast<int>(op.getValue()));
                }
            }
            break;
    }
    
    // 检查并记录内存操作数中的虚拟寄存器
    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
        const auto& op = inst->getOperand(i);
        if (op.isMemory()) {
            int baseReg = static_cast<int>(op.getValue());
            if (baseReg >= 100) { // 虚拟寄存器
                uses.insert(baseReg);
            }
        }
    }
}

void ARMRegisterAllocator::buildInterferenceGraph(ARMFunction* func) {
    Utils::Debug::debug("Building interference graph");
    
    // 清空上次构建的图
    interferenceGraph.clear();
    
    // 收集所有虚拟寄存器（从100开始的）
    std::set<int> allVirtualRegs;
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            
            // 检查所有操作数
            for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
                const auto& op = armInst->getOperand(i);
                if (op.isRegister() && op.getValue() >= 100) {
                    allVirtualRegs.insert(static_cast<int>(op.getValue()));
                }
                else if (op.isMemory() && op.getValue() >= 100) {
                    allVirtualRegs.insert(static_cast<int>(op.getValue()));
                }
            }
        }
    }
    
    // 为所有虚拟寄存器创建节点
    for (int vreg : allVirtualRegs) {
        interferenceGraph[vreg] = std::set<int>();
    }
    
    // 遍历所有基本块
    for (auto& bb : func->getBasicBlocks()) {
        // 计算基本块内活跃的变量
        std::set<int> liveOut;
        
        // 从后继基本块获取活跃入口变量
        for (auto succ : bb->getSuccessors()) {
            if (!succ->getInstructions().empty()) {
                const auto& firstInst = succ->getInstructions().front();
                const auto& succLiveIn = liveIn[firstInst.get()];
                liveOut.insert(succLiveIn.begin(), succLiveIn.end());
            }
        }
        
        // 反向遍历基本块中的所有指令
        for (auto instIt = bb->getInstructions().rbegin(); instIt != bb->getInstructions().rend(); ++instIt) {
            const auto& inst = *instIt;
            
            // 获取该指令定义和使用的寄存器
            std::set<int> defs, uses;
            computeDefUse(static_cast<ARMInstruction*>(inst.get()), defs, uses);
            
            // 为每个定义的寄存器添加干涉边到所有当前活跃的寄存器
            for (int def : defs) {
                for (int liveReg : liveOut) {
                    if (def != liveReg) {  // 寄存器不与自身干涉
                        addInterference(def, liveReg);
                        Utils::Debug::verbose("添加干涉边: v" + std::to_string(def - 100) + 
                                           " <-> v" + std::to_string(liveReg - 100));
                    }
                }
            }
            
            // 更新活跃集合：移除定义的寄存器，添加使用的寄存器
            for (int def : defs) {
                liveOut.erase(def);
            }
            for (int use : uses) {
                liveOut.insert(use);
            }
        }
    }
    
    // 打印干涉图信息
    for (const auto& entry : interferenceGraph) {
        int vreg = entry.first;
        const auto& neighbors = entry.second;
        
        Utils::Debug::verbose("虚拟寄存器 v" + std::to_string(vreg - 100) + 
                           " 有 " + std::to_string(neighbors.size()) + 
                           " 个冲突节点");
    }
    
    Utils::Debug::debug("Interference graph building completed");
}

void ARMRegisterAllocator::addInterference(int vreg1, int vreg2) {
    // 添加双向边
    interferenceGraph[vreg1].insert(vreg2);
    interferenceGraph[vreg2].insert(vreg1);
}

bool ARMRegisterAllocator::colorGraph() {
    Utils::Debug::debug("Coloring interference graph");
    
    // 清空溢出集合
    spilledVRegs.clear();
    
    // 清空上次的着色映射
    colorMapping.clear();
    
    // 保存原始的干涉图，用于着色阶段
    std::map<int, std::set<int>> originalGraph = interferenceGraph;
    
    // 优先队列中元素的比较函数，用于根据节点度数选择下一个要简化的节点
    auto degreeCompare = [this](int a, int b) {
        return interferenceGraph[a].size() > interferenceGraph[b].size();
    };
    
    // 初始化数据结构
    std::vector<int> vregs;  // 保存所有虚拟寄存器
    std::priority_queue<int, std::vector<int>, decltype(degreeCompare)> simplifyWorklist(degreeCompare);
    std::stack<int> simplifyStack;  // 存储简化顺序的栈
    
    // 收集所有虚拟寄存器
    for (const auto& entry : interferenceGraph) {
        vregs.push_back(entry.first);
    }
    
    Utils::Debug::verbose("开始图着色，共有 " + std::to_string(vregs.size()) + " 个虚拟寄存器");
    Utils::Debug::verbose("可用的物理寄存器数量: " + std::to_string(availableGPRegisters.size()));

    // 初始化简化工作列表
    for (int vreg : vregs) {
        simplifyWorklist.push(vreg);
    }
    
    // ===== 简化阶段 =====
    while (!simplifyWorklist.empty()) {
        // 选择度数最小的节点进行简化
        int node = simplifyWorklist.top();
        simplifyWorklist.pop();
        
        // 获取当前节点的度数
        int degree = interferenceGraph[node].size();
        Utils::Debug::verbose("简化节点 v" + std::to_string(node - 100) + 
                           " (度数: " + std::to_string(degree) + ")");
        
        // 将节点放入栈中，按照从顶到底的顺序表示着色顺序
        simplifyStack.push(node);
        
        // 记录该节点的邻居，以便后续更新度数
        std::set<int> neighbors = interferenceGraph[node];
        
        // 临时从图中移除节点及其边（只影响度数计算，不修改原始图结构）
        for (int neighbor : neighbors) {
            interferenceGraph[neighbor].erase(node);
        }
        interferenceGraph[node].clear();
    }
    
    // 为了调试，打印简化栈的大小
    Utils::Debug::verbose("简化完成，栈中有 " + std::to_string(simplifyStack.size()) + " 个节点");
    
    // ===== 着色阶段 =====
    while (!simplifyStack.empty()) {
        int node = simplifyStack.top();
        simplifyStack.pop();
        
        // 获取与当前节点相邻的已着色节点所使用的颜色
        std::set<Register> usedColors;
        
        // 使用原始图中的邻居信息，避免使用已被修改的图
        for (int adj : originalGraph[node]) {
            if (colorMapping.find(adj) != colorMapping.end()) {
                Register color = colorMapping[adj];
                usedColors.insert(color);
                Utils::Debug::verbose("邻居 v" + std::to_string(adj - 100) + 
                                   " 使用颜色 " + std::to_string(static_cast<int>(color)));
            }
        }
        
        // 选择一个未使用的颜色
        Register selectedColor = Register::INVALID_REG;
        for (Register color : availableGPRegisters) {
            if (usedColors.find(color) == usedColors.end()) {
                selectedColor = color;
                break;
            }
        }
        
        // 如果找不到可用颜色，则需要溢出
        if (selectedColor == Register::INVALID_REG) {
            Utils::Debug::info("无法为虚拟寄存器 v" + std::to_string(node - 100) + 
                            " 分配颜色，需要溢出");
            spilledVRegs.insert(node);
            return false;
        }
        
        // 为当前节点分配颜色
        colorMapping[node] = selectedColor;
        
        // 如果使用了被调用者保存的寄存器，记录下来
        if (calleeSavedRegs.find(selectedColor) != calleeSavedRegs.end()) {
            usedCalleeSavedRegs.insert(selectedColor);
        }
        
        std::string regName = ::ARM::RegisterInfo::getName(selectedColor);
        Utils::Debug::verbose("为虚拟寄存器 v" + std::to_string(node - 100) + 
                           " 分配物理寄存器 " + regName + 
                           " (" + std::to_string(static_cast<int>(selectedColor)) + ")");
    }
    
    // 打印着色结果
    Utils::Debug::info("图着色成功完成，着色映射如下:");
    for (const auto& entry : colorMapping) {
        int vreg = entry.first;
        Register physReg = entry.second;
        std::string regName = ::ARM::RegisterInfo::getName(physReg);
        Utils::Debug::info("  v" + std::to_string(vreg - 100) + 
                        " -> " + regName + 
                        " (" + std::to_string(static_cast<int>(physReg)) + ")");
    }
    
    return true;
}

void ARMRegisterAllocator::handleSpill(int spilledVReg) {
    Utils::Debug::info("Handling spill for virtual register v" + std::to_string(spilledVReg));
    
    // 实际的溢出处理逻辑
    // 1. 为溢出的寄存器分配栈空间
    // 2. 在每个使用点前插入加载指令
    // 3. 在每个定义点后插入存储指令
    
    // 标记此虚拟寄存器已处理，实际处理将在下一次尝试中进行
    // 在真实实现中，需要修改指令流添加LOAD/STORE
    // 并可能需要调整栈帧大小
    
    // 由于我们是基于ARMFunction的指令进行操作，
    // 而实际的指令修改需要在MIR级别完成，
    // 这里假设已经处理了溢出，并从溢出集合中移除
    spilledVRegs.erase(spilledVReg);
    
    // 实际实现中应当:
    // 1. 为溢出的虚拟寄存器分配栈槽 
    // 2. 在每次使用前从栈加载到临时寄存器
    // 3. 在每次定义后存回栈
    // 这将在后续版本中完成
}

void ARMRegisterAllocator::allocateRegisters(ARMFunction* func) {
    Utils::Debug::debug("Allocating physical registers based on coloring");
    
    // 特殊处理：检查并确保x0-x7有适当的映射到x19/x20
    for (int vreg = 100; vreg <= 107; ++vreg) {
        // 检查v100-v107是否已被分配，这些寄存器可能对应参数寄存器x0-x7
        if (colorMapping.find(vreg) != colorMapping.end()) {
            ::ARM::Register physReg = colorMapping[vreg];
            
            // 如果分配到了参数寄存器x0-x7，我们重新映射到x19/x20
            int physRegNum = static_cast<int>(physReg);
            if (physRegNum >= 0 && physRegNum <= 7) {
                int varReg = 19 + ((vreg - 100) % 2);
                Utils::Debug::info("特殊处理：虚拟寄存器v" + std::to_string(vreg - 100) +
                              " 从参数寄存器x" + std::to_string(physRegNum) +
                              " 重新映射到变量寄存器x" + std::to_string(varReg));
                
                // 更新映射
                colorMapping[vreg] = static_cast<::ARM::Register>(varReg);
            }
        }
    }
    
    // 遍历所有基本块和指令
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            auto armInst = static_cast<ARMInstruction*>(inst.get());
            
            // 使用指令的replaceVirtualRegisters方法来替换虚拟寄存器
            armInst->replaceVirtualRegisters(colorMapping);
        }
    }
    
    Utils::Debug::info("Register allocation completed");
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
    
    // 更新函数的栈帧大小
    func->setStackFrameSize(func->getStackFrameSize() + registerSaveSpace);
    
    // 在入口插入保存寄存器的指令
    int offset = 0;
    for (Register reg : usedCalleeSavedRegs) {
        auto saveInst = std::make_unique<ARMInstruction>(::ARM::Opcode::STR);
        saveInst->addOperand(ARMOperand::createRegister(static_cast<int>(reg)));
        saveInst->addOperand(ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), offset));
        
        // 插入到序言之后
        entryBB->insertInstAfterPrologue(std::move(saveInst));
        
        offset -= 8; // 移动到下一个寄存器位置
    }
    
    // 在出口插入恢复寄存器的指令(在返回指令之前)
    offset = 0;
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
    
    Utils::Debug::info("Inserted code for " + std::to_string(usedCalleeSavedRegs.size()) + 
                     " callee-saved registers");
}

void ARMRegisterAllocator::initAvailableRegisters() {
    Utils::Debug::debug("初始化寄存器池");
    
    // 清空寄存器池
    availableGPRegisters.clear();
    availableFPRegisters.clear();
    calleeSavedRegs.clear();
    
    // 符合ARM调用约定的寄存器分配
    
    // 临时寄存器 (caller-saved, x0-x18)
    // x0-x7: 参数和返回值，不分配给一般用途
    // x8: 间接结果位置寄存器，不分配给一般用途
    // x9-x18: 可分配的临时寄存器
    for (int i = 9; i <= 18; ++i) {
        availableGPRegisters.push_back(static_cast<Register>(i));
    }
    
    // 可分配的被调用者保存寄存器 (callee-saved, x19-x28)
    // 修改：预留x19和x20作为变量地址寄存器，不进行通用分配
    for (int i = 21; i <= 28; ++i) {  // 从x21开始，而不是x19
        Register reg = static_cast<Register>(i);
        availableGPRegisters.push_back(reg);
        calleeSavedRegs.insert(reg);
    }
    
    // 将x19和x20加入被调用者保存寄存器集合，但不加入可分配寄存器集合
    calleeSavedRegs.insert(static_cast<Register>(19));
    calleeSavedRegs.insert(static_cast<Register>(20));
    
    Utils::Debug::debug("预留x19和x20作为变量地址寄存器，不进行通用分配");
    
    // x29(FP)和x30(LR)由函数序言和尾声管理，不分配
    // x31(SP/XZR)是特殊寄存器，不分配
    
    // 浮点寄存器暂不使用
    // TODO: 增加浮点寄存器支持
    
    Utils::Debug::info("可用通用寄存器数量: " + std::to_string(availableGPRegisters.size()));
    
    // 打印所有可用寄存器
    std::string regList = "";
    for (Register reg : availableGPRegisters) {
        if (!regList.empty()) regList += ", ";
        regList += ::ARM::RegisterInfo::getName(reg);
    }
    Utils::Debug::verbose("可用寄存器列表: " + regList);
}

int ARMRegisterAllocator::getNumColors() const {
    // 返回可用物理寄存器的数量（颜色数）
    return availableGPRegisters.size();
}

} // namespace ARM
} // namespace Target
