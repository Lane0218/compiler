#include "target/arm/ARMInstrSelect.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "utils/Debug.h"
#include <cassert>
#include <algorithm>

namespace Target {
namespace ARM {

ARMInstrSelect::ARMInstrSelect() {
    // 初始化指令选择器
}

bool ARMInstrSelect::runOnModule(MIR::MachineModule* module) {
    Utils::Debug::info("开始对模块进行ARM指令选择");
    bool changed = false;
    
    // 对每个函数执行指令选择
    for (auto &func : module->getFunctions()) {
        changed |= runOnFunction(func.get());
    }
    
    Utils::Debug::info("ARM指令选择完成");
    return changed;
}

bool ARMInstrSelect::runOnFunction(MIR::MachineFunction* function) {
    Utils::Debug::info("对函数 " + function->getName() + " 进行ARM指令选择");

    // 存储当前正在处理的函数
    m_func = function;

    // 获取函数中的基本块数量
    size_t numBlocks = function->getBasicBlocks().size();
    Utils::Debug::info("函数中的基本块数量: " + std::to_string(numBlocks));

    // 遍历每个基本块
    for (size_t i = 0; i < numBlocks; ++i) {
        Utils::Debug::info("处理基本块 " + std::to_string(i) + "/" + std::to_string(numBlocks));
        auto block = function->getBasicBlocks()[i].get();
        runOnBasicBlock(block);
    }

    return true;
}

bool ARMInstrSelect::runOnBasicBlock(MIR::MachineBasicBlock* block) {
    Utils::Debug::info("开始处理基本块: " + block->getName());
    
    // 记录基本块中指令数量
    size_t instCount = block->getInstructionCount();
    Utils::Debug::info("基本块中的指令数量: " + std::to_string(instCount));
    
    // 收集所有需要处理的指令，避免在迭代过程中修改容器
    std::vector<MIR::MachineInstruction*> originalInstructions;
    for (auto& inst : block->getInstructions()) {
        originalInstructions.push_back(inst.get());
    }
    
    // 对每条原始指令执行指令选择
    for (auto* inst : originalInstructions) {
        Utils::Debug::info("处理指令: " + std::to_string(static_cast<int>(inst->getOpcode())));
        
        // 找到指令在当前容器中的位置
        auto it = block->getInstructions().begin();
        while (it != block->getInstructions().end() && it->get() != inst) {
            ++it;
        }
        
        // 如果找到了指令（可能因为前面的转换已经被移除）
        if (it != block->getInstructions().end()) {
            // 执行指令选择
            std::vector<ARMInstruction*> armInsts;
            bool success = false;
            
            // 根据指令类型选择相应的处理函数
            switch (inst->getOpcode()) {
                case MIR::MachineOpcode::LOAD:
                    Utils::Debug::info("选择LOAD指令");
                    success = selectLoad(inst, armInsts);
                    break;
                case MIR::MachineOpcode::STORE:
                    Utils::Debug::info("选择STORE指令");
                    success = selectStore(inst, armInsts);
                    break;
                case MIR::MachineOpcode::MOVE:
                    Utils::Debug::info("选择MOVE指令");
                    success = selectMove(inst, armInsts);
                    break;
                case MIR::MachineOpcode::FADD:
                case MIR::MachineOpcode::FSUB:
                case MIR::MachineOpcode::FMUL:
                case MIR::MachineOpcode::FDIV:
                    Utils::Debug::info("选择浮点二元运算指令");
                    success = selectFloatBinaryOp(inst, armInsts);
                    break;
                case MIR::MachineOpcode::FCMP:
                    Utils::Debug::info("选择浮点比较指令");
                    success = selectFloatCmp(inst, armInsts);
                    break;
                case MIR::MachineOpcode::FMOV:
                    Utils::Debug::info("选择浮点移动指令");
                    success = selectFloatMove(inst, armInsts);
                    break;
                case MIR::MachineOpcode::FCVT:
                    Utils::Debug::info("选择整数转浮点指令");
                    success = selectIntToFloat(inst, armInsts);
                    break;
                case MIR::MachineOpcode::FCVTZS:
                    Utils::Debug::info("选择浮点转整数指令");
                    success = selectFloatToInt(inst, armInsts);
                    break;
                case MIR::MachineOpcode::ADD:
                case MIR::MachineOpcode::SUB:
                case MIR::MachineOpcode::MUL:
                case MIR::MachineOpcode::DIV:
                case MIR::MachineOpcode::MOD:
                case MIR::MachineOpcode::AND:
                case MIR::MachineOpcode::OR:
                case MIR::MachineOpcode::XOR:
                case MIR::MachineOpcode::SHL:
                case MIR::MachineOpcode::SHR:
                    Utils::Debug::info("选择二元运算指令");
                    success = selectBinaryOp(inst, armInsts);
                    break;
                case MIR::MachineOpcode::CMP:
                    Utils::Debug::info("选择CMP指令");
                    success = selectCmp(inst, armInsts);
                    break;
                case MIR::MachineOpcode::BRANCH:
                case MIR::MachineOpcode::BRANCH_EQ:
                case MIR::MachineOpcode::BRANCH_NE:
                case MIR::MachineOpcode::BRANCH_GT:
                case MIR::MachineOpcode::BRANCH_GE:
                case MIR::MachineOpcode::BRANCH_LT:
                case MIR::MachineOpcode::BRANCH_LE:
                    Utils::Debug::info("选择分支指令");
                    success = selectBranch(inst, armInsts);
                    break;
                case MIR::MachineOpcode::CALL:
                    Utils::Debug::info("选择CALL指令");
                    success = selectCall(inst, armInsts);
                    break;
                case MIR::MachineOpcode::RETURN:
                    Utils::Debug::info("选择RETURN指令");
                    success = selectReturn(inst, armInsts);
                    break;
                default:
                    // 对于未处理的指令类型，尝试使用通用转换
                    Utils::Debug::warn("未处理的指令类型: " + std::to_string(static_cast<int>(inst->getOpcode())));
                    // 尝试使用createARMInstructionsFromMIR创建ARM指令
                    auto armInstrs = createARMInstructionsFromMIR(inst);
                    if (!armInstrs.empty()) {
                        for (auto& armInst : armInstrs) {
                            armInsts.push_back(armInst.release());
                        }
                        success = true;
                    }
            }
            
            if (success) {
                Utils::Debug::info("指令选择成功，生成了 " + std::to_string(armInsts.size()) + " 条ARM指令");
                
                // 将ARM指令转换为MIR指令
                std::vector<MIR::MachineInstruction*> mirInsts = convertARMToMIR(armInsts);
                
                // 删除原指令
                Utils::Debug::info("删除原指令");
                auto nextIter = block->getInstructions().erase(it);
                
                                 // 需要反向插入指令，以保持原始顺序
                 Utils::Debug::info("插入 " + std::to_string(mirInsts.size()) + " 条新指令");
                 // 从后向前插入，这样在指令列表中才是正确的顺序
                 for (auto it = mirInsts.rbegin(); it != mirInsts.rend(); ++it) {
                     block->getInstructions().insert(nextIter, std::unique_ptr<MIR::MachineInstruction>(*it));
                     Utils::Debug::info("插入了一条指令，操作码为 " + std::to_string(static_cast<int>((*it)->getOpcode())));
                 }
            } else {
                Utils::Debug::error("指令选择失败");
            }
        }
    }
    
    Utils::Debug::info("基本块处理完成: " + block->getName());
    return true;
}

std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator
ARMInstrSelect::selectInstruction(MIR::MachineBasicBlock* block,
                                  std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator iter) {
    MIR::MachineInstruction* inst = iter->get();
    
    Utils::Debug::info("selectInstruction: 处理操作码为 " + std::to_string(static_cast<int>(inst->getOpcode())) + " 的指令");
    
    // 用于保存生成的ARM指令序列
    std::vector<ARMInstruction*> armInsts;
    bool success = false;
    
    // 根据指令类型选择相应的处理函数
    switch (inst->getOpcode()) {
        case MIR::MachineOpcode::LOAD:
            Utils::Debug::info("选择LOAD指令");
            success = selectLoad(inst, armInsts);
            break;
        case MIR::MachineOpcode::STORE:
            Utils::Debug::info("选择STORE指令");
            success = selectStore(inst, armInsts);
            break;
        case MIR::MachineOpcode::MOVE:
            Utils::Debug::info("选择MOVE指令");
            success = selectMove(inst, armInsts);
            break;
        case MIR::MachineOpcode::FADD:
        case MIR::MachineOpcode::FSUB:
        case MIR::MachineOpcode::FMUL:
        case MIR::MachineOpcode::FDIV:
            Utils::Debug::info("选择浮点二元运算指令");
            success = selectFloatBinaryOp(inst, armInsts);
            break;
        case MIR::MachineOpcode::FCMP:
            Utils::Debug::info("选择浮点比较指令");
            success = selectFloatCmp(inst, armInsts);
            break;
        case MIR::MachineOpcode::FMOV:
            Utils::Debug::info("选择浮点移动指令");
            success = selectFloatMove(inst, armInsts);
            break;
        case MIR::MachineOpcode::FCVT:
            Utils::Debug::info("选择整数转浮点指令");
            success = selectIntToFloat(inst, armInsts);
            break;
        case MIR::MachineOpcode::FCVTZS:
            Utils::Debug::info("选择浮点转整数指令");
            success = selectFloatToInt(inst, armInsts);
            break;
        case MIR::MachineOpcode::ADD:
        case MIR::MachineOpcode::SUB:
        case MIR::MachineOpcode::MUL:
        case MIR::MachineOpcode::DIV:
        case MIR::MachineOpcode::MOD:
        case MIR::MachineOpcode::AND:
        case MIR::MachineOpcode::OR:
        case MIR::MachineOpcode::XOR:
        case MIR::MachineOpcode::SHL:
        case MIR::MachineOpcode::SHR:
            Utils::Debug::info("选择二元运算指令");
            success = selectBinaryOp(inst, armInsts);
            break;
        case MIR::MachineOpcode::CMP:
            Utils::Debug::info("选择CMP指令");
            success = selectCmp(inst, armInsts);
            break;
        case MIR::MachineOpcode::BRANCH:
        case MIR::MachineOpcode::BRANCH_EQ:
        case MIR::MachineOpcode::BRANCH_NE:
        case MIR::MachineOpcode::BRANCH_GT:
        case MIR::MachineOpcode::BRANCH_GE:
        case MIR::MachineOpcode::BRANCH_LT:
        case MIR::MachineOpcode::BRANCH_LE:
            Utils::Debug::info("选择分支指令");
            success = selectBranch(inst, armInsts);
            break;
        case MIR::MachineOpcode::CALL:
            Utils::Debug::info("选择CALL指令");
            success = selectCall(inst, armInsts);
            break;
        case MIR::MachineOpcode::RETURN:
            Utils::Debug::info("选择RETURN指令");
            success = selectReturn(inst, armInsts);
            break;
        default:
            // 对于未处理的指令类型，尝试使用通用转换
            Utils::Debug::warn("未处理的指令类型: " + std::to_string(static_cast<int>(inst->getOpcode())));
            // 尝试使用ARMInstruction::fromMIR创建ARM指令
            auto armInstrs = ARMInstruction::fromMIR(inst);
            if (!armInstrs.empty()) {
                for (auto& armInst : armInstrs) {
                    armInsts.push_back(armInst.release());
                }
                success = true;
            } else {
                Utils::Debug::warn("无法转换指令，保持原样");
                return ++iter;
            }
    }
    
    if (success) {
        Utils::Debug::info("指令选择成功，生成了 " + std::to_string(armInsts.size()) + " 条ARM指令");
        // 如果指令选择成功，替换原指令并直接返回结果
        // 不再尝试检查迭代器是否前进
        return replaceInstruction(block, iter, armInsts);
    } else {
        Utils::Debug::error("指令选择失败");
        return ++iter;
    }
}

bool ARMInstrSelect::selectLoad(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("LOAD指令操作数不足");
        return false;
    }
    
    // 获取目标寄存器和源操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& srcOp = inst->getOperand(1);
    
    // 检查目标操作数是否为寄存器
    if (!destOp.isRegister()) {
        Utils::Debug::error("LOAD指令目标操作数不是寄存器");
        return false;
    }
    
    // 根据源操作数类型选择不同的加载方式
    if (srcOp.isMemory()) {
        // 内存加载
        int offset = srcOp.getMemoryOffset();
        
        // 创建LDR指令
        auto ldrInst = new ARMInstruction(ARMInstrType::LDR);
        ldrInst->addOperand(ARMOperand::createRegister(destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg()));
        
        // 创建内存操作数
        auto memOp = ARMOperand::createMemory(offset);
        ldrInst->addOperand(memOp);
        
        armInsts.push_back(ldrInst);
    } else if (srcOp.isSymbol()) {
        // 全局变量加载
        const std::string& symbolName = srcOp.getSymbolName();
        
        // 创建LDR指令
        auto ldrInst = new ARMInstruction(ARMInstrType::LDR);
        ldrInst->addOperand(ARMOperand::createRegister(destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg()));
        
        // 创建符号操作数
        auto symOp = ARMOperand::createLabel(symbolName);
        ldrInst->addOperand(symOp);
        
        armInsts.push_back(ldrInst);
    } else {
        Utils::Debug::error("LOAD指令源操作数类型不支持");
        return false;
    }
    
    return true;
}

bool ARMInstrSelect::selectStore(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("STORE指令操作数不足");
        return false;
    }
    
    // 获取源寄存器和目标操作数
    const MIR::MachineOperand& srcOp = inst->getOperand(0);
    const MIR::MachineOperand& destOp = inst->getOperand(1);
    
    // 检查源操作数是否为寄存器
    if (!srcOp.isRegister()) {
        Utils::Debug::error("STORE指令源操作数不是寄存器");
        return false;
    }
    
    // 根据目标操作数类型选择不同的存储方式
    if (destOp.isMemory()) {
        // 内存存储
        int offset = destOp.getMemoryOffset();
        
        // 创建STR指令
        auto strInst = new ARMInstruction(ARMInstrType::STR);
        strInst->addOperand(ARMOperand::createRegister(srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg()));
        
        // 创建内存操作数
        auto memOp = ARMOperand::createMemory(offset);
        strInst->addOperand(memOp);
        
        armInsts.push_back(strInst);
    } else if (destOp.isSymbol()) {
        // 全局变量存储
        const std::string& symbolName = destOp.getSymbolName();
        
        // 创建STR指令
        auto strInst = new ARMInstruction(ARMInstrType::STR);
        strInst->addOperand(ARMOperand::createRegister(srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg()));
        
        // 创建符号操作数
        auto symOp = ARMOperand::createLabel(symbolName);
        strInst->addOperand(symOp);
        
        armInsts.push_back(strInst);
    } else {
        Utils::Debug::error("STORE指令目标操作数类型不支持");
        return false;
    }
    
    return true;
}

bool ARMInstrSelect::selectBinaryOp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 3) {
        Utils::Debug::error("二元运算指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& leftOp = inst->getOperand(1);
    const MIR::MachineOperand& rightOp = inst->getOperand(2);
    
    // 检查目标操作数和左操作数是否为寄存器
    if (!destOp.isRegister() || !leftOp.isRegister()) {
        Utils::Debug::error("二元运算指令的目标和左操作数必须是寄存器");
        return false;
    }
    
    // 获取目标寄存器和左操作数寄存器
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    int leftReg = leftOp.isVirtualRegister() ? leftOp.getVirtualReg() : leftOp.getPhysicalReg();
    
    // 确定对应的ARM指令类型
    MIR::MachineOpcode opcode = inst->getOpcode();
    ARMInstrType armOpcode;
    
    switch (opcode) {
        case MIR::MachineOpcode::ADD:
            armOpcode = ARMInstrType::ADD;
            break;
        case MIR::MachineOpcode::SUB:
            armOpcode = ARMInstrType::SUB;
            break;
        case MIR::MachineOpcode::MUL:
            armOpcode = ARMInstrType::MUL;
            break;
        case MIR::MachineOpcode::DIV:
            armOpcode = ARMInstrType::SDIV;
            break;
        // 添加其他运算类型的支持...
        default:
            Utils::Debug::error("未支持的二元运算类型: " + std::to_string(static_cast<int>(opcode)));
            return false;
    }
    
    // 根据右操作数类型创建不同的指令
    if (rightOp.isImmediate()) {
        // 右操作数是立即数
        int64_t imm = rightOp.getImmediate();
        
        // 检查立即数是否可以作为ARM指令的操作数
        if (!isLegalImmediate(imm, static_cast<int>(opcode))) {
            // 需要先加载立即数到临时寄存器
            int tempReg = m_func->createVirtualRegister(MIR::VRegType::Integer);
            
            // 加载立即数到临时寄存器
            std::vector<ARMInstruction*> tempArmInsts;
            if (!loadImmediate(imm, tempReg, tempArmInsts)) {
                return false;
            }
            
            // 添加临时指令
            armInsts.insert(armInsts.end(), tempArmInsts.begin(), tempArmInsts.end());
            
            // 创建临时寄存器操作数
            auto tempOp = ARMOperand::createRegister(tempReg);
            
            // 创建二元运算指令
            auto binInst = new ARMInstruction(armOpcode);
            binInst->addOperand(ARMOperand::createRegister(destReg));
            binInst->addOperand(ARMOperand::createRegister(leftReg));
            binInst->addOperand(tempOp);
            
            armInsts.push_back(binInst);
        } else {
            // 立即数可以直接作为操作数
            auto binInst = new ARMInstruction(armOpcode);
            binInst->addOperand(ARMOperand::createRegister(destReg));
            binInst->addOperand(ARMOperand::createRegister(leftReg));
            binInst->addOperand(ARMOperand::createImmediate(imm));
            
            armInsts.push_back(binInst);
        }
    } else if (rightOp.isRegister()) {
        // 右操作数是寄存器
        int rightReg = rightOp.isVirtualRegister() ? rightOp.getVirtualReg() : rightOp.getPhysicalReg();
        
        // 创建二元运算指令
        auto binInst = new ARMInstruction(armOpcode);
        binInst->addOperand(ARMOperand::createRegister(destReg));
        binInst->addOperand(ARMOperand::createRegister(leftReg));
        binInst->addOperand(ARMOperand::createRegister(rightReg));
        
        armInsts.push_back(binInst);
    } else {
        Utils::Debug::error("不支持的右操作数类型");
        return false;
    }
    
    return true;
}

bool ARMInstrSelect::selectCmp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("CMP指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& leftOp = inst->getOperand(0);
    const MIR::MachineOperand& rightOp = inst->getOperand(1);
    
    // 检查左操作数是否为寄存器
    if (!leftOp.isRegister()) {
        Utils::Debug::error("CMP指令左操作数不是寄存器");
        return false;
    }
    
    // 获取左操作数寄存器
    int leftReg = leftOp.isVirtualRegister() ? leftOp.getVirtualReg() : leftOp.getPhysicalReg();
    
    // 根据右操作数类型创建不同的指令
    if (rightOp.isImmediate()) {
        // 右操作数是立即数
        int64_t imm = rightOp.getImmediate();
        
        // 检查立即数是否可以作为CMP指令的操作数
        if (!isLegalImmediate(imm, static_cast<int>(MIR::MachineOpcode::CMP))) {
            // 需要先加载立即数到临时寄存器
            int tempReg = m_func->createVirtualRegister(MIR::VRegType::Integer);
            
            // 加载立即数到临时寄存器
            std::vector<ARMInstruction*> tempArmInsts;
            if (!loadImmediate(imm, tempReg, tempArmInsts)) {
                return false;
            }
            
            // 添加临时指令
            armInsts.insert(armInsts.end(), tempArmInsts.begin(), tempArmInsts.end());
            
            // 创建CMP指令
            auto cmpInst = new ARMInstruction(ARMInstrType::CMP);
            cmpInst->addOperand(ARMOperand::createRegister(leftReg));
            cmpInst->addOperand(ARMOperand::createRegister(tempReg));
            
            armInsts.push_back(cmpInst);
        } else {
            // 立即数可以直接作为操作数
            auto cmpInst = new ARMInstruction(ARMInstrType::CMP);
            cmpInst->addOperand(ARMOperand::createRegister(leftReg));
            cmpInst->addOperand(ARMOperand::createImmediate(imm));
            
            armInsts.push_back(cmpInst);
        }
    } else if (rightOp.isRegister()) {
        // 右操作数是寄存器
        int rightReg = rightOp.isVirtualRegister() ? rightOp.getVirtualReg() : rightOp.getPhysicalReg();
        
        // 创建CMP指令
        auto cmpInst = new ARMInstruction(ARMInstrType::CMP);
        cmpInst->addOperand(ARMOperand::createRegister(leftReg));
        cmpInst->addOperand(ARMOperand::createRegister(rightReg));
        
        armInsts.push_back(cmpInst);
    } else {
        Utils::Debug::error("不支持的CMP右操作数类型");
        return false;
    }
    
    return true;
}

bool ARMInstrSelect::selectBranch(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 1) {
        Utils::Debug::error("分支指令操作数不足");
        return false;
    }
    
    // 获取目标基本块
    const MIR::MachineOperand& targetOp = inst->getOperand(0);
    
    if (!targetOp.isBasicBlock()) {
        Utils::Debug::error("分支指令目标操作数不是基本块");
        return false;
    }
    
    MIR::MachineBasicBlock* targetBlock = targetOp.getBasicBlock();
    
    // 根据操作码选择不同的分支指令
    MIR::MachineOpcode opcode = inst->getOpcode();
    
    if (opcode == MIR::MachineOpcode::BRANCH) {
        // 无条件分支
        auto branchInst = new ARMInstruction(ARMInstrType::B);
        branchInst->addOperand(ARMOperand::createLabel(targetBlock->getName()));
        armInsts.push_back(branchInst);
    } else {
        // 条件分支
        auto branchInst = new ARMInstruction(static_cast<ARMInstrType>(opcode));
        branchInst->addOperand(ARMOperand::createLabel(targetBlock->getName()));
        armInsts.push_back(branchInst);
    }
    
    return true;
}

bool ARMInstrSelect::selectCall(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 1) {
        Utils::Debug::error("CALL指令操作数不足");
        return false;
    }
    
    // 获取目标函数
    const MIR::MachineOperand& targetOp = inst->getOperand(0);
    
    if (!targetOp.isSymbol()) {
        Utils::Debug::error("CALL指令目标操作数不是符号");
        return false;
    }
    
    // 创建ARM BL指令
    auto callInst = new ARMInstruction(ARMInstrType::BL);
    callInst->addOperand(ARMOperand::createLabel(targetOp.getSymbolName()));
    armInsts.push_back(callInst);
    
    return true;
}

bool ARMInstrSelect::selectReturn(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    Utils::Debug::info("进入selectReturn函数");
    
    // 如果有返回值，先将返回值移动到X0/W0寄存器
    if (inst->getNumOperands() > 0) {
        const MIR::MachineOperand& retValOp = inst->getOperand(0);
        if (retValOp.isRegister()) {
            // 创建ARM MOV指令
            auto movInst = new ARMInstruction(ARMInstrType::MOV);
            
            // 设置目标为返回值寄存器X0
            movInst->addOperand(ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
            
            // 设置源为返回值寄存器
            int srcReg = retValOp.isVirtualRegister() ? retValOp.getVirtualReg() : retValOp.getPhysicalReg();
            movInst->addOperand(ARMOperand::createRegister(srcReg));
            
            armInsts.push_back(movInst);
        }
    }
    
    // 创建RET指令
    auto retInst = new ARMInstruction(ARMInstrType::RET);
    armInsts.push_back(retInst);
    
    Utils::Debug::info("selectReturn函数成功，生成了 " + std::to_string(armInsts.size()) + " 条指令");
    return true;
}

bool ARMInstrSelect::selectMove(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    Utils::Debug::info("进入selectMove函数");
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("MOVE指令操作数不足");
        return false;
    }
    
    // 获取目标寄存器和源操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& srcOp = inst->getOperand(1);
    
    Utils::Debug::info("MOVE指令: 目标操作数类型=" + std::to_string(static_cast<int>(destOp.getType())) + 
                     ", 源操作数类型=" + std::to_string(static_cast<int>(srcOp.getType())));
    
    // 检查目标操作数是否为寄存器
    if (!destOp.isRegister()) {
        Utils::Debug::error("MOVE指令目标操作数不是寄存器");
        return false;
    }
    
    // 创建ARM MOV指令
    auto movInst = new ARMInstruction(ARMInstrType::MOV);
    
    // 添加目标寄存器
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    movInst->addOperand(ARMOperand::createRegister(destReg));
    
    // 根据源操作数类型选择不同的处理方式
    if (srcOp.isRegister()) {
        Utils::Debug::info("处理寄存器到寄存器的移动");
        // 寄存器到寄存器的移动
        int srcReg = srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg();
        movInst->addOperand(ARMOperand::createRegister(srcReg));
    } else if (srcOp.isImmediate()) {
        int64_t imm = srcOp.getImmediate();
        Utils::Debug::info("处理立即数到寄存器的移动: imm=" + std::to_string(imm));
        
        // 检查立即数是否合法
        if (!isLegalImmediate(imm, static_cast<int>(MIR::MachineOpcode::MOVE))) {
            Utils::Debug::info("立即数不合法，需要使用loadImmediate");
            // 需要多条指令加载立即数
            delete movInst;  // 删除之前创建的MOV指令
            if (!loadImmediate(imm, destReg, armInsts)) {
                Utils::Debug::error("loadImmediate失败");
                return false;
            }
            Utils::Debug::info("loadImmediate成功，生成了 " + std::to_string(armInsts.size()) + " 条指令");
        } else {
            Utils::Debug::info("立即数合法，直接使用MOV指令");
            // 直接使用MOV指令
            movInst->addOperand(ARMOperand::createImmediate(imm));
            armInsts.push_back(movInst);
        }
    } else {
        Utils::Debug::error("MOVE指令源操作数类型不支持");
        delete movInst;
        return false;
    }
    
    if (armInsts.empty()) {
        armInsts.push_back(movInst);  // 如果没有添加指令，则添加之前创建的MOV指令
    }
    
    Utils::Debug::info("selectMove函数成功，生成了 " + std::to_string(armInsts.size()) + " 条指令");
    return true;
}

std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator ARMInstrSelect::replaceInstruction(
    MIR::MachineBasicBlock* block,
    std::vector<std::unique_ptr<MIR::MachineInstruction>>::iterator iter,
    const std::vector<ARMInstruction*>& armInsts) {
    
    Utils::Debug::info("进入replaceInstruction函数");
    
    if (armInsts.empty()) {
        Utils::Debug::warn("armInsts为空，不需要替换指令");
        return ++iter;
    }
    
    // 将ARM指令转换为MIR指令
    std::vector<MIR::MachineInstruction*> mirInsts = convertARMToMIR(armInsts);
    
    // 删除原指令
    Utils::Debug::info("删除原指令");
    auto nextIter = block->getInstructions().erase(iter);
    
    // 插入新指令
    Utils::Debug::info("插入 " + std::to_string(mirInsts.size()) + " 条新指令");
    
    // 记住插入位置
    auto insertPos = nextIter;
    
    // 从后向前插入指令，保持原有顺序
    for (auto it = mirInsts.rbegin(); it != mirInsts.rend(); ++it) {
        insertPos = block->getInstructions().insert(insertPos, std::unique_ptr<MIR::MachineInstruction>(*it));
        Utils::Debug::info("插入了一条指令，操作码为 " + std::to_string(static_cast<int>((*it)->getOpcode())));
    }
    
    Utils::Debug::info("replaceInstruction函数完成，返回迭代器");
    // 返回原始的nextIter，它指向替换后的下一条指令
    return nextIter;
}

std::vector<MIR::MachineInstruction*> ARMInstrSelect::convertARMToMIR(const std::vector<ARMInstruction*>& armInsts) {
    std::vector<MIR::MachineInstruction*> mirInsts;
    
    for (auto* armInst : armInsts) {
        // 创建对应的MIR指令
        MIR::MachineOpcode mirOpcode;
        
        // 根据ARM指令类型确定MIR操作码
        switch (armInst->getType()) {
            case ARMInstrType::ADD:
                mirOpcode = MIR::MachineOpcode::ADD;
                break;
            case ARMInstrType::SUB:
                mirOpcode = MIR::MachineOpcode::SUB;
                break;
            case ARMInstrType::MUL:
                mirOpcode = MIR::MachineOpcode::MUL;
                break;
            case ARMInstrType::SDIV:
                mirOpcode = MIR::MachineOpcode::DIV;
                break;
            case ARMInstrType::MOV:
                mirOpcode = MIR::MachineOpcode::MOVE;
                break;
            case ARMInstrType::RET:
                mirOpcode = MIR::MachineOpcode::RETURN;
                break;
            case ARMInstrType::LDR:
                mirOpcode = MIR::MachineOpcode::LOAD;
                break;
            case ARMInstrType::STR:
                mirOpcode = MIR::MachineOpcode::STORE;
                break;
            case ARMInstrType::CMP:
                mirOpcode = MIR::MachineOpcode::CMP;
                break;
            case ARMInstrType::B:
                mirOpcode = MIR::MachineOpcode::BRANCH;
                break;
            case ARMInstrType::BCOND:
                mirOpcode = MIR::MachineOpcode::BRANCH_EQ; // 默认，后续会根据条件码调整
                break;
            case ARMInstrType::BL:
                mirOpcode = MIR::MachineOpcode::CALL;
                break;
            // 浮点指令
            case ARMInstrType::FADD:
                mirOpcode = MIR::MachineOpcode::FADD;
                break;
            case ARMInstrType::FSUB:
                mirOpcode = MIR::MachineOpcode::FSUB;
                break;
            case ARMInstrType::FMUL:
                mirOpcode = MIR::MachineOpcode::FMUL;
                break;
            case ARMInstrType::FDIV:
                mirOpcode = MIR::MachineOpcode::FDIV;
                break;
            case ARMInstrType::FABS:
                mirOpcode = MIR::MachineOpcode::FABS;
                break;
            case ARMInstrType::FNEG:
                mirOpcode = MIR::MachineOpcode::FNEG;
                break;
            case ARMInstrType::FMOV:
                mirOpcode = MIR::MachineOpcode::FMOV;
                break;
            case ARMInstrType::FCMP:
                mirOpcode = MIR::MachineOpcode::FCMP;
                break;
            case ARMInstrType::FCVT:
                mirOpcode = MIR::MachineOpcode::FCVT;
                break;
            case ARMInstrType::FCVTZS:
                mirOpcode = MIR::MachineOpcode::FCVTZS;
                break;
            // NEON指令
            case ARMInstrType::LD1:
            case ARMInstrType::ST1:
            case ARMInstrType::VFADD:
            case ARMInstrType::VFSUB:
            case ARMInstrType::VFMUL:
            case ARMInstrType::VFDIV:
                Utils::Debug::warn("NEON向量指令尚未完全支持");
                // 为NEON指令创建一个特殊的操作码
                mirOpcode = MIR::MachineOpcode::MOVE; // 临时使用MOVE
                break;
            default:
                Utils::Debug::warn("未知的ARM指令类型: " + std::to_string(static_cast<int>(armInst->getType())));
                mirOpcode = MIR::MachineOpcode::MOVE; // 使用MOVE作为默认操作码
                break;
        }
        
        // 如果是条件分支，根据条件码调整操作码
        if (armInst->getType() == ARMInstrType::BCOND) {
            switch (armInst->getCondition()) {
                case ARMCondition::EQ:
                    mirOpcode = MIR::MachineOpcode::BRANCH_EQ;
                    break;
                case ARMCondition::NE:
                    mirOpcode = MIR::MachineOpcode::BRANCH_NE;
                    break;
                case ARMCondition::GT:
                    mirOpcode = MIR::MachineOpcode::BRANCH_GT;
                    break;
                case ARMCondition::GE:
                    mirOpcode = MIR::MachineOpcode::BRANCH_GE;
                    break;
                case ARMCondition::LT:
                    mirOpcode = MIR::MachineOpcode::BRANCH_LT;
                    break;
                case ARMCondition::LE:
                    mirOpcode = MIR::MachineOpcode::BRANCH_LE;
                    break;
                default:
                    break;
            }
        }
        
        auto* mirInst = new MIR::MachineInstruction(mirOpcode);
        
        // 复制操作数
        for (size_t i = 0; i < armInst->getNumOperands(); ++i) {
            const ARMOperand& armOp = armInst->getOperand(i);
            
            switch (armOp.getType()) {
                case ARMOperandType::REGISTER: {
                    int regNum = static_cast<int>(armOp.getValue());
                    // 创建寄存器操作数
                    
                    // 根据指令类型判断寄存器类型
                    MIR::VRegType regType = MIR::VRegType::Integer;
                    
                    // 浮点指令使用浮点寄存器
                    if (::ARM::InstructionSet::isFloatingPoint(armInst->getType())) {
                        regType = MIR::VRegType::Float;
                    }
                    
                    if (regNum < 100) { // 假设小于100的是物理寄存器
                        mirInst->addOperand(MIR::MachineOperand::createPhysReg(regNum, regType));
                    } else {
                        // 虚拟寄存器
                        mirInst->addOperand(MIR::MachineOperand::createVReg(regNum, regType));
                    }
                    break;
                }
                case ARMOperandType::IMMEDIATE:
                    mirInst->addOperand(MIR::MachineOperand::createImmediate(armOp.getValue()));
                    break;
                case ARMOperandType::MEMORY: {
                    int baseReg = static_cast<int>(armOp.getValue());
                    int offset = armOp.getOffset();
                    
                    // 先添加基址寄存器
                    if (baseReg < 100) { // 物理寄存器
                        mirInst->addOperand(MIR::MachineOperand::createPhysReg(baseReg, MIR::VRegType::Integer));
                    } else {
                        mirInst->addOperand(MIR::MachineOperand::createVReg(baseReg, MIR::VRegType::Integer));
                    }
                    
                    // 再添加偏移量
                    mirInst->addOperand(MIR::MachineOperand::createImmediate(offset));
                    break;
                }
                case ARMOperandType::LABEL:
                    // 创建标签操作数
                    // 根据MIR的设计，可能需要先找到对应的基本块
                    // 这里简化处理，直接创建一个符号操作数
                    mirInst->addOperand(MIR::MachineOperand::createGlobalSymbol(armOp.getLabel()));
                    break;
                default:
                    Utils::Debug::warn("未支持的ARM操作数类型: " + std::to_string(static_cast<int>(armOp.getType())));
                    // 使用一个通用的立即数0作为默认操作数
                    mirInst->addOperand(MIR::MachineOperand::createImmediate(0));
                    break;
            }
        }
        
        mirInsts.push_back(mirInst);
    }
    
    return mirInsts;
}

bool ARMInstrSelect::loadImmediate(int64_t imm, int destReg, std::vector<ARMInstruction*>& armInsts) {
    // 判断是否是小立即数（可以用一条指令加载）
    if ((imm >= 0 && imm < 65536) || (imm < 0 && imm >= -65536)) {
        // 创建MOV指令
        auto movInst = new ARMInstruction(ARMInstrType::MOV);
        
        // 添加目标寄存器
        movInst->addOperand(ARMOperand::createRegister(destReg));
        
        // 添加立即数
        movInst->addOperand(ARMOperand::createImmediate(imm));
        
        armInsts.push_back(movInst);
        return true;
    } else {
        // 对于大立即数，需要分段加载
        // 首先将低16位加载到寄存器
        auto movzInst = new ARMInstruction(ARMInstrType::MOVZ);
        movzInst->addOperand(ARMOperand::createRegister(destReg));
        movzInst->addOperand(ARMOperand::createImmediate(imm & 0xFFFF));
        movzInst->addOperand(ARMOperand::createImmediate(0));  // LSL #0
        armInsts.push_back(movzInst);
        
        Utils::Debug::info("创建MOVZ指令: 目标=" + std::to_string(destReg) + 
                        ", 立即数=" + std::to_string(imm & 0xFFFF) + 
                        ", 移位=0, 指令类型=" + std::to_string(static_cast<int>(ARMInstrType::MOVZ)));
        
        // 如果高16位不为0，使用MOVK指令加载
        if ((imm >> 16) & 0xFFFF) {
            auto movkInst = new ARMInstruction(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(destReg));
            movkInst->addOperand(ARMOperand::createImmediate((imm >> 16) & 0xFFFF));
            movkInst->addOperand(ARMOperand::createImmediate(16));  // LSL #16
            armInsts.push_back(movkInst);
            
            Utils::Debug::info("创建MOVK指令: 目标=" + std::to_string(destReg) + 
                            ", 立即数=" + std::to_string((imm >> 16) & 0xFFFF) + 
                            ", 移位=16, 指令类型=" + std::to_string(static_cast<int>(ARMInstrType::MOVK)));
        }
        
        // 如果是32位及以上，继续加载
        if ((imm >> 32) & 0xFFFF) {
            auto movkInst = new ARMInstruction(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(destReg));
            movkInst->addOperand(ARMOperand::createImmediate((imm >> 32) & 0xFFFF));
            movkInst->addOperand(ARMOperand::createImmediate(32));  // LSL #32
            armInsts.push_back(movkInst);
        }
        
        // 如果是48位及以上，继续加载
        if ((imm >> 48) & 0xFFFF) {
            auto movkInst = new ARMInstruction(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(destReg));
            movkInst->addOperand(ARMOperand::createImmediate((imm >> 48) & 0xFFFF));
            movkInst->addOperand(ARMOperand::createImmediate(48));  // LSL #48
            armInsts.push_back(movkInst);
        }
        
        return true;
    }
}

bool ARMInstrSelect::isLegalImmediate(int64_t imm, int type) const {
    // 根据ARM指令类型检查立即数是否合法
    // 不同的ARM指令对立即数有不同的约束
    
    switch (type) {
        case static_cast<int>(MIR::MachineOpcode::ADD):
        case static_cast<int>(MIR::MachineOpcode::SUB):
            // 对于ADD/SUB，立即数必须是12位以内
            return (imm >= 0 && imm < (1 << 12));
        case static_cast<int>(MIR::MachineOpcode::AND):
        case static_cast<int>(MIR::MachineOpcode::OR):
        case static_cast<int>(MIR::MachineOpcode::XOR):
            // 对于逻辑运算，立即数必须是特定模式
            // 简化检查，实际上ARM有更复杂的规则
            return (imm >= 0 && imm < 256);
        case static_cast<int>(MIR::MachineOpcode::CMP):
            // 对于CMP，立即数必须是12位以内
            return (imm >= 0 && imm < (1 << 12));
        case static_cast<int>(MIR::MachineOpcode::MOVE):
            // 对于MOVE，ARM允许的立即数范围取决于编码方式
            // 简化检查，这里假设只要在16位范围内就是合法的
            return (imm >= 0 && imm < (1 << 16));
        default:
            // 默认情况，假设不支持立即数
            return false;
    }
}

bool ARMInstrSelect::selectFloatBinaryOp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 3) {
        Utils::Debug::error("浮点二元运算指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& leftOp = inst->getOperand(1);
    const MIR::MachineOperand& rightOp = inst->getOperand(2);
    
    // 检查目标操作数和左操作数是否为寄存器
    if (!destOp.isRegister() || !leftOp.isRegister() || !rightOp.isRegister()) {
        Utils::Debug::error("浮点二元运算指令的所有操作数必须是寄存器");
        return false;
    }
    
    // 获取目标寄存器和左操作数寄存器
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    int leftReg = leftOp.isVirtualRegister() ? leftOp.getVirtualReg() : leftOp.getPhysicalReg();
    int rightReg = rightOp.isVirtualRegister() ? rightOp.getVirtualReg() : rightOp.getPhysicalReg();
    
    // 确定对应的ARM指令类型
    MIR::MachineOpcode opcode = inst->getOpcode();
    ARMInstrType armOpcode;
    
    switch (opcode) {
        case MIR::MachineOpcode::FADD:
            armOpcode = ARMInstrType::FADD;
            break;
        case MIR::MachineOpcode::FSUB:
            armOpcode = ARMInstrType::FSUB;
            break;
        case MIR::MachineOpcode::FMUL:
            armOpcode = ARMInstrType::FMUL;
            break;
        case MIR::MachineOpcode::FDIV:
            armOpcode = ARMInstrType::FDIV;
            break;
        default:
            Utils::Debug::error("未支持的浮点二元运算类型: " + std::to_string(static_cast<int>(opcode)));
            return false;
    }
    
    // 创建浮点二元运算指令
    auto binInst = new ARMInstruction(armOpcode);
    binInst->addOperand(ARMOperand::createRegister(destReg));
    binInst->addOperand(ARMOperand::createRegister(leftReg));
    binInst->addOperand(ARMOperand::createRegister(rightReg));
    
    armInsts.push_back(binInst);
    return true;
}

bool ARMInstrSelect::selectFloatCmp(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("FCMP指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& leftOp = inst->getOperand(0);
    const MIR::MachineOperand& rightOp = inst->getOperand(1);
    
    // 检查操作数是否为寄存器
    if (!leftOp.isRegister() || !rightOp.isRegister()) {
        Utils::Debug::error("FCMP指令的操作数必须是寄存器");
        return false;
    }
    
    // 获取寄存器编号
    int leftReg = leftOp.isVirtualRegister() ? leftOp.getVirtualReg() : leftOp.getPhysicalReg();
    int rightReg = rightOp.isVirtualRegister() ? rightOp.getVirtualReg() : rightOp.getPhysicalReg();
    
    // 创建FCMP指令
    auto fcmpInst = new ARMInstruction(ARMInstrType::FCMP);
    fcmpInst->addOperand(ARMOperand::createRegister(leftReg));
    fcmpInst->addOperand(ARMOperand::createRegister(rightReg));
    
    armInsts.push_back(fcmpInst);
    return true;
}

bool ARMInstrSelect::selectFloatMove(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("FMOV指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& srcOp = inst->getOperand(1);
    
    // 检查目标操作数是否为寄存器
    if (!destOp.isRegister()) {
        Utils::Debug::error("FMOV指令目标操作数不是寄存器");
        return false;
    }
    
    // 获取目标寄存器
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    
    // 根据源操作数类型创建不同的指令
    if (srcOp.isRegister()) {
        // 源操作数是寄存器
        int srcReg = srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg();
        
        // 创建FMOV指令
        auto fmovInst = new ARMInstruction(ARMInstrType::FMOV);
        fmovInst->addOperand(ARMOperand::createRegister(destReg));
        fmovInst->addOperand(ARMOperand::createRegister(srcReg));
        armInsts.push_back(fmovInst);
        
        return true;
    } else if (srcOp.isImmediate()) {
        // 源操作数是立即数
        int64_t imm = srcOp.getImmediate();
        
        // 处理特殊值0.0
        if (imm == 0) {
            // 方法1：直接使用浮点零常量
            auto fmovInst = new ARMInstruction(ARMInstrType::FMOV);
            fmovInst->addOperand(ARMOperand::createRegister(destReg));
            fmovInst->addOperand(ARMOperand::createImmediate(0));
            armInsts.push_back(fmovInst);
            return true;
        } 
        
        // 方法2：先将立即数加载到整数寄存器，再使用FMOV传输
        // 获取一个临时寄存器（使用m_func直接创建虚拟寄存器）
        int tempReg = m_func->createVirtualRegister(MIR::VRegType::Integer);
        
        // 将立即数位模式加载到临时寄存器
        union {
            float f;
            int32_t i;
        } converter;
        
        // 如果是浮点立即数，使用converter转换
        if (srcOp.getRegType() == MIR::VRegType::Float) {
            // 将浮点值转为其IEEE 754位表示
            converter.f = *(float*)&imm;
            
            // 分解32位立即数为多个16位段
            int32_t bits = converter.i;
            
            Utils::Debug::info("浮点值 " + std::to_string(converter.f) + " 的32位表示: 0x" + 
                            std::to_string(bits) + "，低16位: 0x" + std::to_string(bits & 0xFFFF) + 
                            "，高16位: 0x" + std::to_string((bits >> 16) & 0xFFFF));
            
            // 使用MOVZ加载低16位，将高16位清零
            auto movzInst = new ARMInstruction(ARMInstrType::MOVZ);
            movzInst->addOperand(ARMOperand::createRegister(tempReg));
            movzInst->addOperand(ARMOperand::createImmediate(bits & 0xFFFF));
            movzInst->addOperand(ARMOperand::createImmediate(0));  // LSL #0
            armInsts.push_back(movzInst);
            
            Utils::Debug::info("创建MOVZ指令: " + movzInst->toString());
            
            // 使用MOVK加载高16位，保留低16位
            auto movkInst = new ARMInstruction(ARMInstrType::MOVK);
            movkInst->addOperand(ARMOperand::createRegister(tempReg));
            movkInst->addOperand(ARMOperand::createImmediate((bits >> 16) & 0xFFFF));
            movkInst->addOperand(ARMOperand::createImmediate(16));  // LSL #16
            armInsts.push_back(movkInst);
            
            Utils::Debug::info("创建MOVK指令: " + movkInst->toString());
        } else {
            // 整数立即数，直接使用loadImmediate函数加载
            loadImmediate(imm, tempReg, armInsts);
        }
        
        // 使用FMOV将位模式从整数寄存器传输到浮点寄存器
        auto fmovInst = new ARMInstruction(ARMInstrType::FMOV);
        fmovInst->addOperand(ARMOperand::createRegister(destReg));
        fmovInst->addOperand(ARMOperand::createRegister(tempReg));
        armInsts.push_back(fmovInst);
        
        return true;
    }
    
    // 无法处理其他类型的操作数
    Utils::Debug::error("FMOV指令源操作数类型不支持");
    return false;
}

bool ARMInstrSelect::selectIntToFloat(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("FCVT指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& srcOp = inst->getOperand(1);
    
    // 检查目标操作数和源操作数是否为寄存器
    if (!destOp.isRegister() || !srcOp.isRegister()) {
        Utils::Debug::error("FCVT指令的操作数必须是寄存器");
        return false;
    }
    
    // 获取寄存器编号
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    int srcReg = srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg();
    
    // 创建FCVT指令
    auto fcvtInst = new ARMInstruction(ARMInstrType::FCVT);
    fcvtInst->addOperand(ARMOperand::createRegister(destReg));
    fcvtInst->addOperand(ARMOperand::createRegister(srcReg));
    
    armInsts.push_back(fcvtInst);
    return true;
}

bool ARMInstrSelect::selectFloatToInt(MIR::MachineInstruction* inst, std::vector<ARMInstruction*>& armInsts) {
    // 检查操作数数量
    if (inst->getNumOperands() < 2) {
        Utils::Debug::error("FCVTZS指令操作数不足");
        return false;
    }
    
    // 获取操作数
    const MIR::MachineOperand& destOp = inst->getOperand(0);
    const MIR::MachineOperand& srcOp = inst->getOperand(1);
    
    // 检查目标操作数和源操作数是否为寄存器
    if (!destOp.isRegister() || !srcOp.isRegister()) {
        Utils::Debug::error("FCVTZS指令的操作数必须是寄存器");
        return false;
    }
    
    // 获取寄存器编号
    int destReg = destOp.isVirtualRegister() ? destOp.getVirtualReg() : destOp.getPhysicalReg();
    int srcReg = srcOp.isVirtualRegister() ? srcOp.getVirtualReg() : srcOp.getPhysicalReg();
    
    // 创建FCVTZS指令
    auto fcvtzsInst = new ARMInstruction(ARMInstrType::FCVTZS);
    fcvtzsInst->addOperand(ARMOperand::createRegister(destReg));
    fcvtzsInst->addOperand(ARMOperand::createRegister(srcReg));
    
    armInsts.push_back(fcvtzsInst);
    return true;
}

} // namespace ARM
} // namespace Target