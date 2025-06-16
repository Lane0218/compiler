#include "target/arm/ARMInstruction.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "utils/Debug.h"
#include <sstream>
#include <cassert>

namespace Target {
namespace ARM {

ARMInstruction::ARMInstruction(ARMInstrType type) 
    : type(type), condition(ARMCondition::AL) {
    // 默认使用AL条件码（总是执行）
}

std::string ARMOperand::toString() const {
    std::stringstream ss;
    
    switch (type) {
        case ARMOperandType::REGISTER:
            if (shift > 0) {
                // 带移位的寄存器
                ss << ::ARM::RegisterInfo::getName(static_cast<::ARM::Register>(value)) << ", ";
                
                // 添加移位类型
                switch (shiftType) {
                    case 0: ss << "lsl"; break; // 逻辑左移
                    case 1: ss << "lsr"; break; // 逻辑右移
                    case 2: ss << "asr"; break; // 算术右移
                    case 3: ss << "ror"; break; // 循环右移
                    default: ss << "???"; break;
                }
                
                ss << " #" << shift;
            } else {
                // 普通寄存器
                ss << ::ARM::RegisterInfo::getName(static_cast<::ARM::Register>(value));
            }
            break;
            
        case ARMOperandType::IMMEDIATE:
            ss << "#" << value;
            break;
            
        case ARMOperandType::MEMORY:
            ss << "[" << ::ARM::RegisterInfo::getName(static_cast<::ARM::Register>(value));
            if (offset != 0) {
                ss << ", #" << offset;
            }
            ss << "]";
            break;
            
        case ARMOperandType::LABEL:
            ss << label;
            break;
            
        case ARMOperandType::CONDITION:
            ss << ::ARM::InstructionSet::getConditionCodeName(static_cast<::ARM::ConditionCode>(value));
            break;
            
        case ARMOperandType::SHIFT:
            // 单独的移位操作数
            switch (value) {
                case 0: ss << "lsl"; break;
                case 1: ss << "lsr"; break;
                case 2: ss << "asr"; break;
                case 3: ss << "ror"; break;
                default: ss << "???"; break;
            }
            ss << " #" << shift;
            break;
            
        case ARMOperandType::NONE:
        default:
            ss << "???";
            break;
    }
    
    return ss.str();
}

std::string ARMInstruction::toString() const {
    std::stringstream ss;
    
    // 获取指令名称
    std::string opName = ::ARM::InstructionSet::getOpcodeName(static_cast<::ARM::Opcode>(type));
    
    // 对于条件分支，添加条件码后缀
    if (type == ARMInstrType::BCOND) {
        ss << "B." << ::ARM::InstructionSet::getConditionCodeName(condition);
    } else {
        // 对于其他指令，直接使用指令名称
        ss << opName;
    }
    
    // 添加操作数
    if (!operands.empty()) {
        ss << " ";
        
        for (size_t i = 0; i < operands.size(); ++i) {
            if (i > 0) {
                ss << ", ";
            }
            ss << operands[i].toString();
        }
    }
    
    return ss.str();
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstruction::fromMIR(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> result;
    
    // 根据MIR指令类型选择对应的ARM指令
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ADD: {
            // 创建ADD指令
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            addInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            addInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（寄存器或立即数）
            const auto& src2 = mirInst->getOperand(2);
            if (src2.isImmediate()) {
                // 立即数操作数
                addInst->addOperand(ARMOperand::createImmediate(src2.getImmediate()));
            } else {
                // 寄存器操作数
                int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
                addInst->addOperand(ARMOperand::createRegister(src2Reg));
            }
            
            result.push_back(std::move(addInst));
            break;
        }
        
        case MIR::MachineOpcode::SUB: {
            // 创建SUB指令
            auto subInst = std::make_unique<ARMInstruction>(ARMInstrType::SUB);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            subInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            subInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（寄存器或立即数）
            const auto& src2 = mirInst->getOperand(2);
            if (src2.isImmediate()) {
                // 立即数操作数
                subInst->addOperand(ARMOperand::createImmediate(src2.getImmediate()));
            } else {
                // 寄存器操作数
                int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
                subInst->addOperand(ARMOperand::createRegister(src2Reg));
            }
            
            result.push_back(std::move(subInst));
            break;
        }
        
        case MIR::MachineOpcode::MUL: {
            // 创建MUL指令
            auto mulInst = std::make_unique<ARMInstruction>(ARMInstrType::MUL);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            mulInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            mulInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            mulInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(mulInst));
            break;
        }
        
        case MIR::MachineOpcode::DIV: {
            // 创建SDIV指令（有符号除法）
            auto divInst = std::make_unique<ARMInstruction>(ARMInstrType::SDIV);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            divInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            divInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            divInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(divInst));
            break;
        }
        
        case MIR::MachineOpcode::MOVE: {
            // 创建MOV指令
            auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            movInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数（寄存器或立即数）
            const auto& src = mirInst->getOperand(1);
            if (src.isImmediate()) {
                // 立即数操作数
                movInst->addOperand(ARMOperand::createImmediate(src.getImmediate()));
            } else if (src.isRegister()) {
                // 寄存器操作数
                int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
                movInst->addOperand(ARMOperand::createRegister(srcReg));
            } else {
                Utils::Debug::warn("不支持的MOVE源操作数类型");
                return {}; // 返回空列表表示转换失败
            }
            
            result.push_back(std::move(movInst));
            break;
        }
        
        case MIR::MachineOpcode::RETURN: {
            // 创建RET指令
            auto retInst = std::make_unique<ARMInstruction>(ARMInstrType::RET);
            
            // 如果有返回值操作数，可以处理它
            if (mirInst->getNumOperands() > 0) {
                // ARM通常使用寄存器x0/w0作为返回值
                // 这里可以添加将返回值移动到适当寄存器的代码
                const auto& retValOp = mirInst->getOperand(0);
                if (retValOp.isRegister()) {
                    // 创建MOV指令将返回值移至x0
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    // x0是返回值寄存器
                    movInst->addOperand(ARMOperand::createRegister(static_cast<int>(::ARM::Register::X0)));
                    
                    // 源寄存器
                    int srcReg = retValOp.isVirtualRegister() ? retValOp.getVirtualReg() : retValOp.getPhysicalReg();
                    movInst->addOperand(ARMOperand::createRegister(srcReg));
                    
                    result.push_back(std::move(movInst));
                }
            }
            
            result.push_back(std::move(retInst));
            break;
        }
        
        // 其他指令类型的转换...
        // 这里只实现了几个基本的算术指令，完整实现需要处理所有MIR指令类型
        
        default:
            Utils::Debug::warn("未实现的MIR指令转换: " + std::to_string(static_cast<int>(mirInst->getOpcode())));
            break;
    }
    
    return result;
}

} // namespace ARM
} // namespace Target 