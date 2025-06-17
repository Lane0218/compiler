#include "target/arm/ARMInstruction.h"
#include "target/arm/ARMInstructionSet.h"
#include "target/arm/ARMRegisterInfo.h"
#include "utils/Debug.h"
#include <sstream>
#include <cassert>
#include <algorithm> // 添加这个头文件以支持std::transform

namespace Target {
namespace ARM {

ARMInstruction::ARMInstruction(ARMInstrType type) 
    : type(type), condition(ARMCondition::AL) {}

std::string ARMOperand::toString() const {
    std::ostringstream oss;
    
    switch (type) {
        case ARMOperandType::REGISTER:
            // 如果是X0-X30，直接打印xNN
            if (value >= static_cast<int>(::ARM::Register::X0) && value <= static_cast<int>(::ARM::Register::X30)) {
                oss << "x" << (value - static_cast<int>(::ARM::Register::X0));
            }
            // 如果是V0-V31，打印为sNN (标量单精度浮点)
            else if (value >= static_cast<int>(::ARM::Register::V0) && value <= static_cast<int>(::ARM::Register::V31)) {
                oss << "s" << (value - static_cast<int>(::ARM::Register::V0));
            }
            // 特殊寄存器
            else if (value == static_cast<int>(::ARM::Register::SP)) {
                oss << "sp";
            }
            else if (value == static_cast<int>(::ARM::Register::XZR)) {
                oss << "xzr";
            }
            else if (value >= 0 && value < 1000) { // 虚拟寄存器
                // 对于虚拟寄存器，简单地打印为数字形式
                oss << "x" << value;
            }
            else {
                oss << "UNKNOWN_REG(" << value << ")";
            }
            break;
            
        case ARMOperandType::IMMEDIATE:
            oss << "#" << value;
            break;
            
        case ARMOperandType::MEMORY:
            oss << "[";
            // 打印基址寄存器
            if (value >= static_cast<int>(::ARM::Register::X0) && value <= static_cast<int>(::ARM::Register::X30)) {
                oss << "x" << (value - static_cast<int>(::ARM::Register::X0));
            } else if (value == static_cast<int>(::ARM::Register::SP)) {
                oss << "sp";
            } else if (value >= 0 && value < 1000) { // 虚拟寄存器
                oss << "x" << value;
            } else {
                oss << "UNKNOWN_REG(" << value << ")";
            }
            
            // 如果有偏移量，打印偏移量
            if (offset != 0) {
                oss << ", #" << offset;
            }
            
            oss << "]";
            break;
            
        case ARMOperandType::LABEL:
            oss << label;
            break;
            
        case ARMOperandType::CONDITION:
            // 打印条件码
            {
                std::string condName = ::ARM::InstructionSet::getConditionCodeName(static_cast<ARMCondition>(value));
                std::transform(condName.begin(), condName.end(), condName.begin(), ::tolower);
                oss << condName;
            }
            break;
            
        case ARMOperandType::SHIFT:
            // TODO: 实现移位操作数的字符串表示
            oss << "shift(" << value << ", " << shift << ")";
            break;
            
        case ARMOperandType::NONE:
        default:
            oss << "NONE";
            break;
    }
    
    return oss.str();
}

std::string ARMInstruction::toString() const {
    std::ostringstream oss;
    
    // 获取指令名称
    std::string name = ::ARM::InstructionSet::getOpcodeName(type);
    
    // 转换为小写
    std::transform(name.begin(), name.end(), name.begin(), ::tolower);
    oss << name;
    
    // 如果有条件码且不是AL（总是执行），则添加条件后缀
    if (condition != ARMCondition::AL && type != ARMInstrType::BCOND) {
        std::string condStr = ::ARM::InstructionSet::getConditionCodeName(condition);
        std::transform(condStr.begin(), condStr.end(), condStr.begin(), ::tolower);
        oss << "." << condStr;
    }
    
    // 添加操作数
    for (size_t i = 0; i < operands.size(); ++i) {
        if (i == 0) {
            oss << " ";
        } else {
            oss << ", ";
        }
        oss << operands[i].toString();
        
        // 特殊处理MOVZ和MOVK指令的移位参数
        if ((type == ARMInstrType::MOVZ || type == ARMInstrType::MOVK) && i == 1 && i + 1 < operands.size()) {
            // 第三个操作数是移位值
            oss << ", lsl #" << operands[i+1].getValue();
            i++; // 跳过下一个操作数，因为已经处理过了
        }
    }
    
    return oss.str();
}

std::vector<std::unique_ptr<ARMInstruction>> ARMInstruction::fromMIR(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> result;
    
    // 判断指令类型是否为浮点指令
    ARMInstrType instrType = static_cast<ARMInstrType>(mirInst->getOpcode());
    bool isFloatInst = ::ARM::InstructionSet::isFloatingPoint(static_cast<::ARM::Opcode>(instrType));
    
    // 添加调试信息，输出MIR指令的详细信息
    Utils::Debug::info("转换MIR指令: " + mirInst->toString() + ", 操作码=" + 
                      std::to_string(static_cast<int>(mirInst->getOpcode())) + 
                      ", 操作数数量=" + std::to_string(mirInst->getNumOperands()));
    
    // 对于每个操作数添加详细信息
    for (size_t i = 0; i < mirInst->getNumOperands(); ++i) {
        const auto& op = mirInst->getOperand(i);
        std::string opStr = "操作数[" + std::to_string(i) + "]: 类型=";
        if (op.isRegister()) {
            opStr += "寄存器, ";
            if (op.isVirtualRegister()) {
                opStr += "虚拟寄存器=" + std::to_string(op.getVirtualReg());
            } else {
                opStr += "物理寄存器=" + std::to_string(op.getPhysicalReg());
            }
            opStr += ", 寄存器类型=" + std::to_string(static_cast<int>(op.getRegType()));
        } else if (op.isImmediate()) {
            opStr += "立即数, 值=" + std::to_string(op.getImmediate());
        } else {
            opStr += "其他类型";
        }
        Utils::Debug::info(opStr);
    }
    
    // 根据MIR指令类型选择对应的ARM指令
    switch (mirInst->getOpcode()) {
        case MIR::MachineOpcode::ADD: {
            // 创建ADD指令
            auto addInst = std::make_unique<ARMInstruction>(ARMInstrType::ADD);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            // 整型寄存器使用X系列
            if (!dest.isVirtualRegister() && dest.getRegType() == MIR::VRegType::Integer) {
                // 如果是物理寄存器，确保在X寄存器范围
                destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
            }
            addInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            if (!src1.isVirtualRegister() && src1.getRegType() == MIR::VRegType::Integer) {
                src1Reg = static_cast<int>(::ARM::Register::X0) + (src1Reg % 31);
            }
            addInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（寄存器或立即数）
            const auto& src2 = mirInst->getOperand(2);
            if (src2.isImmediate()) {
                // 立即数操作数
                addInst->addOperand(ARMOperand::createImmediate(src2.getImmediate()));
            } else {
                // 寄存器操作数
                int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
                if (!src2.isVirtualRegister() && src2.getRegType() == MIR::VRegType::Integer) {
                    src2Reg = static_cast<int>(::ARM::Register::X0) + (src2Reg % 31);
                }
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
            if (!dest.isVirtualRegister() && dest.getRegType() == MIR::VRegType::Integer) {
                destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
            }
            subInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            if (!src1.isVirtualRegister() && src1.getRegType() == MIR::VRegType::Integer) {
                src1Reg = static_cast<int>(::ARM::Register::X0) + (src1Reg % 31);
            }
            subInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（寄存器或立即数）
            const auto& src2 = mirInst->getOperand(2);
            if (src2.isImmediate()) {
                // 立即数操作数
                subInst->addOperand(ARMOperand::createImmediate(src2.getImmediate()));
            } else {
                // 寄存器操作数
                int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
                if (!src2.isVirtualRegister() && src2.getRegType() == MIR::VRegType::Integer) {
                    src2Reg = static_cast<int>(::ARM::Register::X0) + (src2Reg % 31);
                }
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
            if (!dest.isVirtualRegister() && dest.getRegType() == MIR::VRegType::Integer) {
                destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
            }
            mulInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            if (!src1.isVirtualRegister() && src1.getRegType() == MIR::VRegType::Integer) {
                src1Reg = static_cast<int>(::ARM::Register::X0) + (src1Reg % 31);
            }
            mulInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            if (!src2.isVirtualRegister() && src2.getRegType() == MIR::VRegType::Integer) {
                src2Reg = static_cast<int>(::ARM::Register::X0) + (src2Reg % 31);
            }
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
            if (!dest.isVirtualRegister() && dest.getRegType() == MIR::VRegType::Integer) {
                destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
            }
            divInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            if (!src1.isVirtualRegister() && src1.getRegType() == MIR::VRegType::Integer) {
                src1Reg = static_cast<int>(::ARM::Register::X0) + (src1Reg % 31);
            }
            divInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            if (!src2.isVirtualRegister() && src2.getRegType() == MIR::VRegType::Integer) {
                src2Reg = static_cast<int>(::ARM::Register::X0) + (src2Reg % 31);
            }
            divInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(divInst));
            break;
        }
        
        case MIR::MachineOpcode::MOVE: {
            // 检查是否有移位参数，这可能表明这是一个MOVZ或MOVK指令
            bool hasMoveWithShift = mirInst->getNumOperands() >= 3 && mirInst->getOperand(2).isImmediate();
            
            if (hasMoveWithShift) {
                // 获取移位值
                int shiftValue = mirInst->getOperand(2).getImmediate();
                Utils::Debug::info("检测到带移位的MOVE指令，移位值=" + std::to_string(shiftValue));
                
                // 检查是否是MOVZ或MOVK指令
                if (shiftValue == 0) {
                    // 这是一个MOVZ指令（第一个16位片段，清零其他位）
                    auto movzInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVZ);
                    
                    // 添加目标寄存器操作数
                    const auto& dest = mirInst->getOperand(0);
                    int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
                    movzInst->addOperand(ARMOperand::createRegister(destReg));
                    
                    // 添加立即数操作数
                    const auto& imm = mirInst->getOperand(1);
                    movzInst->addOperand(ARMOperand::createImmediate(imm.getImmediate()));
                    
                    // 添加移位操作数
                    movzInst->addOperand(ARMOperand::createImmediate(shiftValue));
                    
                    Utils::Debug::info("创建MOVZ指令: " + movzInst->toString() + 
                                     ", 类型=" + std::to_string(static_cast<int>(ARMInstrType::MOVZ)));
                    
                    result.push_back(std::move(movzInst));
                } else {
                    // 这是一个MOVK指令（保持其他位不变，仅修改指定16位片段）
                    auto movkInst = std::make_unique<ARMInstruction>(ARMInstrType::MOVK);
                    
                    // 添加目标寄存器操作数
                    const auto& dest = mirInst->getOperand(0);
                    int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
                    movkInst->addOperand(ARMOperand::createRegister(destReg));
                    
                    // 添加立即数操作数
                    const auto& imm = mirInst->getOperand(1);
                    movkInst->addOperand(ARMOperand::createImmediate(imm.getImmediate()));
                    
                    // 添加移位操作数
                    movkInst->addOperand(ARMOperand::createImmediate(shiftValue));
                    
                    Utils::Debug::info("创建MOVK指令: " + movkInst->toString() + 
                                     ", 类型=" + std::to_string(static_cast<int>(ARMInstrType::MOVK)));
                    
                    result.push_back(std::move(movkInst));
                }
            } else {
                // 这是一个普通的MOV指令
                // 创建MOV指令
                auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                
                // 添加目标寄存器操作数
                const auto& dest = mirInst->getOperand(0);
                int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
                
                // 根据寄存器类型选择正确的寄存器范围
                if (!dest.isVirtualRegister()) {
                    if (dest.getRegType() == MIR::VRegType::Float) {
                        // 浮点寄存器使用V系列
                        destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
                    } else {
                        // 整型寄存器使用X系列
                        destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
                    }
                }
                movInst->addOperand(ARMOperand::createRegister(destReg));
                
                // 添加源操作数（寄存器或立即数）
                const auto& src = mirInst->getOperand(1);
                if (src.isImmediate()) {
                    // 立即数操作数
                    movInst->addOperand(ARMOperand::createImmediate(src.getImmediate()));
                } else if (src.isRegister()) {
                    // 寄存器操作数
                    int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
                    
                    // 根据寄存器类型选择正确的寄存器范围
                    if (!src.isVirtualRegister()) {
                        if (src.getRegType() == MIR::VRegType::Float) {
                            // 浮点寄存器使用V系列
                            srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
                        } else {
                            // 整型寄存器使用X系列
                            srcReg = static_cast<int>(::ARM::Register::X0) + (srcReg % 31);
                        }
                    }
                    movInst->addOperand(ARMOperand::createRegister(srcReg));
                } else {
                    Utils::Debug::warn("不支持的MOVE源操作数类型");
                    return {}; // 返回空列表表示转换失败
                }
                
                result.push_back(std::move(movInst));
            }
            break;
        }
        
        case MIR::MachineOpcode::RETURN: {
            // 如果有返回值操作数，处理它
            if (mirInst->getNumOperands() > 0) {
                // ARM通常使用寄存器x0/w0作为返回值
                const auto& retValOp = mirInst->getOperand(0);
                if (retValOp.isRegister()) {
                    // 创建MOV指令将返回值移至x0
                    auto movInst = std::make_unique<ARMInstruction>(ARMInstrType::MOV);
                    
                    // 根据返回值类型选择正确的返回寄存器(x0或v0)
                    bool isFloatRet = retValOp.getRegType() == MIR::VRegType::Float;
                    ::ARM::Register retReg = ::ARM::RegisterInfo::getReturnRegister(isFloatRet);
                    movInst->addOperand(ARMOperand::createRegister(static_cast<int>(retReg)));
                    
                    // 源寄存器
                    int srcReg = retValOp.isVirtualRegister() ? retValOp.getVirtualReg() : retValOp.getPhysicalReg();
                    
                    // 如果是物理寄存器，确保使用正确的寄存器系列
                    if (!retValOp.isVirtualRegister()) {
                        if (isFloatRet) {
                            // 浮点寄存器使用V系列
                            srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
                        } else {
                            // 整型寄存器使用X系列
                            srcReg = static_cast<int>(::ARM::Register::X0) + (srcReg % 31);
                        }
                    }
                    movInst->addOperand(ARMOperand::createRegister(srcReg));
                    
                    result.push_back(std::move(movInst));
                }
            }
            
            // 创建RET指令
            auto retInst = std::make_unique<ARMInstruction>(ARMInstrType::RET);
            result.push_back(std::move(retInst));
            break;
        }
        
        // 浮点指令部分
        case MIR::MachineOpcode::FADD: {
            // 创建FADD指令
            auto faddInst = std::make_unique<ARMInstruction>(ARMInstrType::FADD);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            faddInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src1.isVirtualRegister()) {
                src1Reg = static_cast<int>(::ARM::Register::V0) + (src1Reg % 32);
            }
            faddInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src2.isVirtualRegister()) {
                src2Reg = static_cast<int>(::ARM::Register::V0) + (src2Reg % 32);
            }
            faddInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(faddInst));
            break;
        }
        
        case MIR::MachineOpcode::FSUB: {
            // 创建FSUB指令
            auto fsubInst = std::make_unique<ARMInstruction>(ARMInstrType::FSUB);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fsubInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src1.isVirtualRegister()) {
                src1Reg = static_cast<int>(::ARM::Register::V0) + (src1Reg % 32);
            }
            fsubInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src2.isVirtualRegister()) {
                src2Reg = static_cast<int>(::ARM::Register::V0) + (src2Reg % 32);
            }
            fsubInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(fsubInst));
            break;
        }
        
        case MIR::MachineOpcode::FMUL: {
            // 创建FMUL指令
            auto fmulInst = std::make_unique<ARMInstruction>(ARMInstrType::FMUL);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fmulInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src1.isVirtualRegister()) {
                src1Reg = static_cast<int>(::ARM::Register::V0) + (src1Reg % 32);
            }
            fmulInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src2.isVirtualRegister()) {
                src2Reg = static_cast<int>(::ARM::Register::V0) + (src2Reg % 32);
            }
            fmulInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(fmulInst));
            break;
        }
        
        case MIR::MachineOpcode::FDIV: {
            // 创建FDIV指令
            auto fdivInst = std::make_unique<ARMInstruction>(ARMInstrType::FDIV);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fdivInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(1);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src1.isVirtualRegister()) {
                src1Reg = static_cast<int>(::ARM::Register::V0) + (src1Reg % 32);
            }
            fdivInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(2);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src2.isVirtualRegister()) {
                src2Reg = static_cast<int>(::ARM::Register::V0) + (src2Reg % 32);
            }
            fdivInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(fdivInst));
            break;
        }
        
        case MIR::MachineOpcode::FCMP: {
            // 创建FCMP指令
            auto fcmpInst = std::make_unique<ARMInstruction>(ARMInstrType::FCMP);
            
            // 添加源寄存器操作数
            const auto& src1 = mirInst->getOperand(0);
            int src1Reg = src1.isVirtualRegister() ? src1.getVirtualReg() : src1.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src1.isVirtualRegister()) {
                src1Reg = static_cast<int>(::ARM::Register::V0) + (src1Reg % 32);
            }
            fcmpInst->addOperand(ARMOperand::createRegister(src1Reg));
            
            // 添加第二个源操作数（必须是寄存器）
            const auto& src2 = mirInst->getOperand(1);
            int src2Reg = src2.isVirtualRegister() ? src2.getVirtualReg() : src2.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src2.isVirtualRegister()) {
                src2Reg = static_cast<int>(::ARM::Register::V0) + (src2Reg % 32);
            }
            fcmpInst->addOperand(ARMOperand::createRegister(src2Reg));
            
            result.push_back(std::move(fcmpInst));
            break;
        }
        
        case MIR::MachineOpcode::FMOV: {
            // 创建FMOV指令
            auto fmovInst = std::make_unique<ARMInstruction>(ARMInstrType::FMOV);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fmovInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数（寄存器或立即数）
            const auto& src = mirInst->getOperand(1);
            if (src.isImmediate()) {
                // 浮点立即数操作数
                fmovInst->addOperand(ARMOperand::createImmediate(src.getImmediate()));
            } else if (src.isRegister()) {
                // 寄存器操作数
                int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
                
                // 如果是物理寄存器，确保使用V寄存器范围
                if (!src.isVirtualRegister()) {
                    srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
                }
                fmovInst->addOperand(ARMOperand::createRegister(srcReg));
            } else {
                Utils::Debug::warn("不支持的FMOV源操作数类型");
                return {}; // 返回空列表表示转换失败
            }
            
            result.push_back(std::move(fmovInst));
            break;
        }
        
        case MIR::MachineOpcode::FCVT: {
            // 创建FCVT指令 (整数转浮点)
            auto fcvtInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVT);
            
            // 添加目标寄存器操作数 (浮点寄存器)
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fcvtInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数 (整数寄存器)
            const auto& src = mirInst->getOperand(1);
            int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用X寄存器范围
            if (!src.isVirtualRegister()) {
                srcReg = static_cast<int>(::ARM::Register::X0) + (srcReg % 31);
            }
            fcvtInst->addOperand(ARMOperand::createRegister(srcReg));
            
            result.push_back(std::move(fcvtInst));
            break;
        }
        
        case MIR::MachineOpcode::FCVTZS: {
            // 创建FCVTZS指令 (浮点转整数，向零舍入)
            auto fcvtzsInst = std::make_unique<ARMInstruction>(ARMInstrType::FCVTZS);
            
            // 添加目标寄存器操作数 (整数寄存器)
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用X寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::X0) + (destReg % 31);
            }
            fcvtzsInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数 (浮点寄存器)
            const auto& src = mirInst->getOperand(1);
            int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src.isVirtualRegister()) {
                srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
            }
            fcvtzsInst->addOperand(ARMOperand::createRegister(srcReg));
            
            result.push_back(std::move(fcvtzsInst));
            break;
        }
        
        case MIR::MachineOpcode::FABS: {
            // 创建FABS指令
            auto fabsInst = std::make_unique<ARMInstruction>(ARMInstrType::FABS);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fabsInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数
            const auto& src = mirInst->getOperand(1);
            int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src.isVirtualRegister()) {
                srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
            }
            fabsInst->addOperand(ARMOperand::createRegister(srcReg));
            
            result.push_back(std::move(fabsInst));
            break;
        }
        
        case MIR::MachineOpcode::FNEG: {
            // 创建FNEG指令
            auto fnegInst = std::make_unique<ARMInstruction>(ARMInstrType::FNEG);
            
            // 添加目标寄存器操作数
            const auto& dest = mirInst->getOperand(0);
            int destReg = dest.isVirtualRegister() ? dest.getVirtualReg() : dest.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!dest.isVirtualRegister()) {
                destReg = static_cast<int>(::ARM::Register::V0) + (destReg % 32);
            }
            fnegInst->addOperand(ARMOperand::createRegister(destReg));
            
            // 添加源操作数
            const auto& src = mirInst->getOperand(1);
            int srcReg = src.isVirtualRegister() ? src.getVirtualReg() : src.getPhysicalReg();
            
            // 如果是物理寄存器，确保使用V寄存器范围
            if (!src.isVirtualRegister()) {
                srcReg = static_cast<int>(::ARM::Register::V0) + (srcReg % 32);
            }
            fnegInst->addOperand(ARMOperand::createRegister(srcReg));
            
            result.push_back(std::move(fnegInst));
            break;
        }
        
        // 其他指令类型的转换...
        // 这里只实现了几个基本的算术指令，完整实现需要处理所有MIR指令类型
        
        default:
            Utils::Debug::warn("不支持的MIR指令类型: " + std::to_string(static_cast<int>(mirInst->getOpcode())));
            break;
    }
    
    return result;
}

} // namespace ARM
} // namespace Target 