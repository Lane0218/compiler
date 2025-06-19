/**
 * @file ARMInstruction.cpp
 * @brief ARM指令和操作数表示的实现
 * 
 * 本文件实现了ARMInstruction.h中定义的ARM指令和操作数类。
 * 主要提供ARM指令的构建、格式化和操作功能，是代码生成的核心组件之一。
 * 
 * 主要实现包括：
 * - ARM指令构造和管理
 * - 操作数格式化为字符串
 * - 从MIR指令映射到ARM指令的转换逻辑
 * - 指令打印和表示方法
 * 
 * 这些实现使得编译器能够生成有效的ARM指令序列并输出可读的汇编代码。
 */
#include "target/arm/ARMInstruction.h"
#include "target/arm/ARM.h"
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
            // 实现移位操作数的字符串表示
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
    
    // 特殊处理条件分支指令BCOND
    if (type == ARMInstrType::BCOND) {
        // 使用条件分支专用格式
        std::string condStr = ::ARM::InstructionSet::getConditionCodeName(condition);
        std::transform(condStr.begin(), condStr.end(), condStr.begin(), ::tolower);
        oss << "b." << condStr;
    } else {
        oss << name;
        
        // 如果有条件码且不是AL（总是执行），则添加条件后缀
        if (condition != ARMCondition::AL) {
            std::string condStr = ::ARM::InstructionSet::getConditionCodeName(condition);
            std::transform(condStr.begin(), condStr.end(), condStr.begin(), ::tolower);
            oss << "." << condStr;
        }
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

// 从MIR指令创建ARM指令列表
std::vector<std::unique_ptr<ARMInstruction>> ARMInstruction::fromMIR(const MIR::MachineInstruction* mirInst) {
    return createARMInstructionsFromMIR(mirInst);
}

// 从MIR指令创建ARM指令列表
std::vector<std::unique_ptr<ARMInstruction>> createARMInstructionsFromMIR(const MIR::MachineInstruction* mirInst) {
    std::vector<std::unique_ptr<ARMInstruction>> result;
    
    if (!mirInst) {
        return result;
    }
    
    // 判断指令类型是否为浮点指令
    ::ARM::Opcode instrType;
    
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
        case MIR::MachineOpcode::ADD:
            instrType = ::ARM::Opcode::ADD;
            break;
        
        case MIR::MachineOpcode::SUB:
            instrType = ::ARM::Opcode::SUB;
            break;
        
        case MIR::MachineOpcode::MUL:
            instrType = ::ARM::Opcode::MUL;
            break;
        
        case MIR::MachineOpcode::DIV:
            instrType = ::ARM::Opcode::SDIV;
            break;
        
        case MIR::MachineOpcode::LOAD:
            instrType = ::ARM::Opcode::LDR;
            break;
        
        case MIR::MachineOpcode::STORE:
            instrType = ::ARM::Opcode::STR;
            break;
            
        case MIR::MachineOpcode::MOVE:
        case MIR::MachineOpcode::COPY:
            instrType = ::ARM::Opcode::MOV;
            break;
            
        default:
            // 未知指令类型，输出警告并返回空列表
            Utils::Debug::info("未支持的MIR指令类型: " + std::to_string(static_cast<int>(mirInst->getOpcode())));
            return result;
    }
    
    // 创建ARM指令
    auto armInst = std::make_unique<ARMInstruction>(instrType);
    
    // 转换操作数
    for (size_t i = 0; i < mirInst->getNumOperands(); ++i) {
        const auto& op = mirInst->getOperand(i);
        
        if (op.isRegister()) {
            int regNum = op.isVirtualRegister() ? op.getVirtualReg() : op.getPhysicalReg();
            armInst->addOperand(ARMOperand::createRegister(regNum));
        } else if (op.isImmediate()) {
            armInst->addOperand(ARMOperand::createImmediate(op.getImmediate()));
        } else if (op.isMemory()) {
            // 创建内存操作数
            // 对于MIR::MachineOperand，内存操作数通常有一个基址寄存器和一个偏移量
            // 这里我们假设基址寄存器是SP (29)，偏移量是立即数
            int baseReg = 29; // SP寄存器
            int offset = 0;
            
            // 如果有偏移量，获取偏移量
            if (op.isImmediate()) {
                offset = op.getImmediate();
            }
            
            armInst->addOperand(ARMOperand::createMemory(baseReg, offset));
        } else if (op.isBasicBlock()) {
            // 创建标签操作数
            std::string label = ".L" + op.getBasicBlock()->getName();
            armInst->addOperand(ARMOperand::createSymbol(label));
        } else {
            // 未知操作数类型，输出警告
            Utils::Debug::info("未支持的操作数类型: " + std::to_string(static_cast<int>(op.getType())));
            continue;
        }
    }
    
    result.push_back(std::move(armInst));
    return result;
}

} // namespace ARM
} // namespace Target 