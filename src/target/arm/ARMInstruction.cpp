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
#include <algorithm> // 用于std::transform

namespace Target {
namespace ARM {

ARMInstruction::ARMInstruction(ARMInstrType type) 
    : type(type), condition(ARMCondition::AL) {}

std::string ARMOperand::toString() const {
    std::ostringstream oss;
    
    // // 如果是被标记为alloca的操作数，特殊处理
    // if (isRegister() && isAlloca()) {
    //     // 将alloca操作数表示为帧指针相对偏移
    //     oss << "[x29, #-" << value << "]";
    //     return oss.str();
    // }
    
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
            // 特殊寄存器：31号寄存器，根据isSP标志区分sp和xzr
            else if (value == 31) {
                if (isSP) {
                    oss << "sp";  // 栈指针
                } else {
                    oss << "xzr"; // 零寄存器
                }
            }
            else if (value >= 100) { // 虚拟寄存器
                // 直接打印虚拟寄存器，不输出警告
                oss << "v" << (value - 100);
            }
            else if (value >= 0 && value < 100) { // 物理寄存器
                // 对于物理寄存器，简单地打印为数字形式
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
            } else if (value == 31) {
                if (isSP) {
                    oss << "sp";  // 栈指针
                } else {
                    oss << "xzr"; // 零寄存器
                }
            } else if (value >= 100) { // 虚拟寄存器
                // 直接打印虚拟寄存器，不输出警告
                oss << "v" << (value - 100);
            } else if (value >= 0 && value < 100) { // 物理寄存器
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

std::string ARMOperand::toStringR(ARMModule* module,ARMFunction* funct) const {
    std::ostringstream oss;
    
    // // 如果是被标记为alloca的操作数，特殊处理
    // if (isRegister() && isAlloca()) {
    //     // 将alloca操作数表示为帧指针相对偏移
    //     int offset = module ? module->getVarOffset(funct, value) : 0;
    //     if (offset > 0) {
    //         oss << "[x29, #-" << offset << "]";
    //     } else {
    //         // 如果没有有效偏移，使用默认表示
    //         oss << "[x29, #-" << value << "]";
    //     }
    //     return oss.str();
    // }
    
    switch (type) {
        case ARMOperandType::REGISTER:
            // 如果是X0-X30，直接打印xNN
            if(ifAlloca)
                Utils::Debug::warn("Alloca: " + std::to_string(value));
            if (value >= static_cast<int>(::ARM::Register::X0) && value <= static_cast<int>(::ARM::Register::X30)) {
                oss << "x" << (value - static_cast<int>(::ARM::Register::X0));
            }
            // 如果是V0-V31，打印为sNN (标量单精度浮点)
            else if (value >= static_cast<int>(::ARM::Register::V0) && value <= static_cast<int>(::ARM::Register::V31)) {
                oss << "s" << (value - static_cast<int>(::ARM::Register::V0));
            }
            // 特殊寄存器：31号寄存器，根据isSP标志区分sp和xzr
            else if (value == 31) {
                if (isSP) {
                    oss << "sp";  // 栈指针
                } else {
                    oss << "xzr"; // 零寄存器
                }
            }
            else if (value >= 100) { // 虚拟寄存器
                // 虚拟寄存器不应该出现在这里，因为已经进行了寄存器分配
                // 但是为了调试目的，仍然保留虚拟寄存器的输出格式
                int offset=module->getVarOffset(funct,value);
                Utils::Debug::warn("offset:" + std::to_string(offset));
                if(!ifAlloca)
                {
                    Utils::Debug::warn("在toString中发现未分配的虚拟寄存器: v" + std::to_string(value - 100));
                    oss << "v" << (value - 100);
                }
                else
                {
                    if(offset!=0)
                        oss <<"[x29,#"<<offset<<"]";
                    else
                        oss <<"[x29]";
                }
            }
            else if (value >= 0 && value < 100) { // 物理寄存器
                // 对于物理寄存器，简单地打印为数字形式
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
            } else if (value == 31) {
                if (isSP) {
                    oss << "sp";  // 栈指针
                } else {
                    oss << "xzr"; // 零寄存器
                }
            } else if (value >= 100) { // 虚拟寄存器
                // 虚拟寄存器不应该出现在这里，因为已经进行了寄存器分配
                Utils::Debug::warn("在内存操作数中发现未分配的虚拟寄存器: v" + std::to_string(value - 100));
                oss << "v" << (value - 100);
            } else if (value >= 0 && value < 100) { // 物理寄存器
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

void ARMInstruction::replaceVirtualRegisters(const std::map<int, ::ARM::Register>& regMapping) {
    // 遍历所有操作数
    for (size_t i = 0; i < operands.size(); ++i) {
        ARMOperand& op = operands[i];
        
        // 处理寄存器类型的操作数
        if (op.isRegister()) {
            // 跳过被标记为alloca的操作数
            if (op.isAlloca()) {
                continue;
            }
            
            int regNum = static_cast<int>(op.getValue());
            
            // 检查是否为虚拟寄存器（编号大于等于100）
            if (regNum >= 100) {
                // 在映射表中查找对应的物理寄存器
                auto it = regMapping.find(regNum);
                if (it != regMapping.end()) {
                    // 创建新的物理寄存器操作数并替换
                    ::ARM::Register physReg = it->second;
                    ARMOperand newOp = ARMOperand::createRegister(static_cast<int>(physReg));
                    operands[i] = newOp;
                    
                    Utils::Debug::verbose("替换虚拟寄存器 v" + std::to_string(regNum - 100) + 
                                        " 为物理寄存器 " + ::ARM::RegisterInfo::getName(physReg));
                } else {
                    Utils::Debug::error("虚拟寄存器 v" + std::to_string(regNum - 100) + 
                                     " 没有对应的物理寄存器映射");
                }
            }
        }
        // 处理内存操作数的基址寄存器
        else if (op.isMemory()) {
            int baseReg = static_cast<int>(op.getValue());
            int offset = op.getOffset();
            
            // 如果基址寄存器是虚拟寄存器，需要替换
            if (baseReg >= 100) {
                auto it = regMapping.find(baseReg);
                if (it != regMapping.end()) {
                    // 创建新的内存操作数，使用物理寄存器作为基址
                    ::ARM::Register physReg = it->second;
                    ARMOperand newOp = ARMOperand::createMemory(static_cast<int>(physReg), offset);
                    operands[i] = newOp;
                    
                    Utils::Debug::verbose("替换内存操作数中的虚拟寄存器 v" + std::to_string(baseReg - 100) + 
                                        " 为物理寄存器 " + ::ARM::RegisterInfo::getName(physReg));
                } else {
                    Utils::Debug::error("内存操作数中的虚拟寄存器 v" + std::to_string(baseReg - 100) + 
                                     " 没有对应的物理寄存器映射");
                    
                    // 如果找不到映射，将基址寄存器替换为帧指针，避免未替换的虚拟寄存器
                    ARMOperand newOp = ARMOperand::createMemory(static_cast<int>(::ARM::Register::FP), 0);
                    operands[i] = newOp;
                    Utils::Debug::warn("将未映射的内存基址寄存器替换为帧指针 [fp]");
                }
            }
        }
    }
}

std::string ARMInstruction::toString() const {
    std::ostringstream oss;
    
    // 获取指令名称
    //Utils::Debug::warn("1");
    std::string name = ::ARM::InstructionSet::getOpcodeName(type);
    //Utils::Debug::warn("2");
    // 转换为小写
    std::transform(name.begin(), name.end(), name.begin(), ::tolower);
    //Utils::Debug::warn("3");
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
        //Utils::Debug::warn("3");
        oss << operands[i].toString();
        //Utils::Debug::warn("4");
        // 特殊处理MOVZ和MOVK指令的移位参数
        if ((type == ARMInstrType::MOVZ || type == ARMInstrType::MOVK) && i == 1 && i + 1 < operands.size()) {
            // 第三个操作数是移位值
            oss << ", lsl #" << operands[i+1].getValue();
            i++; // 跳过下一个操作数，因为已经处理过了
        }
    }
    
    return oss.str();
}

std::string ARMInstruction::toStringR(ARMModule* module,ARMFunction* funct) const {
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
        oss << operands[i].toStringR(module,funct);
        
        // 特殊处理MOVZ和MOVK指令的移位参数
        if ((type == ARMInstrType::MOVZ || type == ARMInstrType::MOVK) && i == 1 && i + 1 < operands.size()) {
            // 第三个操作数是移位值
            oss << ", lsl #" << operands[i+1].getValue();
            i++; // 跳过下一个操作数，因为已经处理过了
        }
    }
    
    return oss.str();
}

} // namespace ARM
} // namespace Target 