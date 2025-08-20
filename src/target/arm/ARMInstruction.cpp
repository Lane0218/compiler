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
#include "ARMInstruction.h"
#include "ARM.h"
#include "ARMInstructionSet.h"
#include "Debug.h"
#include <sstream>
#include <cassert>
#include <algorithm> // 用于std::transform

namespace Target {
namespace ARM {

ARMFunction* ARMInstruction::getParentFunction() const {
    if (parent) {
        return parent->getParent();
    }
    return nullptr;
}

ARMInstruction::ARMInstruction(ARMInstrType type) : type(type), condition(ARMCondition::AL), shift(0), parent(nullptr) {
}

/**
 * @brief 检查指令是否修改指定寄存器
 * 
 * @param regNum 要检查的寄存器编号
 * @return true 如果指令修改了该寄存器，否则为false
 */
bool ARMInstruction::modifiesRegister(int regNum) const {
    // 大多数ARM指令在第一个操作数修改寄存器值
    if (operands.empty()) {
        return false;
    }
    
    // 检查指令类型，决定哪些操作数是目标操作数（被修改的）
    switch (type) {
        case ARMInstrType::MOV:
        case ARMInstrType::MOVZ:
        case ARMInstrType::MOVK:
        case ARMInstrType::MOVN:
        case ARMInstrType::ADD:
        case ARMInstrType::SUB:
        case ARMInstrType::MUL:
        case ARMInstrType::SDIV:
        case ARMInstrType::LDR:
        case ARMInstrType::ADRP:
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
        case ARMInstrType::FABS:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCVT:
        case ARMInstrType::FCVTZS:
        case ARMInstrType::NEG:
        case ARMInstrType::FNEG:
            // 这些指令修改第一个操作数
            if (operands[0].isRegister() && operands[0].getValue() == regNum) {
                return true;
            }
            break;
            
        case ARMInstrType::LDP:
            // LDP修改前两个操作数
            if ((operands.size() > 0 && operands[0].isRegister() && operands[0].getValue() == regNum) ||
                (operands.size() > 1 && operands[1].isRegister() && operands[1].getValue() == regNum)) {
                return true;
            }
            break;
            
        case ARMInstrType::BL:
            // 函数调用可能修改r0-r7和r12
            if (regNum >= 0 && regNum <= 7) {
                return true; // 假设可能修改所有参数寄存器和返回值寄存器
            }
            if (regNum == 12) {
                return true; // IP寄存器
            }
            break;
            
        case ARMInstrType::STR:
        case ARMInstrType::STP:
        case ARMInstrType::B:
        case ARMInstrType::BCOND:
        case ARMInstrType::CBZ:
        case ARMInstrType::CBNZ:
        case ARMInstrType::CMP:
        case ARMInstrType::FCMP:
        case ARMInstrType::RET:
            // 这些指令不修改任何寄存器
            return false;
            
        default:
            // 对于其他指令，保守地假设它们可能修改第一个操作数
            Utils::Debug::error("ARMInstruction::modifiesRegister中未处理的指令类型: " +
                               std::to_string(static_cast<int>(type)) +
                               " (需要在modifiesRegister方法中添加具体的处理逻辑)");
            if (!operands.empty() && operands[0].isRegister() && operands[0].getValue() == regNum) {
                return true;
            }
            break;
    }
    
    return false;
}

std::string ARMOperand::toStringR(ARMModule* module,ARMFunction* funct) const {
    std::ostringstream oss;

    switch (type) {
        case ARMOperandType::REGISTER:
            // 移除ifAlloca的处理逻辑，因为这会导致STR指令的源操作数被错误地转换为内存地址格式
            // alloca替换应该在ReplaceAllocas阶段完成，而不是在字符串化阶段

            // 处理两种物理寄存器来源：
            // 1. 虚拟寄存器模块的物理寄存器（负数编号）
            // 2. 寄存器分配器分配的物理寄存器（0-31编号）

            if (RegisterManager::isPhysicalRegister(value)) {
                // 处理新的物理寄存器系统（负数编号）
                if (RegisterManager::isPhysicalGPR(value)) {
                    int physNum = value - RegID::PHYS_GPR_BASE;
                    if (physNum == 31) { // x31 始终是零寄存器
                        oss << (regType == ARMRegType::INTEGER ? "wzr" : "xzr");
                    } else {
                        // 根据寄存器类型使用不同前缀
                        switch (regType) {
                            case ARMRegType::INTEGER:
                                oss << "w" << physNum;
                                break;
                            case ARMRegType::POINTER:
                            default:
                                oss << "x" << physNum;
                                break;
                        }
                    }
                } else if (RegisterManager::isStackPointer(value)) {
                    // 栈指针寄存器
                    oss << "sp";
                } else if (RegisterManager::isPhysicalFPR(value)) {
                    int physNum = value - RegID::PHYS_FPR_BASE;
                    oss << "s" << physNum; // 浮点寄存器
                }
            }
            else if (value >= 0 && value <= 31) {
                // 情况：寄存器分配器分配的物理寄存器（0-31编号）
                // 这种情况下，31表示零寄存器，栈指针有专用编号-33
                if (value == 31) {
                    oss << (regType == ARMRegType::INTEGER ? "wzr" : "xzr"); // 零寄存器
                } else {
                    // 根据寄存器类型使用不同前缀
                    switch (regType) {
                        case ARMRegType::INTEGER:
                            oss << "w" << value;
                            break;
                        case ARMRegType::FLOAT:
                            oss << "s" << value;
                            break;
                        case ARMRegType::POINTER:
                        default:
                            oss << "x" << value;
                            break;
                    }
                }
            }
            else if (RegisterManager::isAllocatedRegister(value)) {
                // 情况3：真正的虚拟寄存器（>=100）
                oss << "vreg" << value;
            }
            else {
                // 情况4：未知寄存器类型
                oss << "unknown_reg" << value;
            }
            break;
            
        case ARMOperandType::IMMEDIATE:
            oss << "#" << value;
            break;
            
        case ARMOperandType::MEMORY:
        {
            oss << "[";
            // 内存基址寄存器总是使用x寄存器(64位地址)
            if (RegisterManager::isPhysicalRegister(value)) {
                // 处理物理寄存器（负数编号）
                if (RegisterManager::isPhysicalGPR(value)) {
                    int physNum = value - RegID::PHYS_GPR_BASE;
                    oss << "x" << physNum;
                } else if (RegisterManager::isStackPointer(value)) {
                    // 栈指针寄存器
                    oss << "sp";
                } else if (RegisterManager::isPhysicalFPR(value)) {
                    int physNum = value - RegID::PHYS_FPR_BASE;
                    oss << "x" << physNum; // 内存地址仍使用x寄存器
                }
            } else if (value >= 0 && value <= 31) {
                // 处理寄存器分配器分配的物理寄存器（0-31编号）
                if (value == 31) {
                    // 在内存操作数中，寄存器31总是栈指针，不是零寄存器
                    oss << "sp";
                } else {
                    oss << "x" << value;
                }
            } else if (RegisterManager::isAllocatedRegister(value)) {
                // 虚拟寄存器
                oss << "vreg" << value;
            } else {
                // 未知寄存器类型
                oss << "unknown_reg" << value;
            }

            // 处理偏移量
            int actualOffset = offset;

            // 栈参数偏移量修正现在在ARM指令选择阶段完成
            // 这里不再需要特殊处理

            // 检查偏移量是否在ARM64指令的立即数范围内
            // 对于LDR/STR指令，偏移量范围通常是-256到+255（字节访问）或-4095到+4095（字访问）
            // 但为了安全起见，我们使用更保守的范围：-256到+252（4字节对齐）
            if (actualOffset != 0) {
                if (actualOffset >= -256 && actualOffset <= 252 && (actualOffset % 4 == 0)) {
                    // 偏移量在范围内，直接使用
                    oss << ", #" << actualOffset;
                } else {
                    // 偏移量超出范围，需要特殊处理
                    // 这种情况下，我们需要在指令生成阶段处理，而不是在字符串化阶段
                    // 但为了避免汇编器错误，我们仍然输出偏移量，并添加警告
                    Utils::Debug::warn("内存操作数偏移量超出ARM64立即数范围: " + std::to_string(actualOffset) +
                                     " (范围: -256到+252，4字节对齐)");
                    oss << ", #" << actualOffset;
                }
            }

            oss << "]";
            break;
        }
            
        case ARMOperandType::LABEL:
            // 处理全局变量符号
            if (isGlobalSymbol()) {
                // 如果是在内存操作数上下文中使用的全局变量，添加适当的前缀
                if (isLo12Symbol()) {
                    oss << label;
                } else {
                    oss << label;
                }
            } else {
                // 普通标签
                oss << label;
            }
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

        case ARMOperandType::LARGEIMM:
            // 大立即数操作数，输出标签形式
            oss << label;
            break;

        case ARMOperandType::FRAME_INDEX:
            // FrameIndex占位符，应该在resolveFrameIndices中被替换
            oss << "FI#" << value;
            if (offset != 0) {
                oss << "+" << offset;
            }
            break;

        case ARMOperandType::SPILL_SLOT:
            // SpillSlot占位符，应该在resolveSpillSlots中被替换
            oss << "SPILL#" << value;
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
    if (!operands.empty()) {
        oss << " ";
        
        // 输出所有操作数
        for (size_t i = 0; i < operands.size(); ++i) {
            if (i > 0) {
                oss << ", ";
            }
            
            // 使用统一的字符串化方法
            oss << operands[i].toStringR(nullptr, nullptr);
            
            // 特殊处理MOVZ和MOVK指令的移位参数
            if ((type == ARMInstrType::MOVZ || type == ARMInstrType::MOVK) && i == 1 && i + 1 < operands.size()) {
                // 第三个操作数是移位值
                oss << ", lsl #" << operands[i+1].getValue();
                i++; // 跳过下一个操作数，因为已经处理过了
            }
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
    } else if (type == ARMInstrType::CSNEG) {
        // CSNEG指令特殊处理：默认添加mi条件
        oss << name;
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
    bool have_4=0;
    bool have_8=0;
    for (size_t i = 0; i < operands.size(); ++i) {
        if (i == 0) {
            oss << " ";
        } else {
            oss << ", ";
        }
        oss << operands[i].toStringR(module,funct);
        if(operands[i].isRegister())
        {
            switch(operands[i].getRegType())
            {
                case ARMRegType::INTEGER:
                case ARMRegType::FLOAT:
                    have_4=1;
                    break;
                case ARMRegType::POINTER:
                default:
                    have_8=1;
                    break;
            }
        }
        // 特殊处理MOVZ和MOVK指令的移位参数
        if ((type == ARMInstrType::MOVZ || type == ARMInstrType::MOVK) && i == 1 && i + 1 < operands.size()) {
            // 第三个操作数是移位值
            oss << ", lsl #" << operands[i+1].getValue();
            i++; // 跳过下一个操作数，因为已经处理过了
        }
    }

    // CSNEG指令特殊处理：添加mi条件
    if (type == ARMInstrType::CSNEG) {
        oss << ", mi";
    }

    // 根据指令类型决定是否支持扩展操作符
    if(have_4&&have_8 && supportsExtension(type))
        oss<<", UXTW";
    return oss.str();
}



bool ARMInstruction::supportsExtension(ARMInstrType instrType) {
    // 基于ARM64官方文档的指令扩展支持映射表
    // 参考：ARM Architecture Reference Manual ARMv8, for ARMv8-A architecture profile
    switch (instrType) {
        // 支持扩展操作符的指令
        case ARMInstrType::ADD:    // ADD (extended register)
        case ARMInstrType::CMP:    // CMP (extended register)
        case ARMInstrType::LDR:    // LDR支持扩展寻址
        case ARMInstrType::STR:    // STR支持扩展寻址
            return true;

        // 不支持扩展操作符的指令
        case ARMInstrType::SUB:    // SUB没有extended register形式
        case ARMInstrType::MUL:    // MUL不支持扩展操作符
        case ARMInstrType::MADD:   // MADD不支持扩展操作符
        case ARMInstrType::SDIV:   // SDIV不支持扩展操作符
        case ARMInstrType::NEG:    // NEG不支持扩展操作符
        case ARMInstrType::MOV:    // MOV不支持扩展操作符
        case ARMInstrType::MOVZ:   // MOVZ不支持扩展操作符
        case ARMInstrType::MOVK:   // MOVK不支持扩展操作符
        case ARMInstrType::MOVN:   // MOVN不支持扩展操作符
            return false;

        // 浮点指令通常不使用整数扩展操作符
        case ARMInstrType::FADD:
        case ARMInstrType::FSUB:
        case ARMInstrType::FMUL:
        case ARMInstrType::FDIV:
        case ARMInstrType::FABS:
        case ARMInstrType::FNEG:
        case ARMInstrType::FMOV:
        case ARMInstrType::FCMP:
        case ARMInstrType::FCVT:
        case ARMInstrType::FCVTZS:
            return false;

        // 控制流指令不使用扩展操作符
        case ARMInstrType::B:
        case ARMInstrType::BL:
        case ARMInstrType::RET:
            return false;

        // 默认情况：保守起见，不支持扩展操作符
        default:
            return false;
    }
}

} // namespace ARM
} // namespace Target