#include "VirtualRegister.h"
#include "MIR.h"
#include "ARMInstruction.h"

// ============================================================================
// VirtualRegisterManager 静态成员变量定义
// ============================================================================

int VirtualRegisterManager::nextIRRegId = VRegID::IR_BASE;
int VirtualRegisterManager::nextMIRRegId = VRegID::MIR_BASE;
int VirtualRegisterManager::nextMIRTempRegId = VRegID::MIR_TEMP_BASE;
int VirtualRegisterManager::nextARMTempRegId = VRegID::ARM_TEMP_BASE;
int VirtualRegisterManager::nextSpillRegId = VRegID::SPILL_BASE;

// 统一的类型映射存储
std::unordered_map<int, RegisterType> VirtualRegisterManager::registerTypes;

// ============================================================================
// VirtualRegisterManager 实现
// ============================================================================

void VirtualRegisterManager::initialize() {
    nextIRRegId = VRegID::IR_BASE;
    nextMIRRegId = VRegID::MIR_BASE;
    nextMIRTempRegId = VRegID::MIR_TEMP_BASE;
    nextARMTempRegId = VRegID::ARM_TEMP_BASE;
    nextSpillRegId = VRegID::SPILL_BASE;

    // 清空类型映射
    registerTypes.clear();
}

void VirtualRegisterManager::reset() {
    initialize();
}

// ========== 寄存器分配接口实现 ==========

int VirtualRegisterManager::allocateIRRegister() {
    if (nextIRRegId > VRegID::IR_MAX) {
        throw std::runtime_error("IR virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::IR_MAX));
    }
    return nextIRRegId++;
}

// 带类型参数的分配函数
int VirtualRegisterManager::allocateMIRRegister(RegisterType type) {
    if (nextMIRRegId > VRegID::MIR_MAX) {
        throw std::runtime_error("MIR virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::MIR_MAX));
    }
    int regId = nextMIRRegId++;
    registerTypes[regId] = type;
    return regId;
}

int VirtualRegisterManager::allocateMIRTempRegister(RegisterType type) {
    if (nextMIRTempRegId > VRegID::MIR_TEMP_MAX) {
        throw std::runtime_error("MIR temp virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::MIR_TEMP_MAX));
    }
    int regId = nextMIRTempRegId++;
    registerTypes[regId] = type;
    return regId;
}

int VirtualRegisterManager::allocateARMTempRegister(RegisterType type) {
    if (nextARMTempRegId > VRegID::ARM_TEMP_MAX) {
        throw std::runtime_error("ARM temp virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::ARM_TEMP_MAX));
    }
    int regId = nextARMTempRegId++;
    registerTypes[regId] = type;
    return regId;
}

int VirtualRegisterManager::allocateSpillRegister() {
    if (nextSpillRegId > VRegID::SPILL_MAX) {
        throw std::runtime_error("Spill virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::SPILL_MAX));
    }
    return nextSpillRegId++;
}

// ========== 物理寄存器接口实现 ==========

int VirtualRegisterManager::getPhysicalRegister(int physRegNum, bool isFloat) {
    if (physRegNum < 0 || physRegNum > 31) {
        throw std::runtime_error("Invalid physical register number: " + std::to_string(physRegNum));
    }

    if (isFloat) {
        return VRegID::PHYS_FPR_BASE + physRegNum;  // v0 = -64, v1 = -63, ..., v31 = -33
    } else {
        return VRegID::PHYS_GPR_BASE + physRegNum;  // x0 = -32, x1 = -31, ..., x31 = -1
    }
}

// ========== 类型判断接口实现 ==========

bool VirtualRegisterManager::isPhysicalRegister(int regId) {
    return regId >= VRegID::PHYS_BASE && regId <= VRegID::PHYS_MAX;
}

bool VirtualRegisterManager::isPhysicalGPR(int regId) {
    return regId >= VRegID::PHYS_GPR_BASE && regId <= VRegID::PHYS_GPR_MAX;
}

bool VirtualRegisterManager::isPhysicalFPR(int regId) {
    return regId >= VRegID::PHYS_FPR_BASE && regId <= VRegID::PHYS_FPR_MAX;
}

bool VirtualRegisterManager::isIRRegister(int regId) {
    return regId >= VRegID::IR_BASE && regId <= VRegID::IR_MAX;
}

bool VirtualRegisterManager::isMIRRegister(int regId) {
    return regId >= VRegID::MIR_BASE && regId <= VRegID::MIR_MAX;
}

bool VirtualRegisterManager::isMIRTempRegister(int regId) {
    return regId >= VRegID::MIR_TEMP_BASE && regId <= VRegID::MIR_TEMP_MAX;
}

bool VirtualRegisterManager::isARMTempRegister(int regId) {
    return regId >= VRegID::ARM_TEMP_BASE && regId <= VRegID::ARM_TEMP_MAX;
}

bool VirtualRegisterManager::isSpillRegister(int regId) {
    return regId >= VRegID::SPILL_BASE && regId <= VRegID::SPILL_MAX;
}

bool VirtualRegisterManager::isVirtualRegister(int regId) {
    // 虚拟寄存器：排除物理寄存器，只包含真正的虚拟寄存器
    return regId >= VRegID::IR_BASE && regId < VRegID::RESERVED_BASE;
}

std::string VirtualRegisterManager::getRegisterTypeName(int regId) {
    if (isPhysicalGPR(regId)) return "PHYS_GPR";
    if (isPhysicalFPR(regId)) return "PHYS_FPR";
    if (isIRRegister(regId)) return "IR";
    if (isMIRRegister(regId)) return "MIR";
    if (isMIRTempRegister(regId)) return "MIR_TEMP";
    if (isARMTempRegister(regId)) return "ARM_TEMP";
    if (isSpillRegister(regId)) return "SPILL";
    return "UNKNOWN";
}

// ========== 统计信息接口实现 ==========

int VirtualRegisterManager::getIRRegisterCount() {
    return nextIRRegId - VRegID::IR_BASE;
}

int VirtualRegisterManager::getMIRRegisterCount() {
    return nextMIRRegId - VRegID::MIR_BASE;
}

int VirtualRegisterManager::getMIRTempRegisterCount() {
    return nextMIRTempRegId - VRegID::MIR_TEMP_BASE;
}

int VirtualRegisterManager::getARMTempRegisterCount() {
    return nextARMTempRegId - VRegID::ARM_TEMP_BASE;
}

int VirtualRegisterManager::getSpillRegisterCount() {
    return nextSpillRegId - VRegID::SPILL_BASE;
}

int VirtualRegisterManager::getTotalRegisterCount() {
    return getIRRegisterCount() + getMIRRegisterCount() +
           getMIRTempRegisterCount() + getARMTempRegisterCount() +
           getSpillRegisterCount();
}

// ========== 统一类型查询接口实现 ==========

RegisterType VirtualRegisterManager::getRegisterType(int regId) {
    auto it = registerTypes.find(regId);
    if (it != registerTypes.end()) {
        return it->second;
    }
    // 如果没有找到类型信息，返回默认类型
    return RegisterType::INTEGER;
}

void VirtualRegisterManager::setRegisterType(int regId, RegisterType type) {
    registerTypes[regId] = type;
}

std::string VirtualRegisterManager::getRegisterTypeString(int regId) {
    RegisterType type = getRegisterType(regId);
    return registerTypeToString(type);
}



// ============================================================================
// VRegPrinter 实现
// ============================================================================

std::string VRegPrinter::formatVReg(int regId) {
    if (VirtualRegisterManager::isPhysicalGPR(regId)) {
        // 通用物理寄存器: x0, x1, x2...
        int physNum = regId - VRegID::PHYS_GPR_BASE;
        return "x" + std::to_string(physNum);
    } else if (VirtualRegisterManager::isPhysicalFPR(regId)) {
        // 浮点物理寄存器: v0, v1, v2...
        int physNum = regId - VRegID::PHYS_FPR_BASE;
        return "v" + std::to_string(physNum);
    } else if (VirtualRegisterManager::isIRRegister(regId)) {
        // IR层: %0, %1, %2...
        return "%" + std::to_string(regId);
    } else if (VirtualRegisterManager::isMIRRegister(regId)) {
        // MIR层普通: mir0, mir1, mir2...
        return "mir" + std::to_string(regId);
    } else if (VirtualRegisterManager::isMIRTempRegister(regId)) {
        // MIR层临时: tmp0, tmp1, tmp2...
        return "tmp" + std::to_string(regId);
    } else if (VirtualRegisterManager::isARMTempRegister(regId)) {
        // ARM层临时: arm0, arm1, arm2...
        return "arm" + std::to_string(regId);
    } else if (VirtualRegisterManager::isSpillRegister(regId)) {
        // 溢出寄存器: spill0, spill1, spill2...
        return "spill" + std::to_string(regId);
    } else {
        return "vreg" + std::to_string(regId);
    }
}