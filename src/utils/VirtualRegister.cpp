#include "utils/VirtualRegister.h"

// ============================================================================
// VirtualRegisterManager 静态成员变量定义
// ============================================================================

int VirtualRegisterManager::nextIRRegId = VRegID::IR_BASE;
int VirtualRegisterManager::nextMIRRegId = VRegID::MIR_BASE;
int VirtualRegisterManager::nextMIRTempRegId = VRegID::MIR_TEMP_BASE;
int VirtualRegisterManager::nextARMTempRegId = VRegID::ARM_TEMP_BASE;
int VirtualRegisterManager::nextSpillRegId = VRegID::SPILL_BASE;

// ============================================================================
// VirtualRegisterManager 实现
// ============================================================================

void VirtualRegisterManager::initialize() {
    nextIRRegId = VRegID::IR_BASE;
    nextMIRRegId = VRegID::MIR_BASE;
    nextMIRTempRegId = VRegID::MIR_TEMP_BASE;
    nextARMTempRegId = VRegID::ARM_TEMP_BASE;
    nextSpillRegId = VRegID::SPILL_BASE;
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

int VirtualRegisterManager::allocateMIRRegister() {
    if (nextMIRRegId > VRegID::MIR_MAX) {
        throw std::runtime_error("MIR virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::MIR_MAX));
    }
    return nextMIRRegId++;
}

int VirtualRegisterManager::allocateMIRTempRegister() {
    if (nextMIRTempRegId > VRegID::MIR_TEMP_MAX) {
        throw std::runtime_error("MIR temp virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::MIR_TEMP_MAX));
    }
    return nextMIRTempRegId++;
}

int VirtualRegisterManager::allocateARMTempRegister() {
    if (nextARMTempRegId > VRegID::ARM_TEMP_MAX) {
        throw std::runtime_error("ARM temp virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::ARM_TEMP_MAX));
    }
    return nextARMTempRegId++;
}

int VirtualRegisterManager::allocateSpillRegister() {
    if (nextSpillRegId > VRegID::SPILL_MAX) {
        throw std::runtime_error("Spill virtual register ID overflow: exceeded " +
                                std::to_string(VRegID::SPILL_MAX));
    }
    return nextSpillRegId++;
}

// ========== 类型判断接口实现 ==========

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
    return regId >= VRegID::IR_BASE && regId < VRegID::RESERVED_BASE;
}

std::string VirtualRegisterManager::getRegisterTypeName(int regId) {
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

// ============================================================================
// VRegPrinter 静态成员变量定义
// ============================================================================

VRegPrintMode VRegPrinter::currentMode = VRegPrintMode::NORMAL;

// ============================================================================
// VRegPrinter 实现
// ============================================================================

void VRegPrinter::setPrintMode(VRegPrintMode mode) {
    currentMode = mode;
}

VRegPrintMode VRegPrinter::getPrintMode() {
    return currentMode;
}

std::string VRegPrinter::formatVReg(int regId) {
    switch (currentMode) {
    case VRegPrintMode::COMPACT:
        return formatVRegCompact(regId);
    case VRegPrintMode::DETAILED:
        return formatVRegDetailed(regId);
    default:
        return formatVRegNormal(regId);
    }
}

std::string VRegPrinter::formatVRegCompact(int regId) {
    if (VirtualRegisterManager::isIRRegister(regId)) {
        // IR层: %0, %1, %2...
        return "%" + std::to_string(regId);
    } else if (VirtualRegisterManager::isMIRRegister(regId)) {
        // MIR层普通: m0, m1, m2...
        return "m" + std::to_string(regId - VRegID::MIR_BASE);
    } else if (VirtualRegisterManager::isMIRTempRegister(regId)) {
        // MIR层临时: t0, t1, t2...
        return "t" + std::to_string(regId - VRegID::MIR_TEMP_BASE);
    } else if (VirtualRegisterManager::isARMTempRegister(regId)) {
        // ARM层临时: a0, a1, a2...
        return "a" + std::to_string(regId - VRegID::ARM_TEMP_BASE);
    } else if (VirtualRegisterManager::isSpillRegister(regId)) {
        // 溢出寄存器: spill0, spill1, spill2...
        return "spill" + std::to_string(regId - VRegID::SPILL_BASE);
    } else {
        return "u" + std::to_string(regId);
    }
}

std::string VRegPrinter::formatVRegNormal(int regId) {
    if (VirtualRegisterManager::isIRRegister(regId)) {
        // IR层: %0, %1, %2...
        return "%" + std::to_string(regId);
    } else if (VirtualRegisterManager::isMIRRegister(regId)) {
        // MIR层普通: mir0, mir1, mir2...
        return "mir" + std::to_string(regId - VRegID::MIR_BASE);
    } else if (VirtualRegisterManager::isMIRTempRegister(regId)) {
        // MIR层临时: tmp0, tmp1, tmp2...
        return "tmp" + std::to_string(regId - VRegID::MIR_TEMP_BASE);
    } else if (VirtualRegisterManager::isARMTempRegister(regId)) {
        // ARM层临时: arm0, arm1, arm2...
        return "arm" + std::to_string(regId - VRegID::ARM_TEMP_BASE);
    } else if (VirtualRegisterManager::isSpillRegister(regId)) {
        // 溢出寄存器: spill0, spill1, spill2...
        return "spill" + std::to_string(regId - VRegID::SPILL_BASE);
    } else {
        return "vreg" + std::to_string(regId);
    }
}

std::string VRegPrinter::formatVRegDetailed(int regId) {
    if (VirtualRegisterManager::isIRRegister(regId)) {
        return "IR%" + std::to_string(regId);
    } else if (VirtualRegisterManager::isMIRRegister(regId)) {
        return "MIR_mir" + std::to_string(regId - VRegID::MIR_BASE) +
               "[id=" + std::to_string(regId) + "]";
    } else if (VirtualRegisterManager::isMIRTempRegister(regId)) {
        return "MIR_tmp" + std::to_string(regId - VRegID::MIR_TEMP_BASE) +
               "[id=" + std::to_string(regId) + "]";
    } else if (VirtualRegisterManager::isARMTempRegister(regId)) {
        return "ARM_arm" + std::to_string(regId - VRegID::ARM_TEMP_BASE) +
               "[id=" + std::to_string(regId) + "]";
    } else if (VirtualRegisterManager::isSpillRegister(regId)) {
        return "SPILL_spill" + std::to_string(regId - VRegID::SPILL_BASE) +
               "[id=" + std::to_string(regId) + "]";
    } else {
        return "UNKNOWN_vreg" + std::to_string(regId);
    }
}