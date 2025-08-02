#include "Register.h"
#include "MIR.h"
#include "ARMInstruction.h"

// ============================================================================
// RegisterManager 静态成员变量定义
// ============================================================================

int RegisterManager::nextIRRegId = RegID::IR_BASE;
int RegisterManager::nextMIRRegId = RegID::MIR_BASE;
int RegisterManager::nextMIRTempRegId = RegID::MIR_TEMP_BASE;
int RegisterManager::nextARMTempRegId = RegID::ARM_TEMP_BASE;
int RegisterManager::nextSpillRegId = RegID::SPILL_BASE;

// 统一的类型映射存储
std::unordered_map<int, RegisterType> RegisterManager::registerTypes;

// ============================================================================
// RegisterManager 实现
// ============================================================================

void RegisterManager::initialize() {
    nextIRRegId = RegID::IR_BASE;
    nextMIRRegId = RegID::MIR_BASE;
    nextMIRTempRegId = RegID::MIR_TEMP_BASE;
    nextARMTempRegId = RegID::ARM_TEMP_BASE;
    nextSpillRegId = RegID::SPILL_BASE;

    // 清空类型映射
    registerTypes.clear();
}

void RegisterManager::reset() {
    initialize();
}

// ========== 寄存器分配接口实现 ==========

int RegisterManager::allocateIRRegister() {
    if (nextIRRegId > RegID::IR_MAX) {
        throw std::runtime_error("IR virtual register ID overflow: exceeded " +
                                std::to_string(RegID::IR_MAX));
    }
    return nextIRRegId++;
}

// 带类型参数的分配函数
int RegisterManager::allocateMIRRegister(RegisterType type) {
    if (nextMIRRegId > RegID::MIR_MAX) {
        throw std::runtime_error("MIR virtual register ID overflow: exceeded " +
                                std::to_string(RegID::MIR_MAX));
    }
    int regId = nextMIRRegId++;
    registerTypes[regId] = type;
    return regId;
}

int RegisterManager::allocateMIRTempRegister(RegisterType type) {
    if (nextMIRTempRegId > RegID::MIR_TEMP_MAX) {
        throw std::runtime_error("MIR temp virtual register ID overflow: exceeded " +
                                std::to_string(RegID::MIR_TEMP_MAX));
    }
    int regId = nextMIRTempRegId++;
    registerTypes[regId] = type;
    return regId;
}

int RegisterManager::allocateARMTempRegister(RegisterType type) {
    if (nextARMTempRegId > RegID::ARM_TEMP_MAX) {
        throw std::runtime_error("ARM temp virtual register ID overflow: exceeded " +
                                std::to_string(RegID::ARM_TEMP_MAX));
    }
    int regId = nextARMTempRegId++;
    registerTypes[regId] = type;
    return regId;
}

int RegisterManager::allocateSpillRegister() {
    if (nextSpillRegId > RegID::SPILL_MAX) {
        throw std::runtime_error("Spill virtual register ID overflow: exceeded " +
                                std::to_string(RegID::SPILL_MAX));
    }
    return nextSpillRegId++;
}

// ========== 物理寄存器接口实现 ==========

int RegisterManager::getPhysicalRegister(int physRegNum, bool isFloat) {
    if (physRegNum < 0 || physRegNum > 31) {
        throw std::runtime_error("Invalid physical register number: " + std::to_string(physRegNum));
    }

    if (isFloat) {
        return RegID::PHYS_FPR_BASE + physRegNum;  // v0 = -65, v1 = -64, ..., v31 = -34
    } else {
        return RegID::PHYS_GPR_BASE + physRegNum;  // x0 = -32, x1 = -31, ..., x31 = -1
    }
}

int RegisterManager::getStackPointer() {
    return RegID::PHYS_SP;  // -33
}

// ========== 类型判断接口实现 ==========

bool RegisterManager::isPhysicalRegister(int regId) {
    return regId >= RegID::PHYS_BASE && regId <= RegID::PHYS_MAX;
}

bool RegisterManager::isPhysicalGPR(int regId) {
    return regId >= RegID::PHYS_GPR_BASE && regId <= RegID::PHYS_GPR_MAX;
}

bool RegisterManager::isPhysicalFPR(int regId) {
    return regId >= RegID::PHYS_FPR_BASE && regId <= RegID::PHYS_FPR_MAX;
}

bool RegisterManager::isStackPointer(int regId) {
    return regId == RegID::PHYS_SP;
}

bool RegisterManager::isIRRegister(int regId) {
    return regId >= RegID::IR_BASE && regId <= RegID::IR_MAX;
}

bool RegisterManager::isMIRRegister(int regId) {
    return regId >= RegID::MIR_BASE && regId <= RegID::MIR_MAX;
}

bool RegisterManager::isMIRTempRegister(int regId) {
    return regId >= RegID::MIR_TEMP_BASE && regId <= RegID::MIR_TEMP_MAX;
}

bool RegisterManager::isARMTempRegister(int regId) {
    return regId >= RegID::ARM_TEMP_BASE && regId <= RegID::ARM_TEMP_MAX;
}

bool RegisterManager::isSpillRegister(int regId) {
    return regId >= RegID::SPILL_BASE && regId <= RegID::SPILL_MAX;
}

bool RegisterManager::isAllocatedRegister(int regId) {
    // 虚拟寄存器：排除物理寄存器，只包含真正的虚拟寄存器
    return regId >= RegID::IR_BASE && regId < RegID::RESERVED_BASE;
}

std::string RegisterManager::getRegisterTypeName(int regId) {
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

int RegisterManager::getIRRegisterCount() {
    return nextIRRegId - RegID::IR_BASE;
}

int RegisterManager::getMIRRegisterCount() {
    return nextMIRRegId - RegID::MIR_BASE;
}

int RegisterManager::getMIRTempRegisterCount() {
    return nextMIRTempRegId - RegID::MIR_TEMP_BASE;
}

int RegisterManager::getARMTempRegisterCount() {
    return nextARMTempRegId - RegID::ARM_TEMP_BASE;
}

int RegisterManager::getSpillRegisterCount() {
    return nextSpillRegId - RegID::SPILL_BASE;
}

int RegisterManager::getTotalRegisterCount() {
    return getIRRegisterCount() + getMIRRegisterCount() +
           getMIRTempRegisterCount() + getARMTempRegisterCount() +
           getSpillRegisterCount();
}

// ========== 统一类型查询接口实现 ==========

RegisterType RegisterManager::getRegisterType(int regId) {
    auto it = registerTypes.find(regId);
    if (it != registerTypes.end()) {
        return it->second;
    }
    // 如果没有找到类型信息，返回默认类型
    return RegisterType::INTEGER;
}

void RegisterManager::setRegisterType(int regId, RegisterType type) {
    registerTypes[regId] = type;
}

std::string RegisterManager::getRegisterTypeString(int regId) {
    RegisterType type = getRegisterType(regId);
    return registerTypeToString(type);
}



// ============================================================================
// RegPrinter 实现
// ============================================================================

std::string RegPrinter::formatVReg(int regId) {
    if (RegisterManager::isPhysicalGPR(regId)) {
        // 通用物理寄存器: x0, x1, x2...
        int physNum = regId - RegID::PHYS_GPR_BASE;
        if (physNum == 31) {
            return "xzr";  // x31 始终表示零寄存器
        }
        return "x" + std::to_string(physNum);
    } else if (RegisterManager::isStackPointer(regId)) {
        // 栈指针寄存器: sp
        return "sp";
    } else if (RegisterManager::isPhysicalFPR(regId)) {
        // 浮点物理寄存器: v0, v1, v2...
        int physNum = regId - RegID::PHYS_FPR_BASE;
        return "v" + std::to_string(physNum);
    } else if (RegisterManager::isIRRegister(regId)) {
        // IR层: %0, %1, %2...
        return "%" + std::to_string(regId);
    } else if (RegisterManager::isMIRRegister(regId)) {
        // MIR层普通: mir0, mir1, mir2...
        return "mir" + std::to_string(regId);
    } else if (RegisterManager::isMIRTempRegister(regId)) {
        // MIR层临时: tmp0, tmp1, tmp2...
        return "tmp" + std::to_string(regId);
    } else if (RegisterManager::isARMTempRegister(regId)) {
        // ARM层临时: arm0, arm1, arm2...
        return "arm" + std::to_string(regId);
    } else if (RegisterManager::isSpillRegister(regId)) {
        // 溢出寄存器: spill0, spill1, spill2...
        return "spill" + std::to_string(regId);
    } else {
        return "vreg" + std::to_string(regId);
    }
}