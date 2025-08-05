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

int RegisterManager::allocateSpillRegister(RegisterType type) {
    if (nextSpillRegId > RegID::SPILL_MAX) {
        throw std::runtime_error("Spill virtual register ID overflow: exceeded " +
                                std::to_string(RegID::SPILL_MAX));
    }
    int regId = nextSpillRegId++;
    registerTypes[regId] = type;
    return regId;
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

// ============================================================================
// ARM物理寄存器辅助接口实现
// ============================================================================

int RegisterManager::getPhysicalRegisterByName(const std::string& regName) {
    // 通用寄存器 x0-x31
    if (regName.length() >= 2 && regName[0] == 'x') {
        std::string numStr = regName.substr(1);
        try {
            int regNum = std::stoi(numStr);
            if (regNum >= 0 && regNum <= 31) {
                return getPhysicalRegister(regNum, false);
            }
        } catch (...) {
            // 解析失败，继续检查其他格式
        }
    }

    // 浮点寄存器 v0-v31
    if (regName.length() >= 2 && regName[0] == 'v') {
        std::string numStr = regName.substr(1);
        try {
            int regNum = std::stoi(numStr);
            if (regNum >= 0 && regNum <= 31) {
                return getPhysicalRegister(regNum, true);
            }
        } catch (...) {
            // 解析失败，继续检查其他格式
        }
    }

    // 特殊寄存器
    if (regName == "sp") {
        return getStackPointer();
    }
    if (regName == "xzr") {
        return getPhysicalRegister(31, false);  // x31 = xzr
    }
    if (regName == "fp") {
        return getPhysicalRegister(29, false);  // x29 = fp
    }
    if (regName == "lr") {
        return getPhysicalRegister(30, false);  // x30 = lr
    }

    // 无效的寄存器名称
    return 0;
}

std::string RegisterManager::getPhysicalRegisterName(int regId) {
    if (isPhysicalGPR(regId)) {
        int physNum = regId - RegID::PHYS_GPR_BASE;
        if (physNum == 31) {
            return "xzr";
        }
        return "x" + std::to_string(physNum);
    } else if (isStackPointer(regId)) {
        return "sp";
    } else if (isPhysicalFPR(regId)) {
        int physNum = regId - RegID::PHYS_FPR_BASE;
        return "v" + std::to_string(physNum);
    }
    return "invalid_reg";
}

std::vector<int> RegisterManager::getAvailableGPRs() {
    std::vector<int> regs;

    // 临时寄存器 (X9-X15) - 调用者保存，适合短期使用
    for (int i = 9; i <= 15; i++) {
        regs.push_back(getPhysicalRegister(i, false));
    }

    // X16-X18：平台专用寄存器，不应在编译器中使用
    // 注释：暂时不添加X16和X17到可用寄存器列表中

    // 被调用者保存寄存器 (X22-X28) - 适合局部变量，跨函数调用保持
    // 注意：X19,X20,X21保留用于溢出操作，不参与正常寄存器分配
    for (int i = 22; i <= 28; i++) {
        regs.push_back(getPhysicalRegister(i, false));
    }

    return regs;
}

std::vector<int> RegisterManager::getAvailableFPRs() {
    std::vector<int> regs;

    // 临时浮点寄存器 (V19-V31) - 调用者保存，适合短期使用
    // 注意：V16,V17,V18保留用于溢出操作，不参与正常寄存器分配
    // 注意：V22-V28排除，避免与X22-X28冲突（临时修复寄存器冲突问题）
    for (int i = 19; i <= 21; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }
    for (int i = 29; i <= 31; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }

    // 被调用者保存浮点寄存器 (V8-V15) - 适合局部变量，跨函数调用保持
    for (int i = 8; i <= 15; i++) {
        regs.push_back(getPhysicalRegister(i, true));
    }

    return regs;
}

std::vector<int> RegisterManager::getSpillTemporaryRegisters(bool isFloat) {
    std::vector<int> regs;

    if (isFloat) {
        // 浮点溢出临时寄存器：V16, V17, V18
        for (int i = 16; i <= 18; i++) {
            regs.push_back(getPhysicalRegister(i, true));
        }
    } else {
        // 整数溢出临时寄存器：X19, X20, X21
        for (int i = 19; i <= 21; i++) {
            regs.push_back(getPhysicalRegister(i, false));
        }
    }

    return regs;
}

std::vector<int> RegisterManager::getArgumentRegisters(bool isFloat) {
    std::vector<int> regs;

    if (isFloat) {
        // 浮点参数寄存器 V0-V7
        for (int i = 0; i <= 7; i++) {
            regs.push_back(getPhysicalRegister(i, true));
        }
    } else {
        // 整数参数寄存器 X0-X7
        for (int i = 0; i <= 7; i++) {
            regs.push_back(getPhysicalRegister(i, false));
        }
    }

    return regs;
}

std::vector<int> RegisterManager::getCalleeSavedRegisters(bool isFloat) {
    std::vector<int> regs;

    if (isFloat) {
        // 被调用者保存浮点寄存器 V8-V15
        for (int i = 8; i <= 15; i++) {
            regs.push_back(getPhysicalRegister(i, true));
        }
    } else {
        // 被调用者保存通用寄存器 X19-X28, X29(FP), X30(LR)
        for (int i = 19; i <= 30; i++) {
            regs.push_back(getPhysicalRegister(i, false));
        }
    }

    return regs;
}

std::vector<int> RegisterManager::getCallerSavedRegisters(bool isFloat) {
    std::vector<int> regs;

    if (isFloat) {
        // 调用者保存浮点寄存器 V0-V7, V16-V31
        for (int i = 0; i <= 7; i++) {
            regs.push_back(getPhysicalRegister(i, true));
        }
        for (int i = 16; i <= 31; i++) {
            regs.push_back(getPhysicalRegister(i, true));
        }
    } else {
        // 调用者保存通用寄存器 X0-X18
        for (int i = 0; i <= 18; i++) {
            regs.push_back(getPhysicalRegister(i, false));
        }
    }

    return regs;
}

bool RegisterManager::isCalleeSaved(int regId) {
    if (isPhysicalGPR(regId)) {
        int physNum = regId - RegID::PHYS_GPR_BASE;
        // X19-X30 是被调用者保存寄存器
        return physNum >= 19 && physNum <= 28;
    } else if (isPhysicalFPR(regId)) {
        int physNum = regId - RegID::PHYS_FPR_BASE;
        // V8-V15 是被调用者保存寄存器
        return physNum >= 8 && physNum <= 15;
    }
    return false;
}

bool RegisterManager::isCallerSaved(int regId) {
    if (isPhysicalGPR(regId)) {
        int physNum = regId - RegID::PHYS_GPR_BASE;
        // X0-X18 是调用者保存寄存器
        return physNum >= 0 && physNum <= 18;
    } else if (isPhysicalFPR(regId)) {
        int physNum = regId - RegID::PHYS_FPR_BASE;
        // V0-V7, V16-V31 是调用者保存寄存器
        return (physNum >= 0 && physNum <= 7) || (physNum >= 16 && physNum <= 31);
    }
    return false;
}

int RegisterManager::getArgumentRegister(int index, bool isFloat) {
    if (index < 0 || index > 7) {
        return 0; // 无效索引
    }

    if (isFloat) {
        return getPhysicalRegister(index, true);  // V0-V7
    } else {
        return getPhysicalRegister(index, false); // X0-X7
    }
}

int RegisterManager::getReturnRegister(bool isFloat) {
    if (isFloat) {
        return getPhysicalRegister(0, true);  // V0
    } else {
        return getPhysicalRegister(0, false); // X0
    }
}

int RegisterManager::getTemporaryRegister(bool isFloat) {
    if (isFloat) {
        return getPhysicalRegister(16, true);  // V16
    } else {
        return getPhysicalRegister(16, false); // X16
    }
}

int RegisterManager::getLinkRegister() {
    return getPhysicalRegister(30, false); // X30 = LR
}

int RegisterManager::getFramePointerRegister() {
    return getPhysicalRegister(29, false); // X29 = FP
}

bool RegisterManager::isZeroRegister(int regId) {
    if (isPhysicalGPR(regId)) {
        int physNum = regId - RegID::PHYS_GPR_BASE;
        return physNum == 31; // X31 = XZR
    }
    return false;
}