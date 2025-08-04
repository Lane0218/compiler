#pragma once

#include <string>
#include <stdexcept>
#include <unordered_map>
#include <vector>

/**
 * @brief 统一的寄存器类型枚举，供整个编译器使用
 */
enum class RegisterType {
    INTEGER, // 整数寄存器
    FLOAT,   // 浮点寄存器
    POINTER  // 指针/地址寄存器
};

// 转换函数
inline const char* registerTypeToString(RegisterType type) {
    switch (type) {
        case RegisterType::INTEGER: return "INTEGER";//32, w
        case RegisterType::FLOAT:   return "FLOAT";//64, s
        case RegisterType::POINTER: return "POINTER";//64，x
        default: return "UNKNOWN";
    }
}

// 统一的寄存器类型别名
namespace MIR {
    using VRegType = RegisterType;
}

namespace Target {
namespace ARM {
    using ARMRegType = RegisterType;
}
}

/**
 * @file Register.h
 * @brief 统一的寄存器编号管理系统
 *
 * 该文件定义了编译器中所有寄存器的编号体系，包括：
 * - 物理寄存器 (-65 到 -1): ARM64物理寄存器映射
 * - IR层虚拟寄存器 (0-19999): 前端IR生成阶段使用
 * - MIR层普通虚拟寄存器 (20000-99999): MIR生成阶段的主要寄存器
 * - MIR层临时虚拟寄存器 (100000-149999): MIR阶段的临时计算寄存器
 * - ARM层临时虚拟寄存器 (150000-199999): ARM指令选择阶段的临时寄存器
 * - 溢出寄存器 (200000-299999): 寄存器分配阶段的溢出处理
 */

namespace RegID {
    // 物理寄存器总范围: -65 到 -1 (ARM64通用寄存器 + 栈指针 + 浮点寄存器)
    static constexpr int PHYS_BASE = -65;
    static constexpr int PHYS_MAX = -1;

    // ARM64通用寄存器: -32 到 -1 (对应x0-x31，其中x31是xzr)
    static constexpr int PHYS_GPR_BASE = -32;
    static constexpr int PHYS_GPR_MAX = -1;

    // ARM64栈指针: -33 (对应sp)
    static constexpr int PHYS_SP = -33;

    // ARM64浮点寄存器: -65 到 -34 (对应v0-v31)
    static constexpr int PHYS_FPR_BASE = -65;
    static constexpr int PHYS_FPR_MAX = -34;

    // IR层虚拟寄存器: 0 - 19999
    static constexpr int IR_BASE = 0;
    static constexpr int IR_MAX = 19999;

    // MIR层普通虚拟寄存器: 20000 - 99999
    static constexpr int MIR_BASE = 20000;
    static constexpr int MIR_MAX = 99999;

    // MIR层临时虚拟寄存器: 100000 - 149999
    static constexpr int MIR_TEMP_BASE = 100000;
    static constexpr int MIR_TEMP_MAX = 149999;

    // ARM层临时虚拟寄存器: 150000 - 199999
    static constexpr int ARM_TEMP_BASE = 150000;
    static constexpr int ARM_TEMP_MAX = 199999;

    // 溢出寄存器: 200000 - 299999
    static constexpr int SPILL_BASE = 200000;
    static constexpr int SPILL_MAX = 299999;

    // 预留扩展空间: 300000+
    static constexpr int RESERVED_BASE = 300000;
}

/**
 * @class RegisterManager
 * @brief 寄存器管理器，负责统一分配和管理所有类型的虚拟寄存器
 */
class RegisterManager {
private:
    static int nextIRRegId;
    static int nextMIRRegId;
    static int nextMIRTempRegId;
    static int nextARMTempRegId;
    static int nextSpillRegId;

    // 统一的类型映射存储
    static std::unordered_map<int, RegisterType> registerTypes;

public:
    /**
     * @brief 初始化寄存器管理器
     */
    static void initialize();

    /**
     * @brief 重置所有计数器（用于测试）
     */
    static void reset();

    // ========== 寄存器分配接口 ==========

    /**
     * @brief 获取物理寄存器ID
     * @param physRegNum 物理寄存器编号 (0-31 for GPR, 0-31 for FPR)
     * @param isFloat 是否为浮点寄存器
     * @return 物理寄存器ID
     */
    static int getPhysicalRegister(int physRegNum, bool isFloat = false);

    /**
     * @brief 获取栈指针寄存器ID
     * @return 栈指针寄存器ID (-33)
     */
    static int getStackPointer();

    /**
     * @brief 分配IR层虚拟寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateIRRegister();

    /**
     * @brief 分配MIR层普通虚拟寄存器
     * @param type 寄存器类型
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateMIRRegister(RegisterType type);

    /**
     * @brief 分配MIR层临时虚拟寄存器
     * @param type 寄存器类型
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateMIRTempRegister(RegisterType type);

    /**
     * @brief 分配ARM层临时虚拟寄存器
     * @param type 寄存器类型
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateARMTempRegister(RegisterType type);

    /**
     * @brief 分配溢出寄存器
     * @param type 寄存器类型
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateSpillRegister(RegisterType type);

    // ========== 类型判断接口 ==========

    /**
     * @brief 判断是否为物理寄存器
     */
    static bool isPhysicalRegister(int regId);

    /**
     * @brief 判断是否为通用物理寄存器(x0-x31)
     */
    static bool isPhysicalGPR(int regId);

    /**
     * @brief 判断是否为浮点物理寄存器(v0-v31)
     */
    static bool isPhysicalFPR(int regId);

    /**
     * @brief 判断是否为栈指针寄存器(sp)
     */
    static bool isStackPointer(int regId);

    /**
     * @brief 判断是否为IR层虚拟寄存器
     */
    static bool isIRRegister(int regId);

    /**
     * @brief 判断是否为MIR层普通虚拟寄存器
     */
    static bool isMIRRegister(int regId);

    /**
     * @brief 判断是否为MIR层临时虚拟寄存器
     */
    static bool isMIRTempRegister(int regId);

    /**
     * @brief 判断是否为ARM层临时虚拟寄存器
     */
    static bool isARMTempRegister(int regId);

    /**
     * @brief 判断是否为溢出寄存器
     */
    static bool isSpillRegister(int regId);

    /**
     * @brief 判断是否为任意类型的虚拟寄存器
     */
    static bool isAllocatedRegister(int regId);

    /**
     * @brief 获取寄存器类型名称
     * @param regId 寄存器ID
     * @return 类型名称字符串
     */
    static std::string getRegisterTypeName(int regId);

    // ========== 类型查询接口 ==========

    /**
     * @brief 获取任意虚拟寄存器的类型（统一接口）
     * @param regId 寄存器ID
     * @return 寄存器类型
     */
    static RegisterType getRegisterType(int regId);

    /**
     * @brief 设置虚拟寄存器的类型
     * @param regId 寄存器ID
     * @param type 寄存器类型
     */
    static void setRegisterType(int regId, RegisterType type);

    /**
     * @brief 通用的寄存器类型查询（自动判断寄存器类别）
     * @param regId 寄存器ID
     * @return 类型名称字符串
     */
    static std::string getRegisterTypeString(int regId);

    // ========== ARM物理寄存器辅助接口 ==========

    /**
     * @brief 根据ARM寄存器名称获取物理寄存器ID
     * @param regName 寄存器名称（如"x0", "x1", "v0", "v1", "sp"等）
     * @return 物理寄存器ID，如果名称无效则返回0
     */
    static int getPhysicalRegisterByName(const std::string& regName);

    /**
     * @brief 获取物理寄存器的ARM名称
     * @param regId 物理寄存器ID
     * @return ARM寄存器名称（如"x0", "v0", "sp"等）
     */
    static std::string getPhysicalRegisterName(int regId);

    /**
     * @brief 获取所有可用于分配的通用物理寄存器ID列表
     * @return 通用寄存器ID列表（遵循ARM64调用约定）
     */
    static std::vector<int> getAvailableGPRs();

    /**
     * @brief 获取所有可用于分配的浮点物理寄存器ID列表
     * @return 浮点寄存器ID列表（遵循ARM64调用约定）
     */
    static std::vector<int> getAvailableFPRs();

    /**
     * @brief 获取专门用于溢出操作的临时寄存器ID列表
     * @param isFloat 是否为浮点寄存器
     * @return 溢出临时寄存器ID列表（整数：X19,X20,X21；浮点：V16,V17,V18）
     */
    static std::vector<int> getSpillTemporaryRegisters(bool isFloat = false);

    /**
     * @brief 获取参数传递寄存器ID列表
     * @param isFloat 是否为浮点参数寄存器
     * @return 参数寄存器ID列表
     */
    static std::vector<int> getArgumentRegisters(bool isFloat = false);

    /**
     * @brief 获取被调用者保存的寄存器ID列表
     * @param isFloat 是否为浮点寄存器
     * @return 被调用者保存寄存器ID列表
     */
    static std::vector<int> getCalleeSavedRegisters(bool isFloat = false);

    /**
     * @brief 获取调用者保存的寄存器ID列表
     * @param isFloat 是否为浮点寄存器
     * @return 调用者保存寄存器ID列表
     */
    static std::vector<int> getCallerSavedRegisters(bool isFloat = false);

    /**
     * @brief 检查是否为被调用者保存的寄存器
     * @param regId 寄存器ID
     * @return 是否为被调用者保存寄存器
     */
    static bool isCalleeSaved(int regId);

    /**
     * @brief 检查是否为调用者保存的寄存器
     * @param regId 寄存器ID
     * @return 是否为调用者保存寄存器
     */
    static bool isCallerSaved(int regId);

    /**
     * @brief 获取特定索引的参数寄存器
     * @param index 参数索引（0-7）
     * @param isFloat 是否为浮点参数
     * @return 参数寄存器ID，无效索引返回0
     */
    static int getArgumentRegister(int index, bool isFloat = false);

    /**
     * @brief 获取返回值寄存器
     * @param isFloat 是否为浮点返回值
     * @return 返回值寄存器ID
     */
    static int getReturnRegister(bool isFloat = false);

    /**
     * @brief 获取临时寄存器（用于代码生成）
     * @param isFloat 是否为浮点临时寄存器
     * @return 临时寄存器ID
     */
    static int getTemporaryRegister(bool isFloat = false);

    /**
     * @brief 获取链接寄存器（LR）
     * @return 链接寄存器ID
     */
    static int getLinkRegister();

    /**
     * @brief 获取帧指针寄存器（FP）
     * @return 帧指针寄存器ID
     */
    static int getFramePointerRegister();

    /**
     * @brief 检查是否为零寄存器（XZR）
     * @param regId 寄存器ID
     * @return 是否为零寄存器
     */
    static bool isZeroRegister(int regId);

    // ========== 统计信息接口 ==========

    /**
     * @brief 获取已分配的IR寄存器数量
     */
    static int getIRRegisterCount();

    /**
     * @brief 获取已分配的MIR寄存器数量
     */
    static int getMIRRegisterCount();

    /**
     * @brief 获取已分配的MIR临时寄存器数量
     */
    static int getMIRTempRegisterCount();

    /**
     * @brief 获取已分配的ARM临时寄存器数量
     */
    static int getARMTempRegisterCount();

    /**
     * @brief 获取已分配的溢出寄存器数量
     */
    static int getSpillRegisterCount();

    /**
     * @brief 获取总的虚拟寄存器数量
     */
    static int getTotalRegisterCount();
};

/**
 * @class RegPrinter
 * @brief 虚拟寄存器打印格式化器
 */
class RegPrinter {
public:
    /**
     * @brief 格式化虚拟寄存器（正常模式）
     * @param regId 寄存器ID
     * @return 格式化后的字符串
     */
    static std::string formatVReg(int regId);
};