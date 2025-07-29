#pragma once

#include <string>
#include <stdexcept>
#include <unordered_map>

/**
 * @file VirtualRegister.h
 * @brief 统一的虚拟寄存器编号管理系统
 *
 * 该文件定义了编译器中所有虚拟寄存器的编号体系，包括：
 * - IR层虚拟寄存器 (0-9999)
 * - MIR层普通虚拟寄存器 (10000-19999)
 * - MIR层临时虚拟寄存器 (20000-29999)
 * - ARM层临时虚拟寄存器 (30000-39999)
 * - 溢出寄存器 (40000-49999)
 */

namespace VRegID {
    // IR层虚拟寄存器: 0 - 9999
    static constexpr int IR_BASE = 0;
    static constexpr int IR_MAX = 9999;

    // MIR层普通虚拟寄存器: 10000 - 19999
    static constexpr int MIR_BASE = 10000;
    static constexpr int MIR_MAX = 19999;

    // MIR层临时虚拟寄存器: 20000 - 29999
    static constexpr int MIR_TEMP_BASE = 20000;
    static constexpr int MIR_TEMP_MAX = 29999;

    // ARM层临时虚拟寄存器: 30000 - 39999
    static constexpr int ARM_TEMP_BASE = 30000;
    static constexpr int ARM_TEMP_MAX = 39999;

    // 溢出寄存器: 40000 - 49999
    static constexpr int SPILL_BASE = 40000;
    static constexpr int SPILL_MAX = 49999;

    // 预留扩展空间: 50000+
    static constexpr int RESERVED_BASE = 50000;
}

/**
 * @class VirtualRegisterManager
 * @brief 虚拟寄存器管理器，负责统一分配和管理所有类型的虚拟寄存器
 */
class VirtualRegisterManager {
private:
    static int nextIRRegId;
    static int nextMIRRegId;
    static int nextMIRTempRegId;
    static int nextARMTempRegId;
    static int nextSpillRegId;

public:
    /**
     * @brief 初始化虚拟寄存器管理器
     */
    static void initialize();

    /**
     * @brief 重置所有计数器（用于测试）
     */
    static void reset();

    // ========== 寄存器分配接口 ==========

    /**
     * @brief 分配IR层虚拟寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateIRRegister();

    /**
     * @brief 分配MIR层普通虚拟寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateMIRRegister();

    /**
     * @brief 分配MIR层临时虚拟寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateMIRTempRegister();

    /**
     * @brief 分配ARM层临时虚拟寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateARMTempRegister();

    /**
     * @brief 分配溢出寄存器
     * @return 新分配的虚拟寄存器ID
     * @throws std::runtime_error 如果编号溢出
     */
    static int allocateSpillRegister();

    // ========== 类型判断接口 ==========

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
    static bool isVirtualRegister(int regId);

    /**
     * @brief 获取寄存器类型名称
     * @param regId 寄存器ID
     * @return 类型名称字符串
     */
    static std::string getRegisterTypeName(int regId);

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
 * @enum VRegPrintMode
 * @brief 虚拟寄存器打印模式
 */
enum class VRegPrintMode {
    COMPACT,    // 紧凑模式: %0, m1, t2, a3, spill4
    NORMAL,     // 正常模式: %0, mir1, tmp2, arm3, spill4
    DETAILED    // 详细模式: IR%0, MIR_mir1[id=10001], MIR_tmp2[id=20002]
};

/**
 * @class VRegPrinter
 * @brief 虚拟寄存器打印格式化器
 */
class VRegPrinter {
private:
    static VRegPrintMode currentMode;

public:
    /**
     * @brief 设置打印模式
     */
    static void setPrintMode(VRegPrintMode mode);

    /**
     * @brief 获取当前打印模式
     */
    static VRegPrintMode getPrintMode();

    /**
     * @brief 格式化虚拟寄存器（使用当前模式）
     * @param regId 寄存器ID
     * @return 格式化后的字符串
     */
    static std::string formatVReg(int regId);

    /**
     * @brief 紧凑格式化
     * @param regId 寄存器ID
     * @return 紧凑格式字符串
     */
    static std::string formatVRegCompact(int regId);

    /**
     * @brief 正常格式化
     * @param regId 寄存器ID
     * @return 正常格式字符串
     */
    static std::string formatVRegNormal(int regId);

    /**
     * @brief 详细格式化
     * @param regId 寄存器ID
     * @return 详细格式字符串
     */
    static std::string formatVRegDetailed(int regId);
};