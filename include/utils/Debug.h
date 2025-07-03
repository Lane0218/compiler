#ifndef UTILS_DEBUG_H
#define UTILS_DEBUG_H

#include <fstream>
#include <iostream>
#include <memory>
#include <string>

namespace Utils
{

// 调试级别
enum class DebugLevel
{
    NONE = 0, // 无调试输出
    ERROR = 1, // 只输出错误
    WARN = 2, // 输出警告和错误
    INFO = 3, // 输出信息、警告和错误
    DEBUG = 4, // 输出所有调试信息
    VERBOSE = 5 // 输出详细调试信息
};

// 调试类别
enum class DebugCategory
{
    GENERAL,              // 通用调试
    IR_GEN,               // 生成IR阶段
    IR_OPT,               // IR优化阶段
    MIR_GEN,              // 生成MIR阶段
    MIR_OPT,              // MIR优化阶段
    INST_SEL,             // 指令选择阶段
    POST_INST_SEL_OPT,    // 指令选择后的优化阶段
    REG_ALLOC,            // 寄存器分配阶段
    POST_REG_ALLOC_OPT,   // 寄存器分配后的优化阶段
    ASM_PRINT,            // 汇编输出
};

class Debug
{
private:
    static DebugLevel                     currentLevel;
    static std::unique_ptr<std::ofstream> logFile;
    static bool                           enableConsole;
    static bool                           enableFile;

public:
    // 设置调试级别
    static void setDebugLevel(DebugLevel level);

    // 设置日志文件
    static void setLogFile(const std::string &filename);

    // 启用/禁用控制台输出
    static void enableConsoleOutput(bool enable);

    // 启用/禁用文件输出
    static void enableFileOutput(bool enable);

    // 基本调试输出函数
    static void print(DebugLevel level, const std::string &msg);
    static void print(DebugLevel level, DebugCategory category, const std::string &msg);

    // 便捷函数
    static void error(const std::string &msg);
    static void warn(const std::string &msg);
    static void info(const std::string &msg);
    static void debug(const std::string &msg);
    static void verbose(const std::string &msg);

    // 带类别的便捷函数
    static void error(DebugCategory category, const std::string &msg);
    static void warn(DebugCategory category, const std::string &msg);
    static void info(DebugCategory category, const std::string &msg);
    static void debug(DebugCategory category, const std::string &msg);
    static void verbose(DebugCategory category, const std::string &msg);

    // 格式化输出
    template <typename... Args> static void printf(DebugLevel level, const std::string &format, Args... args);

    // 获取当前调试级别
    static DebugLevel getDebugLevel()
    {
        return currentLevel;
    }

    // 检查是否应该输出某个级别的调试信息
    static bool shouldPrint(DebugLevel level)
    {
        return level <= currentLevel;
    }

    // 清理资源
    static void cleanup();

private:
    static std::string levelToString(DebugLevel level);
    static std::string categoryToString(DebugCategory category);
    static std::string getCurrentTime();
    static void        writeToOutput(const std::string &message);
    static std::string mapCategoryToString(DebugCategory category);
};

// 便捷宏定义
#define DEBUG_ERROR(msg)   Utils::Debug::error(msg)
#define DEBUG_WARN(msg)    Utils::Debug::warn(msg)
#define DEBUG_INFO(msg)    Utils::Debug::info(msg)
#define DEBUG_DEBUG(msg)   Utils::Debug::debug(msg)
#define DEBUG_VERBOSE(msg) Utils::Debug::verbose(msg)

#define DEBUG_ERROR_CAT(cat, msg)   Utils::Debug::error(cat, msg)
#define DEBUG_WARN_CAT(cat, msg)    Utils::Debug::warn(cat, msg)
#define DEBUG_INFO_CAT(cat, msg)    Utils::Debug::info(cat, msg)
#define DEBUG_DEBUG_CAT(cat, msg)   Utils::Debug::debug(cat, msg)
#define DEBUG_VERBOSE_CAT(cat, msg) Utils::Debug::verbose(cat, msg)

// 条件调试宏
#define DEBUG_IF(condition, level, msg)                                                                                                              \
    do                                                                                                                                               \
    {                                                                                                                                                \
        if (condition)                                                                                                                               \
            Utils::Debug::print(level, msg);                                                                                                         \
    } while (0)

} // namespace Utils

#endif // UTILS_DEBUG_H
