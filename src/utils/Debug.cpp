#include "utils/Debug.h"
#include <chrono>
#include <cstdarg>
#include <iomanip>
#include <iostream>
#include <sstream>

namespace Utils
{

// 静态成员初始化
DebugLevel                     Debug::currentLevel = DebugLevel::INFO;
std::unique_ptr<std::ofstream> Debug::logFile = nullptr;
bool                           Debug::enableConsole = true;
bool                           Debug::enableFile = false;

void Debug::setDebugLevel(DebugLevel level)
{
    currentLevel = level;
}

void Debug::setLogFile(const std::string &filename)
{
    logFile = std::make_unique<std::ofstream>(filename, std::ios::app);
    if (logFile->is_open())
    {
        enableFile = true;
        *logFile << "\n=== Debug Session Started at " << getCurrentTime() << " ===\n";
    }
    else
    {
        std::cerr << "Warning: Could not open log file: " << filename << std::endl;
        enableFile = false;
    }
}

void Debug::enableConsoleOutput(bool enable)
{
    enableConsole = enable;
}

void Debug::enableFileOutput(bool enable)
{
    enableFile = enable && (logFile != nullptr) && logFile->is_open();
}

void Debug::print(DebugLevel level, const std::string &msg)
{
    if (!shouldPrint(level))
        return;

    std::ostringstream oss;
    oss << "[" << getCurrentTime() << "] "
        << "[" << levelToString(level) << "] " << msg;

    writeToOutput(oss.str());
}

void Debug::print(DebugLevel level, DebugCategory category, const std::string &msg)
{
    if (!shouldPrint(level))
        return;

    std::ostringstream oss;
    oss << "[" << getCurrentTime() << "] "
        << "[" << levelToString(level) << "] "
        << "[" << categoryToString(category) << "] " << msg;

    writeToOutput(oss.str());
}

void Debug::error(const std::string &msg)
{
    print(DebugLevel::ERROR, msg);
}

void Debug::warn(const std::string &msg)
{
    print(DebugLevel::WARN, msg);
}

void Debug::info(const std::string &msg)
{
    print(DebugLevel::INFO, msg);
}

void Debug::debug(const std::string &msg)
{
    print(DebugLevel::DEBUG, msg);
}

void Debug::verbose(const std::string &msg)
{
    print(DebugLevel::VERBOSE, msg);
}

void Debug::error(DebugCategory category, const std::string &msg)
{
    print(DebugLevel::ERROR, category, msg);
}

void Debug::warn(DebugCategory category, const std::string &msg)
{
    print(DebugLevel::WARN, category, msg);
}

void Debug::info(DebugCategory category, const std::string &msg)
{
    print(DebugLevel::INFO, category, msg);
}

void Debug::debug(DebugCategory category, const std::string &msg)
{
    print(DebugLevel::DEBUG, category, msg);
}

void Debug::verbose(DebugCategory category, const std::string &msg)
{
    print(DebugLevel::VERBOSE, category, msg);
}

std::string Debug::levelToString(DebugLevel level)
{
    switch (level)
    {
    case DebugLevel::NONE:
        return "NONE";
    case DebugLevel::ERROR:
        return "ERROR";
    case DebugLevel::WARN:
        return "WARN";
    case DebugLevel::INFO:
        return "INFO";
    case DebugLevel::DEBUG:
        return "DEBUG";
    case DebugLevel::VERBOSE:
        return "VERBOSE";
    default:
        return "UNKNOWN";
    }
}

std::string Debug::categoryToString(DebugCategory category)
{
    switch (category)
    {
    case DebugCategory::GENERAL:
        return "GENERAL";
    case DebugCategory::IR_GEN:
        return "IR_GEN";
    case DebugCategory::IR_OPT:
        return "IR_OPT";
    case DebugCategory::MIR_GEN:
        return "MIR_GEN";
    case DebugCategory::MIR_OPT:
        return "MIR_OPT";
    case DebugCategory::INST_SEL:
        return "INST_SEL";
    case DebugCategory::POST_INST_SEL_OPT:
        return "POST_INST_SEL_OPT";
    case DebugCategory::REG_ALLOC:
        return "REG_ALLOC";
    case DebugCategory::POST_REG_ALLOC_OPT:
        return "POST_REG_ALLOC_OPT";
    case DebugCategory::ASM_PRINT:
        return "ASM_PRINT";
    default:
        return "UNKNOWN";
    }
}

std::string Debug::getCurrentTime()
{
    auto now = std::chrono::system_clock::now();
    auto time_t = std::chrono::system_clock::to_time_t(now);
    auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(now.time_since_epoch()) % 1000;

    std::ostringstream oss;
    oss << std::put_time(std::localtime(&time_t), "%H:%M:%S");
    oss << "." << std::setfill('0') << std::setw(3) << ms.count();
    return oss.str();
}

void Debug::writeToOutput(const std::string &message)
{
    if (enableConsole)
    {
        std::cout << message << std::endl;
    }

    if (enableFile && logFile && logFile->is_open())
    {
        *logFile << message << std::endl;
        logFile->flush(); // 确保立即写入文件
    }
}

void Debug::cleanup()
{
    if (logFile && logFile->is_open())
    {
        *logFile << "=== Debug Session Ended at " << getCurrentTime() << " ===\n\n";
        logFile->close();
    }
}

// 模板函数实现
template <typename... Args> void Debug::printf(DebugLevel level, const std::string &format, Args... args)
{
    if (!shouldPrint(level))
        return;

    // 简单的格式化实现
    std::ostringstream oss;
    oss << format;
    // 这里可以实现更复杂的格式化，暂时简化
    print(level, oss.str());
}

} // namespace Utils
