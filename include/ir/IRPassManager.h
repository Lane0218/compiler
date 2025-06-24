//  IR Pass管理器
#ifndef IR_IRPASSMANAGER_H
#define IR_IRPASSMANAGER_H

#include <memory>
#include <unordered_map>
#include <vector>
#include <string>
#include"ir/passes/IRUtils.h"
// 使用正确的命名空间
namespace sysy
{
class Module;
class Function;
class BasicBlock;
}

namespace IRpass
{
class IRPassInfoManager; // 向前声明

// Pass类型
enum class PassType
{
    ModulePass, // 模块级Pass
    FunctionPass, // 函数级Pass
    BasicBlockPass // 基本块级Pass
};

// Pass基类
class BasePass
{
protected:
    std::string passName;
    PassType    passType;
    bool        enabled;
    IRPassInfoManager* passInfo = nullptr; // 1. 在基类中添加指针

public:
    BasePass(const std::string &name, IRPassInfoManager* info = nullptr)
        : passName(name)
        , enabled(true)
        , passInfo(info)
    {
    }
    virtual ~BasePass() = default;

    // 2. 添加设置分析信息的方法
    virtual void setPassInfoManager(IRPassInfoManager* info) {
        passInfo = info;
    }

    // 基本信息
    const std::string &getName() const
    {
        return passName;
    }
    PassType getType() const
    {
        return passType;
    }
    bool isEnabled() const
    {
        return enabled;
    }
    void setEnabled(bool enable)
    {
        enabled = enable;
    }

    // 纯虚函数，子类必须实现
    virtual bool run() = 0;

    // 统计信息
    virtual void printStatistics() const
    {
    }
    virtual void resetStatistics()
    {
    }
};

// 通用 Pass 模板类
// T: 目标类型（如 sysy::Module, sysy::Function, sysy::BasicBlock）
template<typename T>
class GenericPass : public BasePass
{
protected:
    T* target;

public:
    GenericPass(const std::string& name, IRPassInfoManager* info = nullptr)
        : BasePass(name, info), target(nullptr) {
        // 根据模板类型自动设置 PassType
        if constexpr (std::is_same_v<T, sysy::Module>) {
            passType = PassType::ModulePass;
        } else if constexpr (std::is_same_v<T, sysy::Function>) {
            passType = PassType::FunctionPass;
        } else if constexpr (std::is_same_v<T, sysy::BasicBlock>) {
            passType = PassType::BasicBlockPass;
        }
    }

    void setTarget(T* t) { target = t; }

    virtual bool runOnTarget(T* t) = 0;

    bool run() override {
        if (!enabled || !target)
            return false;
        return runOnTarget(target);
    }

};

using ModulePass = GenericPass<sysy::Module>;
using FunctionPass = GenericPass<sysy::Function>;
using BasicBlockPass = GenericPass<sysy::BasicBlock>;

class IRPassManager
{
private:
    std::unique_ptr<IRPassInfoManager> passInfo;
    std::vector<std::unique_ptr<BasePass>>  passes;
    std::unordered_map<std::string, bool> passEnabled;

    // 统计信息
    int totalTransformations;
    int passesRun;

public:
    IRPassManager(sysy::Module* module);
    ~IRPassManager() = default;

    // Pass管理
    void addPass(std::unique_ptr<BasePass> pass);
    void enablePass(const std::string &passName);
    void disablePass(const std::string &passName);
    void clearPasses();

    // 运行Pass - 修复：使用正确的类型
    bool runOnModule(sysy::Module *module);

    // 预定义Pass组合
    void setupBasicPasses(); // 基本优化Pass
    void setupStandardPasses(); // 标准优化Pass
    void setupAggressivePasses(); // 激进优化Pass

    // 统计信息
    int getTotalTransformations() const
    {
        return totalTransformations;
    }
    int getPassesRun() const
    {
        return passesRun;
    }
    void resetStatistics();
    void printStatistics() const;
    // Existing code...
    size_t getTransformations() const { return totalTransformations; }  // ✅ New getter
    //size_t getPassesRun() const { return passesRun; }                   // ✅ New getter

    // 调试
    void listPasses() const;
    bool hasPass(const std::string &passName) const;

    // 禁用拷贝
    IRPassManager(const IRPassManager &) = delete;
    IRPassManager &operator=(const IRPassManager &) = delete;
};

} // namespace IR
#endif // IR_IRPASSMANAGER_H

