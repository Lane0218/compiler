//  IR Pass管理器
#ifndef IR_IRPASSMANAGER_H
#define IR_IRPASSMANAGER_H

#include <memory>
#include <unordered_map>
#include <vector>
#include <string>
// 使用正确的命名空间
namespace sysy
{
class Module;
class Function;
class BasicBlock;
}

namespace IRpass
{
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

public:
    BasePass(const std::string &name, PassType type)
        : passName(name)
        , passType(type)
        , enabled(true)
    {
    }
    virtual ~BasePass() = default;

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

// 模块级Pass - 修复：使用正确的类型
class ModulePass : public BasePass
{
protected:
    sysy::Module *module;

public:
    ModulePass(const std::string &name)
        : BasePass(name, PassType::ModulePass)
        , module(nullptr)
    {
    }

    void setModule(sysy::Module *mod)
    {
        module = mod;
    }
    virtual bool runOnModule(sysy::Module *module) = 0;

    bool run() override
    {
        if (!enabled || !module)
            return false;
        return runOnModule(module);
    }
};

// 函数级Pass - 修复：使用正确的类型
class FunctionPass : public BasePass
{
protected:
    sysy::Function *function;

public:
    FunctionPass(const std::string &name)
        : BasePass(name, PassType::FunctionPass)
        , function(nullptr)
    {
    }

    void setFunction(sysy::Function *func)
    {
        function = func;
    }
    virtual bool runOnFunction(sysy::Function *function) = 0;

    bool run() override
    {
        if (!enabled || !function)
            return false;
        return runOnFunction(function);
    }
};

// 基本块级Pass - 修复：使用正确的类型
class BasicBlockPass : public BasePass
{
protected:
    sysy::BasicBlock *basicBlock;

public:
    BasicBlockPass(const std::string &name)
        : BasePass(name, PassType::BasicBlockPass)
        , basicBlock(nullptr)
    {
    }

    void setBasicBlock(sysy::BasicBlock *bb)
    {
        basicBlock = bb;
    }
    virtual bool runOnBasicBlock(sysy::BasicBlock *basicBlock) = 0;

    bool run() override
    {
        if (!enabled || !basicBlock)
            return false;
        return runOnBasicBlock(basicBlock);
    }
};

class IRPassManager
{
private:
    std::vector<std::unique_ptr<BasePass>>  passes;
    std::unordered_map<std::string, bool> passEnabled;

    // 统计信息
    int totalTransformations;
    int passesRun;

public:
    IRPassManager();
    ~IRPassManager() = default;

    // Pass管理
    void addPass(std::unique_ptr<BasePass> pass);
    void enablePass(const std::string &passName);
    void disablePass(const std::string &passName);
    void clearPasses();

    // 运行Pass - 修复：使用正确的类型
    bool runOnModule(sysy::Module *module);
    bool runOnFunction(sysy::Function *function);
    bool runOnBasicBlock(sysy::BasicBlock *basicBlock);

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
