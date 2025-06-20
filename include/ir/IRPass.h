// IR Pass基类
#ifndef IR_IRPASS_H
#define IR_IRPASS_H

#include <memory>
#include <string>
#include "IR.h"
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
class IRPass
{
protected:
    std::string passName;
    PassType    passType;
    bool        enabled;

public:
    IRPass(const std::string &name, PassType type)
        : passName(name)
        , passType(type)
        , enabled(true)
    {
    }
    virtual ~IRPass() = default;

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
class ModulePass : public IRPass
{
protected:
    sysy::Module *module;

public:
    ModulePass(const std::string &name)
        : IRPass(name, PassType::ModulePass)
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
class FunctionPass : public IRPass
{
protected:
    sysy::Function *function;

public:
    FunctionPass(const std::string &name)
        : IRPass(name, PassType::FunctionPass)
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
class BasicBlockPass : public IRPass
{
protected:
    sysy::BasicBlock *basicBlock;

public:
    BasicBlockPass(const std::string &name)
        : IRPass(name, PassType::BasicBlockPass)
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

} // namespace IR

#endif // IR_IRPASS_H
