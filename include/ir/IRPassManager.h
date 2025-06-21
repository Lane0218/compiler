//  IR Pass管理器
#ifndef IR_IRPASSMANAGER_H
#define IR_IRPASSMANAGER_H

#include "IRPass.h"
#include <memory>
#include <unordered_map>
#include <vector>

// 使用正确的命名空间
namespace sysy
{
class Module;
class Function;
class BasicBlock;
}

namespace IRpass
{

class IRPassManager
{
private:
    std::vector<std::unique_ptr<IRPass>>  passes;
    std::unordered_map<std::string, bool> passEnabled;

    // 统计信息
    int totalTransformations;
    int passesRun;

public:
    IRPassManager();
    ~IRPassManager() = default;

    // Pass管理
    void addPass(std::unique_ptr<IRPass> pass);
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
