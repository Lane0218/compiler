//  IR优化器主控制器
#ifndef IR_IROPTIMIZER_H
#define IR_IROPTIMIZER_H

#include "IRPassManager.h"
#include <memory>
#include "passes/Mem2Reg.h"
// 使用正确的命名空间
namespace sysy
{
class Module;
}

namespace IRpass
{

class IROptimizer
{
private:
    std::unique_ptr<IRPassManager> passManager;
    bool                           statisticsEnabled; // 修复：重命名避免冲突

public:
    IROptimizer();
    ~IROptimizer() = default;

    // 主要优化接口 - 修复：使用正确的类型
    bool optimize(sysy::Module *module);

    // Pass管理
    void addCustomPass(std::unique_ptr<IRPass> pass);
    void enablePass(const std::string &passName);
    void disablePass(const std::string &passName);

    // 配置 - 修复：重命名函数避免冲突
    void setStatisticsEnabled(bool enable)
    {
        statisticsEnabled = enable;
    }
    bool isStatisticsEnabled() const
    {
        return statisticsEnabled;
    }
    void setupDefaultPasses();
    
    

    // 统计信息
    void printOptimizationSummary() const;
    void resetStatistics();

    // 禁用拷贝
    IROptimizer(const IROptimizer &) = delete;
    IROptimizer &operator=(const IROptimizer &) = delete;
};

} // namespace IR

#endif // IR_IROPTIMIZER_H
