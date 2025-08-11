//  IR优化器主控制器
#ifndef IR_IROPTIMIZER_H
#define IR_IROPTIMIZER_H


#include <memory>
#include "IRPassInfo.h"
#include "IRPassManager.h"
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
    std::unique_ptr<IRPassInfoManager> infoManager;
    bool                           statisticsEnabled;

public:
    IROptimizer();
    ~IROptimizer() = default;

    // 主要优化接口 - 修复：使用正确的类型
    bool optimize(sysy::Module *module);
    bool optimize(sysy::Module *module, bool enableAllOpt);

    // Pass管理
    void addCustomPass(std::unique_ptr<BasePass> pass);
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
    void setupDefaultPasses(bool enableAllOpt);
    
    // 新增：初始化分析信息管理器
    void initializeInfoManager(sysy::Module* module) {
        infoManager = std::make_unique<IRPassInfoManager>(module);
        infoManager->initialize();
    }
    // 新增：获取分析信息管理器
    IRPassInfoManager* getInfoManager() const { return infoManager.get(); }

    // 统计信息
    void printOptimizationSummary() const;
    void resetStatistics();

    // 禁用拷贝
    IROptimizer(const IROptimizer &) = delete;
    IROptimizer &operator=(const IROptimizer &) = delete;
};

} // namespace IR

#endif // IR_IROPTIMIZER_H
