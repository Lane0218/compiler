// MIR层优化器
#ifndef MIR_MIROPTIMIZER_H
#define MIR_MIROPTIMIZER_H

#include "mir/MIR.h"
#include <memory>
#include <string>
#include <unordered_map>
#include <vector>

namespace MIR {

// 前向声明
class MIROptimizer;

/**
 * MIRPass - MIR优化Pass基类
 * 所有MIR优化Pass需要继承此类并实现run方法
 */
class MIRPass {
protected:
    std::string name;
    bool enabled;
    MIROptimizer* optimizer;

public:
    MIRPass(const std::string& passName, MIROptimizer* opt = nullptr) 
        : name(passName), enabled(true), optimizer(opt) {}
    virtual ~MIRPass() = default;

    // 基本信息
    const std::string& getName() const { return name; }
    bool isEnabled() const { return enabled; }
    void setEnabled(bool enable) { enabled = enable; }
    void setOptimizer(MIROptimizer* opt) { optimizer = opt; }

    // 执行优化Pass的主方法，返回值表示是否修改了代码
    virtual bool run(MachineModule* module) = 0;
    
    // 统计信息
    virtual void printStatistics() const {}
    virtual void resetStatistics() {}
};

/**
 * MachineFunctionPass - 处理单个函数的优化Pass基类
 */
class MachineFunctionPass : public MIRPass {
public:
    MachineFunctionPass(const std::string& passName, MIROptimizer* opt = nullptr)
        : MIRPass(passName, opt) {}
        
    // 在整个模块上运行，内部会对每个函数调用runOnFunction
    bool run(MachineModule* module) override final;
    
    // 子类需要实现的函数级优化方法
    virtual bool runOnFunction(MachineFunction* function) = 0;
};

/**
 * MachineBlockPass - 处理单个基本块的优化Pass基类
 */
class MachineBlockPass : public MIRPass {
public:
    MachineBlockPass(const std::string& passName, MIROptimizer* opt = nullptr)
        : MIRPass(passName, opt) {}
        
    // 在整个模块上运行，内部会对每个基本块调用runOnBasicBlock
    bool run(MachineModule* module) override final;
    
    // 子类需要实现的基本块级优化方法
    virtual bool runOnBasicBlock(MachineBasicBlock* block) = 0;
};

/**
 * MIROptimizer - MIR层优化的主要入口点
 * 负责管理和执行所有MIR优化Pass
 */
class MIROptimizer {
private:
    std::vector<std::unique_ptr<MIRPass>> passes;
    std::unordered_map<std::string, bool> passEnabled;
    
    // 分析信息缓存
    std::unordered_map<MachineFunction*, std::unordered_set<int>> liveVars;
    std::unordered_map<MachineFunction*, bool> liveVarsValid;
    
    // 统计信息
    int totalPasses;
    int transformations;
    bool statisticsEnabled;
    int optimizationLevel;

public:
    MIROptimizer();
    ~MIROptimizer() = default;

    // 主要优化接口
    bool optimize(MachineModule* module);

    // Pass管理
    void addPass(std::unique_ptr<MIRPass> pass);
    void enablePass(const std::string& passName);
    void disablePass(const std::string& passName);
    void clearPasses();
    
    // 设置Pass
    void setupPasses();

    // 分析信息访问
    const std::unordered_set<int>& getLiveVars(MachineFunction* func);
    void invalidateLiveVars(MachineFunction* func);
    
    // 配置
    void setStatisticsEnabled(bool enable) { statisticsEnabled = enable; }
    bool isStatisticsEnabled() const { return statisticsEnabled; }
    void setOptimizationLevel(int level) { optimizationLevel = level; }
    int getOptimizationLevel() const { return optimizationLevel; }
    
    // 统计信息
    void printStatistics() const;
    void resetStatistics();
    
    // 禁用拷贝
    MIROptimizer(const MIROptimizer&) = delete;
    MIROptimizer& operator=(const MIROptimizer&) = delete;
};

} // namespace MIR

#endif // MIR_MIROPTIMIZER_H
