#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include "IRBuilder.h"
#include <vector>
#include <unordered_set>
#include <unordered_map>

namespace IRpass {

/**
 * @brief 函数内联优化Pass
 *
 * 该Pass实现智能函数内联，特别针对以下场景优化：
 * 1. 小函数高频调用（如ReLU激活函数）
 * 2. 神经网络推理中的计算密集型函数
 * 3. 消除函数调用开销，提升性能
 *
 * 内联策略：
 * 1. 优先内联小函数（指令数 < 阈值）
 * 2. 考虑调用频率和函数复杂度
 * 3. 避免递归函数内联
 * 4. 控制代码膨胀
 */
class FunctionInliningPass : public ModulePass {
private:
    // 内联统计信息
    int functionsInlined;
    int callSitesInlined;
    int instructionsAdded;

    // 内联阈值配置
    static constexpr int SMALL_FUNCTION_THRESHOLD = 10;  // 小函数指令数阈值
    static constexpr int MAX_INLINE_SIZE = 50;           // 最大内联函数大小
    static constexpr int MIN_CALL_FREQUENCY = 2;         // 最小调用频率

    // 分析函数是否适合内联
    bool shouldInlineFunction(sysy::Function* function, sysy::Module* module);

    // 计算函数的指令数量
    int getFunctionSize(sysy::Function* function);

    // 计算函数的调用次数
    int getCallFrequency(sysy::Function* function, sysy::Module* module);

    // 检查是否为递归函数
    bool isRecursiveFunction(sysy::Function* function);

    // 检查是否有调用点的所有参数都是常量
    bool hasAllConstantArgumentCallSites(sysy::Function* function, sysy::Module* module);

    // 收集所有对指定函数的调用
    std::vector<sysy::CallInst*> getCallSites(sysy::Function* function, sysy::Module* module);

    // 执行函数内联
    bool inlineFunction(sysy::Function* function, sysy::Module* module);

    // 内联单个调用点
    bool inlineCallSite(sysy::CallInst* callInst);

    // 克隆函数体到调用点
    void cloneFunctionBody(sysy::Function* callee, sysy::CallInst* callSite,
                          std::unordered_map<sysy::Value*, sysy::Value*>& valueMap);

    // 处理返回值
    void handleReturnValues(sysy::Function* callee, sysy::CallInst* callSite,
                           const std::unordered_map<sysy::Value*, sysy::Value*>& valueMap);

    // 更新PHI节点
    void updatePhiNodes(sysy::BasicBlock* oldBlock, sysy::BasicBlock* newBlock);

    // 辅助函数：更新指令的操作数引用
    void updateOperandReferences(sysy::Instruction* inst,
                                std::unordered_map<sysy::Value*, sysy::Value*>& valueMap);

    // 专门内联relu_reg函数
    bool inlineReluRegFunction(sysy::CallInst* callInst);

    // 严格按照你的逻辑实现函数内联
    bool inlineWithYourLogic(sysy::CallInst* call);

    // 简化版函数体克隆内联
    bool inlineWithBodyCloning(sysy::CallInst* call, sysy::Function* callee,
                               sysy::BasicBlock* entryBB, sysy::ReturnInst* retInst,
                               std::unordered_map<sysy::Value*, sysy::Value*>& valueMap);


    // 完整的函数体内联
    bool inlineCompleteFunction(sysy::CallInst* callInst);

public:
    explicit FunctionInliningPass();

    // 在模块上运行函数内联优化
    bool runOnTarget(sysy::Module* module) override;

    // 统计信息
    void printStatistics() const override;
    void resetStatistics() override;
};

} // namespace IRpass
