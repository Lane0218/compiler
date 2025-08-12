#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include "IRBuilder.h"
#include <vector>
#include <unordered_map>

namespace IRpass {

/**
 * 函数内联优化（精简版）
 * - 目标：把小型叶子函数，以及单基本块/单返回的函数内联到调用点
 * - 典型收益：去掉 _and/_or/_xor/rotl* 这类 tiny helper 的调用开销
 */
class FunctionInliningPass : public ModulePass {
public:
    explicit FunctionInliningPass();

    bool runOnTarget(sysy::Module* module) override;
    void printStatistics() const override;
    void resetStatistics() override;

private:
    // —— 策略阈值（可按需微调）——
    static constexpr int SMALL_FUNC_THRESHOLD = 20;   // 小函数：直接内联的上限（提高以支持get_random）
    static constexpr int LEAF_FUNC_THRESHOLD  = 25;   // 叶子函数：允许稍大一点

    // —— 统计 —— 
    int functionsInlined_ = 0;
    int callSitesInlined_ = 0;

    // —— 选择器 —— 
    bool shouldInline(sysy::Function* f, sysy::Module* m);
    int  functionSize(sysy::Function* f) const;
    bool isLeaf(sysy::Function* f) const;                    // 无内部非外部调用
    bool isDirectRecursive(sysy::Function* f) const;         // 直接递归
    bool hasSideEffects(sysy::Function* f);                  // 检查是否有副作用
    std::vector<sysy::CallInst*> callSites(sysy::Function* f, sysy::Module* m) const;

    // 副作用分析的辅助方法
    bool isSafeStatefulFunction(sysy::Function* f);
    bool isSafeGlobalStore(sysy::GlobalValue* global, sysy::Function* f);
    bool isExternalMemoryStore(sysy::Value* ptr);

    // 常量参数检查
    bool hasAllConstantArgumentCallSites(sysy::Function* f, sysy::Module* m);

    // —— 执行 —— 
    bool inlineFunction(sysy::Function* callee, sysy::Module* m);
    bool inlineAt(sysy::CallInst* call);                     // 只处理单BB/单返回函数
    bool cloneSingleBlockBody(sysy::Function* callee,
                              sysy::CallInst* call,
                              std::unordered_map<sysy::Value*, sysy::Value*>& vmap);
    std::vector<sysy::CallInst*> getCallSites(sysy::Function* f, sysy::Module* m);
    bool isAddressTaken(sysy::Function* f, sysy::Module* m);
};

} // namespace IRpass
