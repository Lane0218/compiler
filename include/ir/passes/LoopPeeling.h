#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include <vector>
#include <memory>
#include <set>
#include <map>

namespace IRpass {

// 前向声明
class Loop;
class LoopInfo;
class DomTreeInfo;

// 循环剥除Pass类
class LoopPeelingPass : public FunctionPass {
public:
    explicit LoopPeelingPass() : FunctionPass("LoopPeeling") {}
    
    // 在函数上运行循环剥除优化
    bool runOnTarget(sysy::Function* function) override;
};

// 循环剥除上下文类
class LoopPeelingContext {
private:
    LoopInfo* lpctx;
    DomTreeInfo* domctx;
    
    // 值映射表，用于克隆指令时维护值对应关系
    using ValueMap = std::map<sysy::Value*, sysy::Value*>;
    
public:
    LoopPeelingContext() : lpctx(nullptr), domctx(nullptr) {}
    
    // 运行循环剥除优化
    void run(sysy::Function* func, IRPassInfoManager* tp);
    
private:
    // 判断是否应该进行循环剥除
    bool shouldPeel(Loop* loop);
    
    // 在单个循环上运行优化
    void runOnLoop(Loop* loop, sysy::Function* func);
    
    // 执行循环剥除操作
    void peelLoop(Loop* loop, sysy::Function* func);
    
    // 辅助函数
    sysy::Value* findIncrement(sysy::Value* phi, sysy::BasicBlock* latch);
    bool isConstantStep(sysy::Value* inst);
    void cloneInstructions(sysy::BasicBlock* src, sysy::BasicBlock* dst, ValueMap& valueMap);
    bool canExecuteAtLeastOnce(Loop* loop);
    bool containsCriticalExit(Loop* loop);
    sysy::BasicBlock* getPreheader(Loop* loop);
};

// 循环剥除主入口函数
void runLoopPeeling(sysy::Function* function);

} // namespace IRpass 