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

// 循环展开上下文类
class LoopUnrollContext {
private:
    LoopInfo* lpctx;
    DomTreeInfo* domctx;

    using ValueMap = std::map<sysy::Value*, sysy::Value*>;

public:
    LoopUnrollContext() : lpctx(nullptr), domctx(nullptr) {}

    // 运行循环展开优化
    void run(sysy::Function* func, IRPassInfoManager* tp);

private:
    bool shouldUnroll(Loop* loop);
    bool runOnLoop(Loop* loop, sysy::Function* func);
    void constUnroll(Loop* loop, sysy::Function* func);
    void dynamicUnroll(Loop* loop, sysy::Function* func);

    bool isConstBound(Loop* loop);
    bool runInnerToOuter(Loop* loop, sysy::Function* func);
    int getBestUnrollFactor(Loop* loop);
    int estimateTripCount(Loop* loop);

    // 检测是否为load-store密集型循环
    bool isLoadStoreIntensiveLoop(Loop* loop);

    // 辅助函数：计算部分展开的新终值
    int calculateNewEndValue(sysy::Value::Kind cmpKind, int startValue, int mainLoopIterations);

};

// 循环展开主入口函数，风格与 LICM 一致
void runLoopUnroll(sysy::Function* function, IRPassInfoManager* passInfo);

} // namespace IRpass 