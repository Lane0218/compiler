#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include "IRPassInfo.h"
#include <vector>
#include <unordered_set>
#include <unordered_map>

namespace IRpass {

/**
 * @brief 尾递归优化Pass
 * 
 * 该Pass将函数中的尾递归调用转换为循环，以减少函数调用开销和栈空间使用。
 * 
 * 尾递归的特征：
 * 1. 递归调用是函数中的最后一个操作
 * 2. 递归调用的返回值直接作为当前函数的返回值
 * 3. 递归调用后没有其他计算
 * 
 * 优化策略：
 * 1. 识别尾递归调用
 * 2. 在函数入口创建PHI节点替代原始参数
 * 3. 将尾递归调用转换为参数更新和跳转到循环头
 * 4. 正确维护控制流图和PHI节点的incoming值
 */
class TailRecursionEliminationPass : public FunctionPass {
public:
    explicit TailRecursionEliminationPass();
    
    // 在函数上运行尾递归优化
    bool runOnTarget(sysy::Function* function) override;

private:
    /**
     * @brief 检查指令是否为尾递归调用
     * @param callInst 要检查的调用指令
     * @param function 当前函数
     * @return 如果是尾递归调用返回true
     */
    bool isTailRecursiveCall(sysy::CallInst* callInst, sysy::Function* function);
    
    /**
     * @brief 检查调用指令后是否只有返回指令
     * @param callInst 调用指令
     * @return 如果调用后只有返回指令返回true
     */
    bool isLastInstructionBeforeReturn(sysy::CallInst* callInst);
    
    /**
     * @brief 将尾递归调用转换为循环
     * @param function 要优化的函数
     * @param tailCalls 尾递归调用列表
     * @return 如果成功转换返回true
     */
    bool convertTailRecursionToLoop(sysy::Function* function, 
                                   const std::vector<sysy::CallInst*>& tailCalls);
    

    

    
    /**
     * @brief 将尾递归调用替换为参数更新和跳转
     * @param tailCall 尾递归调用
     * @param loopHeader 循环头基本块
     * @param paramPhiMap 参数到PHI节点的映射
     */
    void replaceTailCallWithLoop(sysy::CallInst* tailCall,
                                sysy::BasicBlock* loopHeader,
                                const std::unordered_map<sysy::Value*, sysy::PhiInst*>& paramPhiMap);

    /**
     * @brief 重构函数以支持循环（新的安全实现）
     * @param function 要重构的函数
     * @param entryBlock 入口基本块
     * @param args 函数参数
     * @param tailCalls 尾递归调用列表
     * @return 是否成功重构
     */
    bool reconstructFunctionWithLoop(sysy::Function* function,
                                   sysy::BasicBlock* entryBlock,
                                   const std::vector<std::unique_ptr<sysy::Argument>>& args,
                                   const std::vector<sysy::CallInst*>& tailCalls);

    /**
     * @brief 执行简化的尾递归优化
     * @param function 要优化的函数
     * @param entryBlock 入口基本块
     * @param args 函数参数
     * @param tailCalls 尾递归调用列表
     * @return 是否成功优化
     */
    bool performSimpleTailRecursionOptimization(sysy::Function* function,
                                              sysy::BasicBlock* entryBlock,
                                              const sysy::range<std::vector<std::unique_ptr<sysy::Argument>>::const_iterator>& args,
                                              const std::vector<sysy::CallInst*>& tailCalls);

    /**
     * @brief 移动入口块指令到循环头
     * @param entryBlock 入口基本块
     * @param loopHeader 循环头基本块
     */
    void moveEntryInstructionsToLoop(sysy::BasicBlock* entryBlock,
                                   sysy::BasicBlock* loopHeader);

    /**
     * @brief 重定向入口块到循环头
     * @param entryBlock 入口基本块
     * @param loopHeader 循环头基本块
     */
    void redirectEntryToLoop(sysy::BasicBlock* entryBlock, sysy::BasicBlock* loopHeader);

    /**
     * @brief 将尾递归调用转换为循环跳转
     * @param tailCall 尾递归调用
     * @param loopHeader 循环头基本块
     * @param paramPhiMap 参数到PHI节点的映射
     */
    void convertTailCallToLoopJump(sysy::CallInst* tailCall,
                                 sysy::BasicBlock* loopHeader,
                                 const std::unordered_map<sysy::Value*, sysy::PhiInst*>& paramPhiMap);

    /**
     * @brief 移动alloca指令到新的entry块
     * @param oldEntry 原entry块
     * @param newEntry 新entry块
     */
    void moveAllocaToNewEntry(sysy::BasicBlock* oldEntry, sysy::BasicBlock* newEntry);

    /**
     * @brief 获取基本块中的所有PHI指令
     * @param block 基本块
     * @return PHI指令列表
     */
    std::vector<sysy::PhiInst*> getPhiInstructions(sysy::BasicBlock* block);



    /**
     * @brief 在循环头添加跳转到条件检查的指令
     * @param loopHeader 循环头
     * @param tailCall 尾调用（用于查找条件检查块）
     */
    void addJumpToConditionCheck(sysy::BasicBlock* loopHeader, sysy::CallInst* tailCall);

    /**
     * @brief 将尾调用替换为跳转指令
     * @param tailCall 尾调用
     * @param loopHeader 循环头
     */
    void replaceTailCallWithJump(sysy::CallInst* tailCall, sysy::BasicBlock* loopHeader);

    // 统计信息
    int functionsOptimized = 0;
    int tailCallsEliminated = 0;
};

} // namespace IRpass
