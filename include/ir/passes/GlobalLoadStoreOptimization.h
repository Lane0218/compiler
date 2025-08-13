#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include <map>
#include <string>
#include <vector>
#include <memory>
#include <unordered_map>

namespace sysy {
    class Function;
    class BasicBlock;
    class Instruction;
    class StoreInst;
    class LoadInst;
    class GlobalValue;
    class Value;
    class ConstantValue;
}

namespace IRpass {

/**
 * @brief 全局变量Load-Store优化遍
 *
 * 在基本块级别进行全局变量的Load-Store优化：
 * - 识别对同一全局变量的重复load操作
 * - 将重复的load操作替换为第一次load的结果
 * - 识别store后紧跟的load操作，用store的值替换load
 * - 处理全局变量的别名分析，确保优化的正确性
 */
class GlobalLoadStoreOptimizationPass : public FunctionPass {
public:
    GlobalLoadStoreOptimizationPass() : FunctionPass("GlobalLoadStoreOptimization") {}
    ~GlobalLoadStoreOptimizationPass() = default;

    bool runOnTarget(sysy::Function* function) override;
    std::string getName() const { return "GlobalLoadStoreOptimization"; }

private:
    /**
     * @brief 在单个基本块内进行全局变量Load-Store优化
     * @param block 要处理的基本块
     * @return 是否发生了修改
     */
    bool processBasicBlock(sysy::BasicBlock* block);

    /**
     * @brief 生成全局变量的唯一标识符
     * @param globalVar 全局变量指针
     * @return 唯一标识符字符串
     */
    std::string getGlobalVarKey(sysy::Value* globalVar);

    /**
     * @brief 检查指令是否可能修改全局变量
     * @param inst 要检查的指令
     * @return 是否可能修改全局变量
     */
    bool mayModifyGlobalMemory(sysy::Instruction* inst);

    /**
     * @brief 检查是否为全局变量的直接访问
     * @param pointer 指针值
     * @return 是否为全局变量
     */
    bool isGlobalVariable(sysy::Value* pointer);

    /**
     * @brief 检查两个指针是否指向同一个全局变量
     * @param ptr1 第一个指针
     * @param ptr2 第二个指针
     * @return 是否指向同一个全局变量
     */
    bool isSameGlobalVariable(sysy::Value* ptr1, sysy::Value* ptr2);

    /**
     * @brief 安全地删除指令
     * @param inst 要删除的指令
     */
    void removeInstructionSafe(sysy::Instruction* inst);

    // 统计信息
    int redundantLoadsEliminated = 0;
    int storeToLoadForwarded = 0;
};

} // namespace IRpass
