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
    class GetElementPtrInst;
    class Value;
    class ConstantValue;
}

namespace IRpass {

/**
 * @brief 数组Store-to-Load传播优化遍
 *
 * 在基本块级别进行数组元素的Store-to-Load传播：
 * - 识别对同一GEP地址的store和load操作
 * - 将load操作替换为对应的store值
 * - 删除冗余的load指令
 */
class ArrayStoreToLoadPass : public FunctionPass {
public:
    ArrayStoreToLoadPass() : FunctionPass("ArrayStoreToLoad") {}
    ~ArrayStoreToLoadPass() = default;

    bool runOnTarget(sysy::Function* function) override;
    std::string getName() const { return "ArrayStoreToLoad"; }

private:
    /**
     * @brief 在单个基本块内消除重复的GEP指令
     * @param block 要处理的基本块
     * @return 是否发生了修改
     */
    bool eliminateDuplicateGEPInBlock(sysy::BasicBlock* block);

    /**
     * @brief 在单个基本块内进行Store-to-Load传播
     * @param block 要处理的基本块
     * @return 是否发生了修改
     */
    bool processBasicBlock(sysy::BasicBlock* block);

    /**
     * @brief 生成指针的唯一标识符
     * @param pointer 指针值
     * @return 唯一标识符字符串
     */
    std::string getPointerKey(sysy::Value* pointer);

    /**
     * @brief 生成GEP指令的唯一标识符
     * @param gep GEP指令
     * @return 唯一标识符字符串
     */
    std::string getGEPKey(sysy::GetElementPtrInst* gep);

    /**
     * @brief 生成GEP指令的语义标识符（基于地址语义而不是指令本身）
     * @param gep GEP指令
     * @return 语义标识符字符串
     */
    std::string getSemanticGEPKey(sysy::GetElementPtrInst* gep);

    /**
     * @brief 消除重复的GEP指令
     * @param function 要处理的函数
     * @return 是否发生了修改
     */
    bool eliminateDuplicateGEPs(sysy::Function* function);

    /**
     * @brief 检查两个GEP指令是否访问相同的内存位置
     * @param gep1 第一个GEP指令
     * @param gep2 第二个GEP指令
     * @return 是否访问相同位置
     */
    bool isSameMemoryLocation(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2);

    /**
     * @brief 检查两个GEP指令是否等价（可以合并）
     * @param gep1 第一个GEP指令
     * @param gep2 第二个GEP指令
     * @return 是否等价
     */
    bool areGEPsEquivalent(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2);

    /**
     * @brief 检查两个Value是否等价
     * @param val1 第一个Value
     * @param val2 第二个Value
     * @return 是否等价
     */
    bool areValuesEquivalent(sysy::Value* val1, sysy::Value* val2);

    /**
     * @brief 检查指令是否可能修改内存
     * @param inst 要检查的指令
     * @return 是否可能修改内存
     */
    bool mayModifyMemory(sysy::Instruction* inst);

    /**
     * @brief 安全地删除指令
     * @param inst 要删除的指令
     */
    void removeInstructionSafe(sysy::Instruction* inst);

    // 安全的指令删除辅助方法
    void removeInstruction(sysy::Instruction* inst);

    // 数组访问优化相关方法
    bool optimizeArrayAccess(sysy::Function* function);
    bool optimizeGEPInstructions(sysy::Function* function);
    bool optimizeLoadInstructions(sysy::Function* function);
    std::string getLoadKey(sysy::LoadInst* load);
    bool optimizeAndReplaceGEPInstructions(sysy::Function* function);
};

} // namespace IRpass
