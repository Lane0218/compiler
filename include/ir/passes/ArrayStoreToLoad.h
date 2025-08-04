#pragma once

#include "IR.h"
#include "IRPassManager.h"
#include <map>
#include <string>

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
     * @brief 在单个基本块内进行Store-to-Load传播
     * @param block 要处理的基本块
     * @return 是否发生了修改
     */
    bool processBasicBlock(sysy::BasicBlock* block);

    /**
     * @brief 生成GEP指令的唯一标识符
     * @param gep GEP指令
     * @return 唯一标识符字符串
     */
    std::string getGEPKey(sysy::GetElementPtrInst* gep);

    /**
     * @brief 检查两个GEP指令是否访问相同的内存位置
     * @param gep1 第一个GEP指令
     * @param gep2 第二个GEP指令
     * @return 是否访问相同位置
     */
    bool isSameMemoryLocation(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2);

    /**
     * @brief 检查指令是否可能修改内存
     * @param inst 要检查的指令
     * @return 是否可能修改内存
     */
    bool mayModifyMemory(sysy::Instruction* inst);
};

} // namespace IRpass
