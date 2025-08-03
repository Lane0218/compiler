#pragma once

#include "IRPassManager.h"
#include "ir/IR.h"
#include <unordered_map>
#include <vector>

namespace IRpass {

/**
 * @brief Store-to-Load转发优化遍
 * 
 * 这个优化遍识别紧跟在store指令后面的load指令，
 * 如果它们访问相同的内存地址，则直接用store的值替换load的结果。
 * 
 * 例如：
 *   store i32 42, i32* %ptr
 *   %val = load i32, i32* %ptr
 * 
 * 优化为：
 *   store i32 42, i32* %ptr
 *   ; %val 被替换为常量 42
 */
class StoreToLoadForwarding : public FunctionPass {
private:
    // 统计信息
    int forwardedLoads = 0;
    int eliminatedInstructions = 0;
    
    // 存储当前基本块中的store指令信息
    // 地址 -> store的值
    std::unordered_map<sysy::Value*, sysy::Value*> storeMap;
    
    // 需要替换的指令对 (load指令, 替换值)
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;

public:
    StoreToLoadForwarding() : FunctionPass("StoreToLoadForwarding") {}
    
    bool runOnTarget(sysy::Function* function) override;
    
    void printStatistics() const override;
    void resetStatistics() override;

private:
    /**
     * @brief 处理单个基本块的Store-to-Load转发
     * @param bb 要处理的基本块
     * @return 是否有修改
     */
    bool processBasicBlock(sysy::BasicBlock* bb);
    
    /**
     * @brief 处理store指令
     * @param store store指令
     */
    void processStoreInstruction(sysy::StoreInst* store);
    
    /**
     * @brief 处理load指令
     * @param load load指令
     * @return 是否找到可以转发的store
     */
    bool processLoadInstruction(sysy::LoadInst* load);
    
    /**
     * @brief 检查两个地址是否相同
     * @param addr1 地址1
     * @param addr2 地址2
     * @return 是否相同
     */
    bool isSameAddress(sysy::Value* addr1, sysy::Value* addr2);
    
    /**
     * @brief 执行所有记录的替换操作
     */
    void performReplacements();
    
    /**
     * @brief 清理状态，为下一个基本块做准备
     */
    void reset();
};

} // namespace IRpass
