#pragma once

#include "IRPassManager.h"
#include "IR.h"
#include <unordered_map>
#include <unordered_set>

namespace IRpass {

// 连锁加减法优化遍
class ChainedArithmeticOptimization : public BasicBlockPass {
private:
    bool changed;

    // 跟踪值的加减链
    struct ArithmeticChain {
        sysy::Value* baseValue;  // 基础值
        int64_t offset;          // 累积偏移量
        sysy::Instruction* lastInst; // 链中最后一条指令

        ArithmeticChain(sysy::Value* base = nullptr, int64_t off = 0, sysy::Instruction* inst = nullptr)
            : baseValue(base), offset(off), lastInst(inst) {}
    };

    // 用于检测相同计算的结构
    struct BaseOffsetPair {
        sysy::Value* baseValue;
        int64_t offset;

        BaseOffsetPair(sysy::Value* base, int64_t off) : baseValue(base), offset(off) {}

        bool operator==(const BaseOffsetPair& other) const {
            return baseValue == other.baseValue && offset == other.offset;
        }
    };

    // 自定义哈希函数
    struct BaseOffsetPairHash {
        std::size_t operator()(const BaseOffsetPair& pair) const {
            return std::hash<sysy::Value*>()(pair.baseValue) ^
                   (std::hash<int64_t>()(pair.offset) << 1);
        }
    };

    std::unordered_map<sysy::Value*, ArithmeticChain> valueChains;
    std::unordered_map<BaseOffsetPair, sysy::Value*, BaseOffsetPairHash> computedValues;
    std::unordered_set<sysy::Instruction*> toDelete;

public:
    ChainedArithmeticOptimization() : BasicBlockPass("ChainedArithmeticOptimization") {}

    bool runOnTarget(sysy::BasicBlock* bb) override;

private:
    // 检查是否是加法或减法指令
    bool isAddOrSub(sysy::Instruction* inst);

    // 获取常量值
    int64_t getConstantValue(sysy::Value* value);

    // 检查是否是常量
    bool isConstant(sysy::Value* value);

    // 处理加减法指令
    void processArithmeticInst(sysy::Instruction* inst);

    // 应用优化
    void applyOptimizations(sysy::BasicBlock* bb);

    // 替换所有使用
    void replaceAllUsesWith(sysy::Value* oldValue, sysy::Value* newValue);
};

} // namespace IRpass