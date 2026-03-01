#include "passes/SimplifyInstructions.h"
#include "Debug.h"
#include "IRBuilder.h"

using namespace sysy;

namespace IRpass {

bool ChainedArithmeticOptimization::runOnTarget(BasicBlock* bb) {
    if (!bb) return false;

    changed = false;
    valueChains.clear();
    computedValues.clear();
    toDelete.clear();

    // 第一遍：分析所有加减法指令，构建链并检测相同计算
    for (auto& inst : bb->getInstructions()) {
        if (isAddOrSub(inst.get())) {
            processArithmeticInst(inst.get());
        }
    }

    // 第二遍：应用优化
    applyOptimizations(bb);

    return changed;
}

bool ChainedArithmeticOptimization::isAddOrSub(Instruction* inst) {
    if (!inst || (inst->getKind() != Value::kAdd && inst->getKind() != Value::kSub)) {
        return false;
    }

    // 跳过浮点数运算，避免精度问题
    if (inst->getType()->isFloat()) {
        return false;
    }

    return true;
}

int64_t ChainedArithmeticOptimization::getConstantValue(Value* value) {
    if (!value || value->getKind() != Value::kConstant) {
        return 0;
    }

    auto constant = static_cast<ConstantValue*>(value);
    if (constant->getType()->isI32()) {
        return constant->getInt();
    }

    // 不处理浮点数常量，避免精度问题
    if (constant->getType()->isFloat()) {
        return 0;  // 返回0表示无法处理
    }

    return 0;
}

bool ChainedArithmeticOptimization::isConstant(Value* value) {
    return value && value->getKind() == Value::kConstant;
}

void ChainedArithmeticOptimization::processArithmeticInst(Instruction* inst) {
    auto binaryInst = static_cast<BinaryInst*>(inst);
    Value* lhs = binaryInst->getLhs();
    Value* rhs = binaryInst->getRhs();

    // 检查是否是 value + constant 或 value - constant 的形式
    Value* baseValue = nullptr;
    int64_t offset = 0;
    bool isValidPattern = false;

    if (isConstant(rhs)) {
        // lhs op constant
        baseValue = lhs;
        offset = getConstantValue(rhs);
        if (inst->getKind() == Value::kSub) {
            offset = -offset;
        }
        isValidPattern = true;
    } else if (inst->getKind() == Value::kAdd && isConstant(lhs)) {
        // constant + rhs (加法交换律)
        baseValue = rhs;
        offset = getConstantValue(lhs);
        isValidPattern = true;
    }

    if (!isValidPattern) return;

    // 确定真正的基础值和累积偏移量
    Value* realBaseValue = baseValue;
    int64_t totalOffset = offset;

    // 检查baseValue是否已经在链中
    auto it = valueChains.find(baseValue);
    if (it != valueChains.end()) {
        // 扩展现有链：使用真正的基础值和累积偏移量
        ArithmeticChain& existingChain = it->second;
        realBaseValue = existingChain.baseValue;
        totalOffset = existingChain.offset + offset;
    }

    // 检查是否已经有相同的计算 (baseValue + offset)
    BaseOffsetPair pair(realBaseValue, totalOffset);
    auto computedIt = computedValues.find(pair);
    if (computedIt != computedValues.end()) {
        // 找到了相同的计算，直接替换
        replaceAllUsesWith(inst, computedIt->second);
        toDelete.insert(inst);
        changed = true;
        return;
    }

    // 记录这个新的计算
    computedValues[pair] = inst;

    // 创建新的链条目
    valueChains[inst] = ArithmeticChain(realBaseValue, totalOffset, inst);
}

void ChainedArithmeticOptimization::applyOptimizations(BasicBlock* bb) {
    IRBuilder builder;

    for (auto& [value, chain] : valueChains) {
        // 只处理作为指令结果的值
        if (value->getKind() < Value::kFirstInst || value->getKind() > Value::kLastInst) {
            continue;
        }

        auto inst = static_cast<Instruction*>(value);

        // 情况1：偏移量为0，直接用基础值替换（删除无用的 +0 或 -0）
        if (chain.offset == 0) {
            replaceAllUsesWith(inst, chain.baseValue);
            toDelete.insert(inst);
            changed = true;
            continue;
        }

        // 情况2：基础值就是当前指令本身，跳过（避免自引用）
        if (chain.baseValue == inst) {
            continue;
        }

        // 情况3：创建优化后的指令
        // 在当前指令之前插入新指令
        auto instIter = std::find_if(bb->begin(), bb->end(),
            [inst](const std::unique_ptr<Instruction>& ptr) {
                return ptr.get() == inst;
            });

        if (instIter != bb->end()) {
            builder.setInsertPoint(bb);
            builder.setPosition(instIter);

            // 创建新的常量
            auto offsetConstant = ConstantValue::get(static_cast<int>(chain.offset));

            // 创建新的优化指令
            Value* newInst = nullptr;
            if (chain.offset > 0) {
                newInst = builder.createAddInst(chain.baseValue, offsetConstant, inst->getName() + "_opt");
            } else {
                auto absOffsetConstant = ConstantValue::get(static_cast<int>(-chain.offset));
                newInst = builder.createSubInst(chain.baseValue, absOffsetConstant, inst->getName() + "_opt");
            }

            // 替换所有使用
            replaceAllUsesWith(inst, newInst);
            toDelete.insert(inst);
            changed = true;
        }
    }

    // 删除标记的指令
    for (auto inst : toDelete) {
        bb->removeInstructionSafe(inst);
    }
}

void ChainedArithmeticOptimization::replaceAllUsesWith(Value* oldValue, Value* newValue) {
    // 使用Value自带的replaceAllUsesWith方法
    oldValue->replaceAllUsesWith(newValue);
}

} // namespace IRpass
