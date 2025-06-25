#include "ir/passes/CommonSubexpressionElimination.h"
#include "utils/Debug.h"
#include <unordered_map>
#include <vector>
#include <algorithm>

namespace IRpass
{

// TODO: 实现公共子表达式消除Pass
// 暂时为空实现，避免链接错误

// 判断指令是否可做CSE（这里只处理无副作用的二元运算）
bool CSE::isCSECandidate(sysy::Instruction* inst) {
    using Kind = sysy::Value::Kind;
    switch (inst->getKind()) {
        case Kind::kAdd:
        case Kind::kSub:
        case Kind::kMul:
        case Kind::kDiv:
        case Kind::kRem:
        case Kind::kFAdd:
        case Kind::kFSub:
        case Kind::kFMul:
        case Kind::kFDiv:
            return true;
        default:
            return false;
    }
}

// 生成表达式唯一key（加法/乘法等交换律操作数排序）
std::string CSE::getExprKey(sysy::Instruction* inst) {
    if (inst->getNumOperands() != 2) return "";
    auto* op0 = inst->getOperand(0);
    auto* op1 = inst->getOperand(1);
    std::string kindStr = std::to_string(static_cast<int>(inst->getKind()));
    std::vector<std::string> ops = {op0->hasName() ? op0->getName() : std::to_string((uintptr_t)op0),
                                    op1->hasName() ? op1->getName() : std::to_string((uintptr_t)op1)};
    // 交换律操作数排序
    using Kind = sysy::Value::Kind;
    if (inst->getKind() == Kind::kAdd || inst->getKind() == Kind::kMul ||
        inst->getKind() == Kind::kFAdd || inst->getKind() == Kind::kFMul) {
        std::sort(ops.begin(), ops.end());
    }
    return kindStr + "|" + ops[0] + "|" + ops[1];
}

void CSE::reset() {
    exprTable.clear();
}

bool CSE::runOnTarget(sysy::Function* function) {
    bool changed = false;
    std::cout << "[CSE] 运行公共子表达式消除: " << function->getName() << std::endl;
    for (auto& bb : function->getBasicBlocks()) {
        reset();
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ) {
            sysy::Instruction* inst = it->get();
            if (!isCSECandidate(inst)) {
                ++it;
                continue;
            }
            std::string key = getExprKey(inst);
            if (key.empty()) {
                ++it;
                continue;
            }
            if (exprTable.count(key)) {
                // 替换所有use
                std::cout << "[CSE] 替换公共子表达式: " << inst->getName() << " -> " << exprTable[key]->getName() << std::endl;
                inst->replaceAllUsesWith(exprTable[key]);
                it = instList.erase(it);
                changed = true;
            } else {
                exprTable[key] = inst;
                ++it;
            }
        }
    }
    return changed;
}

} // namespace IRpass
