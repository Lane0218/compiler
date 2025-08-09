#include "passes/CommonSubexpressionElimination.h"
#include "Debug.h"
#include <unordered_map>
#include <vector>
#include <algorithm>
#include <sstream>

namespace IRpass
{

// 判断指令是否可做CSE（包括算术运算、GEP和Load指令）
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
        case Kind::kGetElementPtr:
        case Kind::kLoad:
            return true;
        default:
            return false;
    }
}

// 检查Load指令是否来自全局变量
bool CSE::isGlobalLoad(sysy::Instruction* inst) {
    if (inst->getKind() != sysy::Value::Kind::kLoad) {
        return false;
    }
    
    auto* load = dynamic_cast<sysy::LoadInst*>(inst);
    if (!load || !load->getPointer()) {
        return false;
    }
    
    // 检查指针是否是全局变量
    auto* ptr = load->getPointer();
    return dynamic_cast<sysy::GlobalValue*>(ptr) != nullptr;
}

// 生成表达式唯一key
std::string CSE::getExprKey(sysy::Instruction* inst) {
    using Kind = sysy::Value::Kind;
    std::stringstream ss;

    // 指令类型
    ss << static_cast<int>(inst->getKind()) << "|";

    switch (inst->getKind()) {
        case Kind::kAdd:
        case Kind::kSub:
        case Kind::kMul:
        case Kind::kDiv:
        case Kind::kRem:
        case Kind::kFAdd:
        case Kind::kFSub:
        case Kind::kFMul:
        case Kind::kFDiv: {
            // 二元运算指令
            if (inst->getNumOperands() != 2) return "";
            auto* op0 = inst->getOperand(0);
            auto* op1 = inst->getOperand(1);
            std::vector<std::string> ops = {
                op0->hasName() ? op0->getName() : std::to_string((uintptr_t)op0),
                op1->hasName() ? op1->getName() : std::to_string((uintptr_t)op1)
            };
            // 交换律操作数排序
            if (inst->getKind() == Kind::kAdd || inst->getKind() == Kind::kMul ||
                inst->getKind() == Kind::kFAdd || inst->getKind() == Kind::kFMul) {
                std::sort(ops.begin(), ops.end());
            }
            ss << ops[0] << "|" << ops[1];
            break;
        }
        case Kind::kGetElementPtr: {
            // GEP指令：基址指针 + 所有索引
            auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(inst);
            if (!gep) return "";

            // 基址指针
            auto* basePtr = gep->getArrPointer();
            ss << (basePtr->hasName() ? basePtr->getName() : std::to_string((uintptr_t)basePtr));

            // 所有索引
            auto indices = gep->getIndices();
            for (auto* index : indices) {
                ss << "|";
                if (auto* constant = dynamic_cast<sysy::ConstantValue*>(index)) {
                    ss << "const_" << constant->getInt();
                } else {
                    ss << (index->hasName() ? index->getName() : std::to_string((uintptr_t)index));
                }
            }
            break;
        }
        case Kind::kLoad: {
            // Load指令：只考虑指针操作数
            auto* load = dynamic_cast<sysy::LoadInst*>(inst);
            if (!load || !load->getPointer()) return "";

            auto* ptr = load->getPointer();
            ss << (ptr->hasName() ? ptr->getName() : std::to_string((uintptr_t)ptr));
            break;
        }
        default:
            return "";
    }

    return ss.str();
}

void CSE::reset() {
    exprTable.clear();
}

void CSE::clearLoadCache() {
    // 清除Load指令的缓存（当遇到Store指令时）
    auto it = exprTable.begin();
    while (it != exprTable.end()) {
        if (it->second->getKind() == sysy::Value::Kind::kLoad) {
            it = exprTable.erase(it);
        } else {
            ++it;
        }
    }
}

// 清除全局变量相关的Load缓存
void CSE::clearGlobalLoadCache() {
    auto it = exprTable.begin();
    while (it != exprTable.end()) {
        if (isGlobalLoad(it->second)) {
            it = exprTable.erase(it);
        } else {
            ++it;
        }
    }
}

// 检查指令是否是函数调用
bool CSE::isFunctionCall(sysy::Instruction* inst) {
    return inst->getKind() == sysy::Value::Kind::kCall;
}

bool CSE::runOnTarget(sysy::Function* function) {
    bool changed = false;
    int eliminatedCount = 0;

    for (auto& bb : function->getBasicBlocks()) {
        reset();
        auto& instList = bb->getInstructions();
        std::vector<sysy::Instruction*> toDelete;

        for (auto it = instList.begin(); it != instList.end(); ++it) {
            sysy::Instruction* inst = it->get();

            // 检查Store指令，可能使Load缓存失效
            if (inst->getKind() == sysy::Value::Kind::kStore) {
                // 简单实现：清空Load相关的缓存
                clearLoadCache();
                continue;
            }

            // 检查函数调用，可能修改全局变量，需要清除全局Load缓存
            if (isFunctionCall(inst)) {
                clearGlobalLoadCache();
                continue;
            }

            if (!isCSECandidate(inst)) {
                continue;
            }

            // 对于全局变量的Load指令，需要更谨慎的处理
            if (isGlobalLoad(inst)) {
                // 全局变量的Load指令不进行CSE优化，直接跳过
                continue;
            }

            std::string key = getExprKey(inst);
            if (key.empty()) {
                continue;
            }

            if (exprTable.count(key)) {
                // 找到重复表达式，替换所有使用
                sysy::Instruction* existingInst = exprTable[key];

                inst->replaceAllUsesWith(existingInst);
                toDelete.push_back(inst);
                eliminatedCount++;
                changed = true;
            } else {
                // 第一次遇到这个表达式，记录它
                exprTable[key] = inst;
            }
        }

        // 删除被消除的指令
        for (auto* inst : toDelete) {
            // 1. 清理操作数关系，避免悬空指针
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                inst->setOperand(i, nullptr);
            }

            // 2. 从基本块中删除指令
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == inst) {
                    instList.erase(it);
                    break;
                }
            }
        }
    }

    if (eliminatedCount > 0) {
    }

    return changed;
}

} // namespace IRpass
