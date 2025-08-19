#include "passes/CommonSubexpressionElimination.h"
#include "Debug.h"
#include <iostream>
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
        // Bitwise operations
        case Kind::kAnd:
        case Kind::kOr:
        case Kind::kXor:
        case Kind::kShl:
        case Kind::kAShr:
        case Kind::kLShr:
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
        // Bitwise operations
        case Kind::kAnd:
        case Kind::kOr:
        case Kind::kXor:
        case Kind::kShl:
        case Kind::kAShr:
        case Kind::kLShr:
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
                inst->getKind() == Kind::kFAdd || inst->getKind() == Kind::kFMul ||
                inst->getKind() == Kind::kAnd || inst->getKind() == Kind::kOr ||
                inst->getKind() == Kind::kXor) {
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
    std::cout << "[CSE] 开始公共子表达式消除: " << function->getName() << std::endl;

    bool changed = false;
    int eliminatedCount = 0;

    // 先尝试跨基本块的CSE（在支配关系内）
    changed |= performGlobalCSE(function, eliminatedCount);

    // 然后进行局部CSE
    for (auto& bb : function->getBasicBlocks()) {
        reset();
        lastStoreInst = nullptr; // 重置Store跟踪
        auto& instList = bb->getInstructions();
        std::vector<sysy::Instruction*> toDelete;

        for (auto it = instList.begin(); it != instList.end(); ++it) {
            sysy::Instruction* inst = it->get();

            // 检查Store指令，可能使Load缓存失效
            if (inst->getKind() == sysy::Value::Kind::kStore) {
                // 智能分析：只清空可能被影响的Load缓存
                clearAliasedLoads(inst);
                lastStoreInst = inst; // 记录最近的Store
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

            // 对于全局变量的Load指令，进行更智能的处理
            if (isGlobalLoad(inst)) {
                // 检查是否是只读全局变量或常量
                if (isReadOnlyGlobalLoad(inst)) {
                    // 只读全局变量可以安全地进行CSE
                    // 继续处理
                } else {
                    // 可变全局变量需要检查是否有Store干扰
                    if (hasRecentStore()) {
                        continue; // 跳过CSE
                    }
                    // 否则可以进行CSE
                }
            }

            std::string key = getExprKey(inst);
            if (key.empty()) {
                continue;
            }

            if (exprTable.count(key)) {
                // 找到重复表达式，替换所有使用
                sysy::Instruction* existingInst = exprTable[key];
                std::cout << "[CSE] ✅ 消除重复表达式: " << key << std::endl;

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
        std::cout << "[CSE] 总共消除了 " << eliminatedCount << " 个重复表达式" << std::endl;
    } else {
        std::cout << "[CSE] 未发现可消除的重复表达式" << std::endl;
    }

    return changed;
}

// 检查是否是只读全局变量的Load
bool CSE::isReadOnlyGlobalLoad(sysy::Instruction* inst) {
    if (!isGlobalLoad(inst)) return false;

    auto* load = dynamic_cast<sysy::LoadInst*>(inst);
    auto* ptr = load->getPointer();

    // 检查是否是常量全局变量
    if (auto* global = dynamic_cast<sysy::GlobalValue*>(ptr)) {
        // 简化实现：检查变量名是否暗示为常量
        const std::string& name = global->getName();
        if (name.find("const") != std::string::npos ||
            name.find("CONST") != std::string::npos ||
            name.find("MAX") != std::string::npos ||
            name.find("N") == 0) { // 像 N = 1024 这样的常量
            return true;
        }
    }

    return false;
}

// 检查是否有最近的Store指令
bool CSE::hasRecentStore() {
    return lastStoreInst != nullptr;
}

// 智能清除可能被Store影响的Load缓存
void CSE::clearAliasedLoads(sysy::Instruction* storeInst) {
    auto* store = dynamic_cast<sysy::StoreInst*>(storeInst);
    if (!store) {
        // 如果不是Store指令，保守地清空所有Load
        clearLoadCache();
        return;
    }

    auto* storePtr = store->getPointer();

    auto it = exprTable.begin();
    while (it != exprTable.end()) {
        if (it->second->getKind() == sysy::Value::Kind::kLoad) {
            auto* load = dynamic_cast<sysy::LoadInst*>(it->second);
            if (load && mayAlias(load->getPointer(), storePtr)) {
                it = exprTable.erase(it);
            } else {
                ++it;
            }
        } else {
            ++it;
        }
    }
}

// 简化的别名分析
bool CSE::mayAlias(sysy::Value* ptr1, sysy::Value* ptr2) {
    if (ptr1 == ptr2) return true;

    // 不同的全局变量不会别名
    auto* global1 = dynamic_cast<sysy::GlobalValue*>(ptr1);
    auto* global2 = dynamic_cast<sysy::GlobalValue*>(ptr2);
    if (global1 && global2 && global1 != global2) {
        return false;
    }

    // 保守假设：其他情况可能别名
    return true;
}

// 跨基本块的CSE优化
bool CSE::performGlobalCSE(sysy::Function* function, int& eliminatedCount) {
    bool changed = false;
    std::unordered_map<std::string, sysy::Instruction*> globalExprTable;

    // 将基本块转换为vector以便索引访问
    std::vector<sysy::BasicBlock*> basicBlocks;
    for (auto& bb : function->getBasicBlocks()) {
        basicBlocks.push_back(bb.get());
    }

    if (basicBlocks.empty()) return false;

    // 第一遍：收集第一个基本块中的表达式
    sysy::BasicBlock* firstBB = basicBlocks[0];
    for (auto& instPtr : firstBB->getInstructions()) {
        auto* inst = instPtr.get();
        if (!isCSECandidate(inst)) continue;

        std::string key = getExprKey(inst);
        if (!key.empty()) {
            globalExprTable[key] = inst;
        }
    }

    // 第二遍：在其他基本块中查找重复表达式
    for (size_t i = 1; i < basicBlocks.size(); ++i) {
        sysy::BasicBlock* bb = basicBlocks[i];
        std::vector<sysy::Instruction*> toDelete;

        for (auto& instPtr : bb->getInstructions()) {
            auto* inst = instPtr.get();
            if (!isCSECandidate(inst)) continue;

            std::string key = getExprKey(inst);
            if (key.empty()) continue;

            if (globalExprTable.count(key)) {
                // 找到跨基本块的重复表达式
                sysy::Instruction* existingInst = globalExprTable[key];

                // 简单的支配性检查：只有当现有指令在第一个基本块时才替换
                if (existingInst->getParent() == firstBB) {
                    // 额外安全检查：确保没有副作用操作在两个指令之间
                    if (hasSideEffectsBetweenBlocks(existingInst, inst)) {
                        std::cout << "[CSE] ⚠️  跨基本块CSE被阻止：存在副作用操作" << std::endl;
                    } else {
                        std::cout << "[CSE] ✅ 跨基本块消除重复表达式: " << key << std::endl;
                        inst->replaceAllUsesWith(existingInst);
                        toDelete.push_back(inst);
                        eliminatedCount++;
                        changed = true;
                    }
                }
            }
        }

        // 删除被替换的指令
        for (auto* inst : toDelete) {
            bb->removeInstructionSafe(inst);
        }
    }

    return changed;
}

// 检查两个指令之间是否有副作用操作
bool CSE::hasSideEffectsBetweenBlocks(sysy::Instruction* first, sysy::Instruction* second) {
    if (!first || !second) return true;

    auto* firstBB = first->getParent();
    auto* secondBB = second->getParent();

    if (!firstBB || !secondBB) return true;

    // 如果在同一个基本块中，检查指令之间是否有副作用
    if (firstBB == secondBB) {
        bool foundFirst = false;
        for (auto& instPtr : firstBB->getInstructions()) {
            auto* inst = instPtr.get();

            if (inst == first) {
                foundFirst = true;
                continue;
            }

            if (inst == second) {
                break;
            }

            if (foundFirst && hasSideEffects(inst)) {
                return true;
            }
        }
        return false;
    }

    // 跨基本块的情况：保守地假设有副作用
    // 这里可以进行更复杂的分析，但为了安全起见，我们保守处理
    return true;
}

// 检查指令是否有副作用
bool CSE::hasSideEffects(sysy::Instruction* inst) {
    if (!inst) return false;

    switch (inst->getKind()) {
        case sysy::Value::kStore:
        case sysy::Value::kCall:
            return true;
        default:
            return false;
    }
}

} // namespace IRpass
