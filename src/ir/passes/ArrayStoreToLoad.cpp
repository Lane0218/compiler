#include "passes/ArrayStoreToLoad.h"
#include "Debug.h"
#include <iostream>
#include <vector>
#include <algorithm>
#include <sstream>

namespace IRpass {

bool ArrayStoreToLoadPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;

    // 启用修复后的GEP去重优化
    if (eliminateDuplicateGEPs(function)) {
        changed = true;
    }

    // 执行store到load的传播优化
    for (auto& block : function->getBasicBlocks()) {
        if (processBasicBlock(block.get())) {
            changed = true;
        }
    }

    return changed;
}



bool ArrayStoreToLoadPass::processBasicBlock(sysy::BasicBlock* block) {
    if (!block) return false;

    bool changed = false;
    // 为每个地址维护最新的store值
    std::map<std::string, sysy::Value*> latestStoreValue;
    std::vector<sysy::Instruction*> toDelete; // 要删除的指令

    auto& instructions = block->getInstructions();

    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        auto inst = it->get();

        if (auto store = dynamic_cast<sysy::StoreInst*>(inst)) {
            // 处理store指令：更新该地址的最新值
            std::string key = getPointerKey(store->getPointer());
            if (!key.empty()) {
                // 记录这个地址的最新store值
                latestStoreValue[key] = store->getValue();
            }
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst)) {
            // 处理load指令：如果有对应地址的最新store值，则替换
            std::string key = getPointerKey(load->getPointer());
            if (!key.empty() && latestStoreValue.count(key)) {
                // 用该地址的最新store值替换load
                sysy::Value* latestValue = latestStoreValue[key];

                // 替换load的所有使用
                load->replaceAllUsesWith(latestValue);

                // 标记load为待删除
                toDelete.push_back(load);
                changed = true;
            }
        } else if (mayModifyMemory(inst)) {
            // 如果遇到可能修改内存的指令（如函数调用），清空所有映射
            // 这是保守策略，确保正确性
            latestStoreValue.clear();
        }
    }

    // 暂时禁用指令删除，让后续的DCE优化遍来处理死代码
    // TODO: 修复指令删除的内存管理问题
    /*
    for (auto inst : toDelete) {
        // 注意：replaceAllUsesWith已经处理了use关系，这里只需要从基本块中删除
        auto it = std::find_if(instructions.begin(), instructions.end(),
            [inst](const std::unique_ptr<sysy::Instruction>& ptr) {
                return ptr.get() == inst;
            });
        if (it != instructions.end()) {
            instructions.erase(it);
        }
    }
    */

    return changed;
}

std::string ArrayStoreToLoadPass::getPointerKey(sysy::Value* pointer) {
    if (!pointer) return "";

    // 如果是GEP指令，使用语义key
    if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(pointer)) {
        return getSemanticGEPKey(gep);
    }

    // 否则使用指针的名称
    return pointer->getName();
}

std::string ArrayStoreToLoadPass::getGEPKey(sysy::GetElementPtrInst* gep) {
    if (!gep) return "";

    std::string key = gep->getArrPointer()->getName();

    // 添加所有索引
    for (size_t i = 0; i < gep->getNumIndices(); ++i) {
        auto index = gep->getIndex(i);
        if (index->isConstant()) {
            auto constVal = sysy::dyncast<sysy::ConstantValue>(index);
            key += "_" + std::to_string(constVal->getInt());
        } else {
            // 对于非常量索引，我们需要检查是否是相同的值
            // 如果两个GEP使用相同的索引值（即使是不同的指令），应该被认为是相同地址

            // 尝试获取索引的"语义值"而不是指令地址
            // 这里我们使用一个更保守的方法：只有当索引指令完全相同时才认为是同一地址
            if (auto binOp = dynamic_cast<sysy::BinaryInst*>(index)) {
                // 对于二元运算，检查操作符和操作数
                key += "_bin_" + std::to_string(static_cast<int>(binOp->getKind()));
                key += "_" + binOp->getLhs()->getName();
                key += "_" + binOp->getRhs()->getName();
            } else {
                // 对于其他类型的指令，使用指令名称
                // 如果名称相同，认为是相同的值
                key += "_" + index->getName();
            }
        }
    }

    return key;
}

std::string ArrayStoreToLoadPass::getSemanticGEPKey(sysy::GetElementPtrInst* gep) {
    if (!gep) return "";

    // 检查是否所有索引都是常量
    for (size_t i = 0; i < gep->getNumIndices(); ++i) {
        if (!gep->getIndex(i)->isConstant()) {
            // 如果有任何非常量索引，返回空字符串，禁用Store-to-Load传播
            // 这是保守策略，避免错误的优化
            return "";
        }
    }

    std::string key = gep->getArrPointer()->getName();

    // 只处理所有索引都是常量的情况
    for (size_t i = 0; i < gep->getNumIndices(); ++i) {
        auto index = gep->getIndex(i);
        auto constVal = sysy::dyncast<sysy::ConstantValue>(index);
        key += "_" + std::to_string(constVal->getInt());
    }

    return key;
}

bool ArrayStoreToLoadPass::isSameMemoryLocation(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2) {
    if (!gep1 || !gep2) return false;

    // 使用更精确的等价性检查
    return areGEPsEquivalent(gep1, gep2);
}

bool ArrayStoreToLoadPass::areGEPsEquivalent(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2) {
    if (!gep1 || !gep2) return false;

    // 1. 检查基础指针是否相同
    if (gep1->getArrPointer() != gep2->getArrPointer()) {
        return false;
    }

    // 2. 检查索引数量是否相同
    if (gep1->getNumIndices() != gep2->getNumIndices()) {
        return false;
    }

    // 3. 逐个比较索引
    for (size_t i = 0; i < gep1->getNumIndices(); ++i) {
        sysy::Value* index1 = gep1->getIndex(i);
        sysy::Value* index2 = gep2->getIndex(i);

        // 如果两个索引是同一个Value对象，则相同
        if (index1 == index2) {
            continue;
        }

        // 如果都是常量，比较常量值
        if (index1->isConstant() && index2->isConstant()) {
            auto const1 = sysy::dyncast<sysy::ConstantValue>(index1);
            auto const2 = sysy::dyncast<sysy::ConstantValue>(index2);
            if (const1->getInt() != const2->getInt()) {
                return false;
            }
            continue;
        }

        // 如果一个是常量一个不是，则不相同
        if (index1->isConstant() != index2->isConstant()) {
            return false;
        }

        // 如果都不是常量，检查是否是相同的指令结果
        if (!areValuesEquivalent(index1, index2)) {
            return false;
        }
    }

    return true;
}

bool ArrayStoreToLoadPass::areValuesEquivalent(sysy::Value* val1, sysy::Value* val2) {
    if (!val1 || !val2) return false;

    // 如果是同一个对象，直接返回true
    if (val1 == val2) return true;

    // 如果都是常量，比较常量值
    if (val1->isConstant() && val2->isConstant()) {
        auto const1 = sysy::dyncast<sysy::ConstantValue>(val1);
        auto const2 = sysy::dyncast<sysy::ConstantValue>(val2);
        return const1->getInt() == const2->getInt();
    }

    // 对于其他情况，采用极度保守的策略：只有当它们是同一个对象时才认为等价
    // 这避免了复杂的指令等价性判断可能带来的错误
    return false;
}



bool ArrayStoreToLoadPass::eliminateDuplicateGEPs(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;
    int gepEliminatedCount = 0;

    for (auto& block : function->getBasicBlocks()) {
        std::vector<sysy::GetElementPtrInst*> geps;
        std::vector<sysy::Instruction*> toDelete;

        // 收集所有GEP指令
        for (auto& inst : block->getInstructions()) {
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(inst.get())) {
                geps.push_back(gep);
            }
        }

        // 比较每对GEP指令
        for (size_t i = 0; i < geps.size(); ++i) {
            if (std::find(toDelete.begin(), toDelete.end(), geps[i]) != toDelete.end()) {
                continue; // 已经标记为删除
            }

            for (size_t j = i + 1; j < geps.size(); ++j) {
                if (std::find(toDelete.begin(), toDelete.end(), geps[j]) != toDelete.end()) {
                    continue; // 已经标记为删除
                }

                if (areGEPsEquivalent(geps[i], geps[j])) {
                    // 用第一个GEP替换第二个
                    geps[j]->replaceAllUsesWith(geps[i]);
                    toDelete.push_back(geps[j]);
                    gepEliminatedCount++;
                    changed = true;
                }
            }
        }

        // 删除重复的GEP指令
        for (auto inst : toDelete) {
            removeInstructionSafe(inst);
        }
    }

    // 可以在这里添加统计信息
    if (gepEliminatedCount > 0) {
        // std::cout << "Eliminated " << gepEliminatedCount << " duplicate GEP instructions" << std::endl;
    }

    return changed;
}

void ArrayStoreToLoadPass::removeInstructionSafe(sysy::Instruction* inst) {
    if (!inst) return;

    // 获取父基本块
    auto* parent = inst->getParent();
    if (!parent) return;

    // 使用BasicBlock的安全删除方法
    parent->removeInstructionSafe(inst);
}

bool ArrayStoreToLoadPass::mayModifyMemory(sysy::Instruction* inst) {
    if (!inst) return false;

    // 保守策略：除了load/store/gep/binary/unary之外的指令都可能修改内存
    // 特别注意：函数调用指令(CallInst)肯定会修改内存状态
    if (dynamic_cast<sysy::CallInst*>(inst)) {
        return true;  // 函数调用可能修改任何内存
    }

    return !dynamic_cast<sysy::LoadInst*>(inst) &&
           !dynamic_cast<sysy::StoreInst*>(inst) &&
           !dynamic_cast<sysy::GetElementPtrInst*>(inst) &&
           !dynamic_cast<sysy::BinaryInst*>(inst) &&
           !dynamic_cast<sysy::UnaryInst*>(inst);
}

} // namespace IRpass
