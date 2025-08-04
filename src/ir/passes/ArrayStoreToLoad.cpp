#include "ir/passes/ArrayStoreToLoad.h"
#include "utils/Debug.h"
#include <iostream>
#include <vector>
#include <algorithm>

namespace IRpass {

bool ArrayStoreToLoadPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ArrayStoreToLoad] 开始数组Store-to-Load传播优化");

    // 遍历每个基本块
    for (auto& block : function->getBasicBlocks()) {
        if (processBasicBlock(block.get())) {
            changed = true;
        }
    }

    if (changed) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ArrayStoreToLoad] 数组Store-to-Load传播优化完成");
    } else {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ArrayStoreToLoad] 未发现可优化的Store-to-Load模式");
    }

    return changed;
}

bool ArrayStoreToLoadPass::processBasicBlock(sysy::BasicBlock* block) {
    if (!block) return false;

    bool changed = false;
    std::map<std::string, sysy::Value*> storeMap; // GEP地址 -> store的值
    std::vector<sysy::Instruction*> toDelete; // 要删除的指令

    auto& instructions = block->getInstructions();

    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        auto inst = it->get();

        if (auto store = dynamic_cast<sysy::StoreInst*>(inst)) {
            // 处理store指令
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(store->getPointer())) {
                std::string key = getGEPKey(gep);
                if (!key.empty()) {
                    storeMap[key] = store->getValue();
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ArrayStoreToLoad] 记录store: " + key);
                }
            }
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst)) {
            // 处理load指令
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(load->getPointer())) {
                std::string key = getGEPKey(gep);
                if (!key.empty() && storeMap.count(key)) {
                    // 找到对应的store值，进行传播
                    sysy::Value* storeValue = storeMap[key];
                    
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ArrayStoreToLoad] Store-to-Load传播: " + key + " -> " + storeValue->getName());
                    
                    // 替换load的所有使用
                    load->replaceAllUsesWith(storeValue);
                    
                    // 标记load为待删除
                    toDelete.push_back(load);
                    changed = true;
                }
            }
        } else if (mayModifyMemory(inst)) {
            // 如果遇到可能修改内存的指令，清空store映射
            // 这是一个保守的策略，可以根据需要进一步优化
            if (!dynamic_cast<sysy::StoreInst*>(inst) && !dynamic_cast<sysy::LoadInst*>(inst)) {
                storeMap.clear();
            }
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
            // 如果索引不是常量，使用指令名称
            key += "_" + index->getName();
        }
    }

    return key;
}

bool ArrayStoreToLoadPass::isSameMemoryLocation(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2) {
    if (!gep1 || !gep2) return false;
    
    // 简单实现：比较生成的key
    return getGEPKey(gep1) == getGEPKey(gep2);
}

bool ArrayStoreToLoadPass::mayModifyMemory(sysy::Instruction* inst) {
    if (!inst) return false;

    // 保守策略：除了load/store/gep之外的指令都可能修改内存
    return !dynamic_cast<sysy::LoadInst*>(inst) &&
           !dynamic_cast<sysy::StoreInst*>(inst) &&
           !dynamic_cast<sysy::GetElementPtrInst*>(inst) &&
           !dynamic_cast<sysy::BinaryInst*>(inst) &&
           !dynamic_cast<sysy::UnaryInst*>(inst);
}

} // namespace IRpass
