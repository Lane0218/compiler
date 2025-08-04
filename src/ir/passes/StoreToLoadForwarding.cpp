#include "passes/StoreToLoadForwarding.h"
#include "utils/Debug.h"
#include <iostream>

namespace IRpass {

bool StoreToLoadForwarding::runOnTarget(sysy::Function* function) {
    if (!function) return false;
    
    bool changed = false;
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 开始Store-to-Load转发优化: " + function->getName());
    
    // 重置统计信息
    forwardedLoads = 0;
    eliminatedInstructions = 0;
    
    // 处理每个基本块
    for (auto& bb : function->getBasicBlocks()) {
        if (processBasicBlock(bb.get())) {
            changed = true;
        }
    }
    
    // 执行所有替换操作
    if (!toReplace.empty()) {
        performReplacements();
        changed = true;
    }
    
    if (forwardedLoads > 0) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 完成: " + function->getName() + " 转发了 " + std::to_string(forwardedLoads) + " 个load指令");
    }
    
    return changed;
}

bool StoreToLoadForwarding::processBasicBlock(sysy::BasicBlock* bb) {
    if (!bb) return false;
    
    reset();
    bool changed = false;
    
    // 遍历基本块中的所有指令
    for (auto& instPtr : bb->getInstructions()) {
        sysy::Instruction* inst = instPtr.get();
        if (!inst) continue;
        
        // 处理store指令
        if (auto* store = dynamic_cast<sysy::StoreInst*>(inst)) {
            processStoreInstruction(store);
        }
        // 处理load指令
        else if (auto* load = dynamic_cast<sysy::LoadInst*>(inst)) {
            if (processLoadInstruction(load)) {
                changed = true;
            }
        }
        // 其他可能修改内存的指令会使store映射失效
        else if (inst->getKind() == sysy::Value::kCall) {
            // 函数调用可能修改任何内存，清空store映射
            storeMap.clear();
        }
    }
    
    return changed;
}

void StoreToLoadForwarding::processStoreInstruction(sysy::StoreInst* store) {
    if (!store) return;
    
    sysy::Value* storeAddr = store->getPointer();
    sysy::Value* storeValue = store->getValue();
    
    if (storeAddr && storeValue) {
        // 记录这个store指令的地址和值
        storeMap[storeAddr] = storeValue;
        
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 记录store: 地址=" +
                        (storeAddr->hasName() ? storeAddr->getName() : "unnamed") +
                        " 值=" + (storeValue->hasName() ? storeValue->getName() : "unnamed"));
    }
}

bool StoreToLoadForwarding::processLoadInstruction(sysy::LoadInst* load) {
    if (!load) return false;

    sysy::Value* loadAddr = load->getPointer();
    if (!loadAddr) return false;

    // 查找是否有对应的store指令
    auto it = storeMap.find(loadAddr);
    if (it != storeMap.end()) {
        sysy::Value* storeValue = it->second;

        // 安全检查：确保store值不为空且类型兼容
        if (!storeValue) return false;

        // 检查类型兼容性（简单检查）
        if (load->getType() != storeValue->getType()) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 类型不匹配，跳过转发");
            return false;
        }

        // 记录需要替换的指令
        toReplace.push_back({load, storeValue});
        forwardedLoads++;

        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 找到可转发的load: " +
                        (load->hasName() ? load->getName() : "unnamed") + " -> " +
                        (storeValue->hasName() ? storeValue->getName() : "unnamed"));

        return true;
    }

    return false;
}

bool StoreToLoadForwarding::isSameAddress(sysy::Value* addr1, sysy::Value* addr2) {
    if (!addr1 || !addr2) return false;
    
    // 简单的地址比较：直接比较指针
    // 更复杂的别名分析可以在这里实现
    return addr1 == addr2;
}

void StoreToLoadForwarding::performReplacements() {
    for (auto& pair : toReplace) {
        sysy::Instruction* loadInst = pair.first;
        sysy::Value* storeValue = pair.second;
        
        if (loadInst && storeValue) {
            // 替换所有使用load结果的地方
            loadInst->replaceAllUsesWith(storeValue);
            
            // 标记load指令为可删除（实际删除由DCE处理）
            eliminatedInstructions++;
            
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[StoreToLoadForwarding] 执行替换: " +
                            (loadInst->hasName() ? loadInst->getName() : "unnamed") + " -> " +
                            (storeValue->hasName() ? storeValue->getName() : "unnamed"));
        }
    }
    
    toReplace.clear();
}

void StoreToLoadForwarding::reset() {
    storeMap.clear();
    toReplace.clear();
}

void StoreToLoadForwarding::printStatistics() const {
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "Store-to-Load转发统计:");
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "转发的load指令数: " + std::to_string(forwardedLoads));
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "消除的指令数: " + std::to_string(eliminatedInstructions));
}

void StoreToLoadForwarding::resetStatistics() {
    forwardedLoads = 0;
    eliminatedInstructions = 0;
}

} // namespace IRpass
