#include "passes/GlobalLoadStoreOptimization.h"
#include "Debug.h"
#include <iostream>
#include <vector>
#include <algorithm>
#include <sstream>

namespace IRpass {

bool GlobalLoadStoreOptimizationPass::runOnTarget(sysy::Function* function) {
    if (!function) return false;

    //std::cout << "GlobalLoadStoreOptimization: Processing function " << function->getName() << std::endl;

    bool changed = false;
    redundantLoadsEliminated = 0;
    storeToLoadForwarded = 0;

    // 对每个基本块进行优化
    for (auto& block : function->getBasicBlocks()) {
        if (processBasicBlock(block.get())) {
            changed = true;
        }
    }

    // 输出统计信息（可选）
    if (changed) {
        // std::cout << "GlobalLoadStoreOptimization: eliminated " << redundantLoadsEliminated 
        //           << " redundant loads, forwarded " << storeToLoadForwarded << " store-to-loads" << std::endl;
    }

    return changed;
}

bool GlobalLoadStoreOptimizationPass::processBasicBlock(sysy::BasicBlock* block) {
    if (!block) return false;

    bool changed = false;

    // 维护全局变量的最新值映射
    // key: 全局变量标识符, value: 最新的值（可能是store的值或load的结果）
    std::map<std::string, sysy::Value*> latestGlobalValue;

    // 维护全局变量的最新load指令映射，用于消除重复load
    std::map<std::string, sysy::LoadInst*> latestGlobalLoad;

    std::vector<sysy::Instruction*> toDelete; // 要删除的指令

    auto& instructions = block->getInstructions();

    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        auto inst = it->get();

        if (auto store = dynamic_cast<sysy::StoreInst*>(inst)) {
            // 处理store指令：更新全局变量的最新值
            sysy::Value* pointer = store->getPointer();
            if (isGlobalVariable(pointer)) {
                std::string key = getGlobalVarKey(pointer);
                if (!key.empty()) {
                    // 记录这个全局变量的最新store值
                    latestGlobalValue[key] = store->getValue();
                    // 清除对应的load缓存，因为有新的store
                    latestGlobalLoad.erase(key);
                    // 调试信息
                    std::cout << "GlobalLoadStore: Store to global " << key << std::endl;
                }
            }
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst)) {
            // 处理load指令
            sysy::Value* pointer = load->getPointer();
            if (isGlobalVariable(pointer)) {
                std::string key = getGlobalVarKey(pointer);
                if (!key.empty()) {
                    // 调试信息
                    std::cout << "GlobalLoadStore: Load from global " << key << std::endl;

                    // 检查是否有对应的最新store值（store-to-load forwarding）
                    if (latestGlobalValue.count(key)) {
                        sysy::Value* latestValue = latestGlobalValue[key];
                        // 用store的值替换load
                        std::cout << "GlobalLoadStore: Before replace, load " << load->getName()
                                  << " has " << load->getUses().size() << " uses" << std::endl;
                        load->replaceAllUsesWith(latestValue);
                        std::cout << "GlobalLoadStore: After replace, load " << load->getName()
                                  << " has " << load->getUses().size() << " uses" << std::endl;

                        // 标记为删除，稍后处理
                        toDelete.push_back(load);

                        storeToLoadForwarded++;
                        changed = true;
                        std::cout << "GlobalLoadStore: Store-to-load forwarding for " << key << std::endl;
                    }
                    // 检查是否有重复的load（load-to-load forwarding）
                    else if (latestGlobalLoad.count(key)) {
                        sysy::LoadInst* prevLoad = latestGlobalLoad[key];
                        // 用之前的load结果替换当前load
                        std::cout << "GlobalLoadStore: Before replace, load " << load->getName()
                                  << " has " << load->getUses().size() << " uses" << std::endl;
                        load->replaceAllUsesWith(prevLoad);
                        std::cout << "GlobalLoadStore: After replace, load " << load->getName()
                                  << " has " << load->getUses().size() << " uses" << std::endl;

                        // 标记为删除，稍后处理
                        toDelete.push_back(load);

                        redundantLoadsEliminated++;
                        changed = true;
                        std::cout << "GlobalLoadStore: Load-to-load forwarding for " << key << std::endl;
                        // 注意：不要更新latestGlobalLoad[key]，因为prevLoad仍然是最新的
                    } else {
                        // 记录这个load，供后续重复load使用
                        latestGlobalLoad[key] = load;
                    }
                }
            } else {
                // 调试信息：检查为什么不是全局变量
                std::cout << "GlobalLoadStore: Load pointer is not global: " << pointer->getName() << std::endl;
            }
        } else if (mayModifyGlobalMemory(inst)) {
            // 如果遇到可能修改全局内存的指令（如函数调用），清空所有映射
            // 这是保守策略，确保正确性
            latestGlobalValue.clear();
            latestGlobalLoad.clear();
        }
    }

    // 安全地删除标记的指令
    // 使用reverse iterator确保删除顺序正确
    for (auto it = toDelete.rbegin(); it != toDelete.rend(); ++it) {
        auto* inst = *it;
        // 确保指令没有用户后再删除
        if (inst->getUses().empty()) {
            removeInstructionSafe(inst);
            std::cout << "GlobalLoadStore: Safely removed instruction " << inst->getName() << std::endl;
        } else {
            std::cout << "GlobalLoadStore: Warning: instruction " << inst->getName()
                      << " still has " << inst->getUses().size() << " uses, not deleting" << std::endl;
        }
    }
    std::cout << "GlobalLoadStore: Processed " << toDelete.size() << " instructions for deletion" << std::endl;

    return changed;
}

std::string GlobalLoadStoreOptimizationPass::getGlobalVarKey(sysy::Value* globalVar) {
    if (!globalVar) return "";
    
    // 对于全局变量，直接使用其名称作为key
    // 因为全局变量在整个程序中是唯一的
    return globalVar->getName();
}

bool GlobalLoadStoreOptimizationPass::isGlobalVariable(sysy::Value* pointer) {
    if (!pointer) return false;
    
    // 检查是否为GlobalValue类型
    return dynamic_cast<sysy::GlobalValue*>(pointer) != nullptr;
}

bool GlobalLoadStoreOptimizationPass::isSameGlobalVariable(sysy::Value* ptr1, sysy::Value* ptr2) {
    if (!ptr1 || !ptr2) return false;
    
    // 对于全局变量，直接比较指针是否相同
    return ptr1 == ptr2;
}

bool GlobalLoadStoreOptimizationPass::mayModifyGlobalMemory(sysy::Instruction* inst) {
    if (!inst) return false;

    // 保守策略：函数调用可能修改任何全局变量
    if (dynamic_cast<sysy::CallInst*>(inst)) {
        return true;
    }

    // 其他可能修改内存的指令类型可以在这里添加
    // 例如：内联汇编、特殊的内存操作指令等

    return false;
}

void GlobalLoadStoreOptimizationPass::removeInstructionSafe(sysy::Instruction* inst) {
    if (!inst) return;

    // 获取父基本块
    auto* parent = inst->getParent();
    if (!parent) return;

    // 使用BasicBlock的安全删除方法
    parent->removeInstructionSafe(inst);
}

} // namespace IRpass
