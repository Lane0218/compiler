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

    // 第一步：对每个基本块内执行重复的GEP指令消除
    if (optimizeGEPInstructions(function)) {
        changed = true;
    }

    // 第二步：对每个基本块执行store到load的传播优化
    for (auto& block : function->getBasicBlocks()) {
        if (processBasicBlock(block.get())) {
            changed = true;
        }
    }

    // 第三步：执行额外的数组访问优化
    if (optimizeArrayAccess(function)) {
        changed = true;
    }

    if (changed) {
        // 可以在这里添加调试信息
    } else {
        // 可以在这里添加调试信息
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
                }
            }
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst)) {
            // 处理load指令
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(load->getPointer())) {
                std::string key = getGEPKey(gep);
                if (!key.empty() && storeMap.count(key)) {
                    // 找到对应的store值，进行传播
                    sysy::Value* storeValue = storeMap[key];
                    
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

void ArrayStoreToLoadPass::removeInstruction(sysy::Instruction* inst) {
    if (!inst) return;

    // 在删除指令之前，必须先清理use-def关系
    // 1. 清理这个指令对其操作数的使用关系
    inst->clearAllOperands();

    // 2. 如果这个指令还有用户，说明有问题（应该在删除前先替换所有使用）
    if (!inst->getUses().empty()) {
        // 这是一个错误情况，但为了安全起见，我们强制清理
        inst->replaceAllUsesWith(nullptr);
    }

    // 3. 从基本块中删除指令
    auto* parent = inst->getParent();
    if (parent) {
        auto& instructions = parent->getInstructions();
        auto it = std::find_if(instructions.begin(), instructions.end(),
            [inst](const std::unique_ptr<sysy::Instruction>& ptr) {
                return ptr.get() == inst;
            });
        if (it != instructions.end()) {
            instructions.erase(it);
        }
    }
}

bool ArrayStoreToLoadPass::optimizeArrayAccess(sysy::Function* function) {
    if (!function) {
        return false;
    }

    bool changed = false;

    // 1. 优化 GEP 指令
    if (optimizeGEPInstructions(function)) {
        changed = true;
    }

    // 2. 优化 Load 指令
    if (optimizeLoadInstructions(function)) {
        changed = true;
    }

    return changed;
}

bool ArrayStoreToLoadPass::optimizeGEPInstructions(sysy::Function* function) {
    bool changed = false;
    int gepOptimized = 0;

    for (auto& bb : function->getBasicBlocks()) {
        std::unordered_map<std::string, sysy::GetElementPtrInst*> gepCache;
        std::vector<sysy::Instruction*> toDelete;

        for (auto& inst : bb->getInstructions()) {
            if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(inst.get())) {
                std::string key = getGEPKey(gep);

                if (!key.empty() && gepCache.find(key) != gepCache.end()) {
                    // 找到重复的GEP指令
                    sysy::GetElementPtrInst* existingGEP = gepCache[key];

                    // 替换所有使用
                    gep->replaceAllUsesWith(existingGEP);
                    // 标记删除
                    toDelete.push_back(gep);
                    gepOptimized++;
                    changed = true;
                } else if (!key.empty()) {
                    // 缓存这个GEP指令
                    gepCache[key] = gep;
                }
            }
        }

        // 删除重复的GEP指令
        for (auto* inst : toDelete) {
            removeInstruction(inst);
        }
    }

    if (gepOptimized > 0) {
        // 可以在这里添加调试信息
    }

    return changed;
}

bool ArrayStoreToLoadPass::optimizeLoadInstructions(sysy::Function* function) {
    bool changed = false;
    int loadOptimized = 0;

    for (auto& bb : function->getBasicBlocks()) {
        std::unordered_map<std::string, sysy::Value*> loadCache;
        std::vector<sysy::Instruction*> toDelete;

        for (auto& inst : bb->getInstructions()) {
            if (auto* load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                std::string key = getLoadKey(load);

                if (!key.empty() && loadCache.find(key) != loadCache.end()) {
                    // 找到可以复用的load值
                    sysy::Value* existingValue = loadCache[key];

                    // 替换所有使用
                    load->replaceAllUsesWith(existingValue);

                    // 标记删除
                    toDelete.push_back(load);

                    loadOptimized++;
                    changed = true;
                } else if (!key.empty()) {
                    // 缓存这个load的结果
                    loadCache[key] = load;
                }
            } else if (dynamic_cast<sysy::StoreInst*>(inst.get())) {
                // Store指令可能使load缓存失效
                // 简单实现：清空所有缓存
                // 更精确的实现需要别名分析
                loadCache.clear();
            }
        }

        // 删除重复的Load指令
        for (auto* inst : toDelete) {
            removeInstruction(inst);
        }
    }

    if (loadOptimized > 0) {
        // 可以在这里添加调试信息
    }

    return changed;
}

std::string ArrayStoreToLoadPass::getLoadKey(sysy::LoadInst* load) {
    if (!load || !load->getPointer()) return "";

    // 使用指针的名称作为key
    return load->getPointer()->getName();
}

bool ArrayStoreToLoadPass::optimizeAndReplaceGEPInstructions(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;

    int gepReplacedCount = 0;
    int loadReplacedCount = 0;
    std::vector<sysy::GetElementPtrInst*> gepToDelete;
    std::vector<sysy::LoadInst*> loadToDelete;

    // 遍历每个基本块
    for (auto& bb : function->getBasicBlocks()) {
        // 每个基本块独立维护自己的gepMap和loadMap
        std::map<std::string, sysy::GetElementPtrInst*> gepMap;
        std::map<std::string, sysy::LoadInst*> loadMap;

        for (auto& inst : bb->getInstructions()) {
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(inst.get())) {
                std::string key = getGEPKey(gep);
                if (key.empty()) continue;

                // 只在当前基本块内检查重复
                auto it = gepMap.find(key);
                if (it == gepMap.end()) {
                    // 第一次出现，添加到当前基本块的map
                    gepMap[key] = gep;
                } else {
                    // 重复出现：用第一次出现的GEP替换当前指令
                    gep->replaceAllUsesWith(it->second);
                    gepToDelete.push_back(gep);
                    gepReplacedCount++;
                    changed = true;
                }
            } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                std::string key = getLoadKey(load);
                if (key.empty()) continue;

                // 只在当前基本块内检查重复
                auto it = loadMap.find(key);
                if (it == loadMap.end()) {
                    // 第一次出现，添加到当前基本块的map
                    loadMap[key] = load;
                } else {
                    // 重复出现：用第一次出现的load替换当前指令
                    load->replaceAllUsesWith(it->second);
                    loadToDelete.push_back(load);
                    loadReplacedCount++;
                    changed = true;
                }
            } else if (dynamic_cast<sysy::StoreInst*>(inst.get())) {
                // 遇到store指令，清空load缓存，因为store之后load就不能复用了
                loadMap.clear();
            }
        }
    }

    // 删除所有标记的重复指令
    for (auto gep : gepToDelete) {
        removeInstruction(gep);
    }
    for (auto load : loadToDelete) {
        removeInstruction(load);
    }

    if (gepReplacedCount > 0) {
        // 可以在这里添加调试信息
    } else {
        // 可以在这里添加调试信息
    }

    if (loadReplacedCount > 0) {
        // 可以在这里添加调试信息
    } else {
        // 可以在这里添加调试信息
    }

    return changed;
}

} // namespace IRpass
