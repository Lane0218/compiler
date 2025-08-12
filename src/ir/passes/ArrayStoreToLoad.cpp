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

    // 第一步：先运行GEP去重优化，合并访问相同地址的GEP指令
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

    std::string key = gep->getArrPointer()->getName();

    // 添加所有索引，基于语义值而不是指令地址
    for (size_t i = 0; i < gep->getNumIndices(); ++i) {
        auto index = gep->getIndex(i);
        if (index->isConstant()) {
            auto constVal = sysy::dyncast<sysy::ConstantValue>(index);
            key += "_" + std::to_string(constVal->getInt());
        } else {
            // 对于非常量索引，使用更保守的策略
            // 只有当索引指令完全相同时才认为是同一地址
            // 使用指令的指针地址作为唯一标识
            std::ostringstream oss;
            oss << index;
            key += "_ptr_" + oss.str();
        }
    }

    return key;
}

bool ArrayStoreToLoadPass::isSameMemoryLocation(sysy::GetElementPtrInst* gep1, sysy::GetElementPtrInst* gep2) {
    if (!gep1 || !gep2) return false;
    
    // 简单实现：比较生成的key
    return getGEPKey(gep1) == getGEPKey(gep2);
}

bool ArrayStoreToLoadPass::eliminateDuplicateGEPs(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;
    int gepEliminatedCount = 0;

    for (auto& block : function->getBasicBlocks()) {
        std::map<std::string, sysy::GetElementPtrInst*> gepMap;
        std::vector<sysy::Instruction*> toDelete;

        for (auto& inst : block->getInstructions()) {
            if (auto gep = dynamic_cast<sysy::GetElementPtrInst*>(inst.get())) {
                std::string key = getSemanticGEPKey(gep);
                if (!key.empty()) {
                    auto it = gepMap.find(key);
                    if (it == gepMap.end()) {
                        // 第一次遇到这个地址的GEP
                        gepMap[key] = gep;
                    } else {
                        // 找到重复的GEP，用第一个替换当前的
                        gep->replaceAllUsesWith(it->second);
                        toDelete.push_back(gep);
                        gepEliminatedCount++;
                        changed = true;
                    }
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
    return !dynamic_cast<sysy::LoadInst*>(inst) &&
           !dynamic_cast<sysy::StoreInst*>(inst) &&
           !dynamic_cast<sysy::GetElementPtrInst*>(inst) &&
           !dynamic_cast<sysy::BinaryInst*>(inst) &&
           !dynamic_cast<sysy::UnaryInst*>(inst);
}

} // namespace IRpass
