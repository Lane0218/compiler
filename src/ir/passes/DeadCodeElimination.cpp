#include "ir/passes/DeadCodeElimination.h"
#include "utils/Debug.h"
#include <iostream>
#include <algorithm>

namespace pass {

bool DeadCodeElimination::runOnFunction(sysy::Function* function) {
    if (!function) return false;
    
    std::cout << "运行死代码删除优化: " << function->getName() << std::endl;
    
    // 重置统计信息
    instructionsRemoved = 0;
    variablesRemoved = 0;
    
    // 执行IR活跃性分析
    livenessAnalysis = std::make_unique<sysy::IRLivenessAnalysis>(function);
    livenessAnalysis->analyze();
    
    // 删除死代码
    removeDeadCode(function);
    
    std::cout << "死代码删除完成: 删除了 " << instructionsRemoved 
              << " 条指令, " << variablesRemoved << " 个变量" << std::endl;
    
    return instructionsRemoved > 0 || variablesRemoved > 0;
}

bool DeadCodeElimination::hasSideEffects(sysy::Instruction* inst) {
    if (!inst) return false;
    
    // 以下指令有副作用，不能删除：
    // - 函数调用（可能修改全局状态）
    // - 存储指令（修改内存）
    // - 返回指令（控制流）
    // - 分支指令（控制流）
    // - 输入输出指令
    
    switch (inst->getKind()) {
        case sysy::Value::kCall:
        case sysy::Value::kStore:
        case sysy::Value::kReturn:
        case sysy::Value::kBr:
        case sysy::Value::kCondBr:
            return true;
        default:
            return false;
    }
}

bool DeadCodeElimination::isValueUsed(sysy::Instruction* inst) {
    if (!inst) return false;
    
    // 使用活跃性分析结果
    if (livenessAnalysis) {
        auto liveOut = livenessAnalysis->getLiveOut(inst);
        return liveOut.find(inst) != liveOut.end();
    }
    
    // 否则使用简单的使用关系检查
    for (auto* use : inst->getUses()) {
        auto* user = use->getUser();
        if (auto* userInst = dynamic_cast<sysy::Instruction*>(user)) {
            // 如果用户指令有副作用，那么这个值是被使用的
            if (hasSideEffects(userInst)) {
                return true;
            }
        }
    }
    
    return false;
}

void DeadCodeElimination::removeDeadCode(sysy::Function* function) {
    // 遍历所有基本块
    for (auto& bb : function->getBasicBlocks()) {
        std::vector<sysy::BasicBlock::iterator> toRemove;
        
        // 收集要删除的指令
        for (auto it = bb->begin(); it != bb->end(); ++it) {
            auto* inst = it->get();
            // 跳过有副作用的指令
            if (hasSideEffects(inst)) {
                continue;
            }
            
            // 如果指令的结果没有被使用，标记为删除
            if (!isValueUsed(inst)) {
                toRemove.push_back(it);
            }
        }
        
        // 删除标记的指令
        for (auto it : toRemove) {
            std::cout << "删除死指令: ";
            if (it->get()->hasName()) {
                std::cout << it->get()->getName();
            } else {
                std::cout << "unnamed";
            }
            std::cout << std::endl;
            
            bb->getInstructions().erase(it);
            instructionsRemoved++;
        }
    }
}

void DeadCodeElimination::printStatistics() const {
    std::cout << "死代码删除统计:" << std::endl;
    std::cout << "  删除的指令数: " << instructionsRemoved << std::endl;
    std::cout << "  删除的变量数: " << variablesRemoved << std::endl;
}

void DeadCodeElimination::resetStatistics() {
    instructionsRemoved = 0;
    variablesRemoved = 0;
}

} // namespace pass
