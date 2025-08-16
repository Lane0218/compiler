#include "passes/DeadCodeElimination.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>
#include <queue>
#include <unordered_set>
#include "IR.h"

/*
激进的死代码删除 (Aggressive Dead Code Elimination - ADCE)
参考LLVM的ADCE实现思想：

1. 假设所有代码都是"死"代码，除非有证明表明该代码对程序最终结果有贡献
2. 有用的代码包括：
   - 执行IO、写存储、从函数返回，或者调用具有副作用的函数
   - 对其他活跃代码中使用的变量赋值
   - 是一条条件分支，并且有其他活跃代码控制依赖于它
3. 遍历所有代码，删除所有未标记为"活跃"的代码
*/
namespace IRpass {

bool DeadCodeElimination::runOnTarget(sysy::Function* function) {
    if (!function) return false;

   // std::cout << "DCE: Processing function " << function->getName() << std::endl;

    // 重置统计信息
    instructionsRemoved = 0;
    variablesRemoved = 0;

    // 执行DCE
    performDCE(function);

    //std::cout << "DCE: Removed " << instructionsRemoved << " instructions from " << function->getName() << std::endl;

    return instructionsRemoved > 0 || variablesRemoved > 0;
}

void DeadCodeElimination::performDCE(sysy::Function* function) {
    // 第一步：标记所有有副作用的指令为活跃
    std::unordered_set<sysy::Instruction*> liveInstructions;
    std::queue<sysy::Instruction*> worklist;
    
    // 标记有副作用的指令
    for (auto& bb : function->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (hasSideEffects(inst.get())) {
                liveInstructions.insert(inst.get());
                worklist.push(inst.get());
            }
        }
    }
    
    // 第二步：传播活跃性
    while (!worklist.empty()) {
        auto* inst = worklist.front();
        worklist.pop();
        
        // 将当前指令的所有操作数标记为活跃
        for (auto* operand : inst->getOperands()) {
            if (auto* operandInst = dynamic_cast<sysy::Instruction*>(operand)) {
                if (liveInstructions.insert(operandInst).second) {
                    worklist.push(operandInst);
                }
            }
        }
        
        // 对于分支指令，只标记其控制依赖的关键指令为活跃
        if (inst->isBranch()) {
            // 只标记分支指令的后继块中的PHI节点和有副作用的指令为活跃
            // 这样可以避免过于保守地标记所有指令
            for (auto* succ : inst->getParent()->getSuccessors()) {
                for (auto& succInst : succ->getInstructions()) {
                    // 只标记PHI节点和有副作用的指令
                    if (succInst->getKind() == sysy::Value::kPhi || hasSideEffects(succInst.get())) {
                        if (liveInstructions.insert(succInst.get()).second) {
                            worklist.push(succInst.get());
                        }
                    }
                }
            }
        }
    }
    
    // 第三步：删除所有非活跃的指令
    for (auto& bb : function->getBasicBlocks()) {
        std::vector<sysy::BasicBlock::iterator> toRemove;
        
        for (auto it = bb->begin(); it != bb->end(); ++it) {
            auto* inst = it->get();
            
            // 跳过活跃的指令
            if (liveInstructions.find(inst) != liveInstructions.end()) {
                continue;
            }
            
            // 跳过alloca指令（变量声明）
            if (inst->getKind() == sysy::Value::kAlloca) {
                continue;
            }
            
            // 标记为删除
            toRemove.push_back(it);
        }
        
        // 删除标记的指令
        for (auto it : toRemove) {
            std::string instName = it->get()->hasName() ? it->get()->getName() : "unnamed";
            
            bb->getInstructions().erase(it);
            instructionsRemoved++;
        }
    }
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
    
    // 检查指令是否有用户
    return !inst->getUses().empty();
}

void DeadCodeElimination::printStatistics() const {
}

void DeadCodeElimination::resetStatistics() {
    instructionsRemoved = 0;
    variablesRemoved = 0;
}

} // namespace pass
