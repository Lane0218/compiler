#include "ir/passes/DeadCodeElimination.h"
#include "utils/Debug.h"
#include <iostream>
#include <algorithm>
#include <queue>
#include <unordered_set>
#include "ir/IR.h"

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
    
    std::cout << "[DCE] 运行激进死代码删除优化: " << function->getName() << std::endl;
    
    // 重置统计信息
    instructionsRemoved = 0;
    variablesRemoved = 0;
    
    // 执行ADCE
    performADCE(function);
    
    std::cout << "[DCE] 激进死代码删除完成: 删除了 " << instructionsRemoved 
              << " 条指令, " << variablesRemoved << " 个变量" << std::endl;
    
    return instructionsRemoved > 0 || variablesRemoved > 0;
}

void DeadCodeElimination::performADCE(sysy::Function* function) {
    // 第一步：标记所有有副作用的指令为活跃
    std::unordered_set<sysy::Instruction*> liveInstructions;
    std::queue<sysy::Instruction*> worklist;
    
    // 标记有副作用的指令
    for (auto& bb : function->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (hasSideEffects(inst.get())) {
                liveInstructions.insert(inst.get());
                worklist.push(inst.get());
                std::cout << "标记活跃(副作用): " << inst->getKind() << std::endl;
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
                    std::cout << "传播活跃性到: " << operandInst->getKind() << std::endl;
                }
            }
        }
        
        // 对于分支指令，标记其控制依赖的指令为活跃
        if (inst->isBranch()) {
            // 标记分支指令的所有后继块中的指令为活跃
            for (auto* succ : inst->getParent()->getSuccessors()) {
                for (auto& succInst : succ->getInstructions()) {
                    if (liveInstructions.insert(succInst.get()).second) {
                        worklist.push(succInst.get());
                        std::cout << "分支传播活跃性到: " << succInst->getKind() << std::endl;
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
            std::cout << "删除死指令: ";
            if (it->get()->hasName()) {
                std::cout << it->get()->getName();
            } else {
                std::cout << "unnamed";
            }
            std::cout << " (类型: " << it->get()->getKind() << ")" << std::endl;
            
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

void DeadCodeElimination::removeDeadCode(sysy::Function* function) {
    // 这个方法现在不使用，保留接口兼容性
    performADCE(function);
}


void DeadCodeElimination::printStatistics() const {
    std::cout << "激进死代码删除统计:" << std::endl;
    std::cout << "  删除的指令数: " << instructionsRemoved << std::endl;
    std::cout << "  删除的变量数: " << variablesRemoved << std::endl;
}

void DeadCodeElimination::resetStatistics() {
    instructionsRemoved = 0;
    variablesRemoved = 0;
}

class SimpleDCE {
public:
    void runOnFunction(sysy::Function* func) {
        alive.clear();
        if (!func || func->isExternal()) return;
        // 1. 标记所有有副作用的指令为活的
        for (auto& bbPtr : func->getBasicBlocks()) {
            sysy::BasicBlock* bb = bbPtr.get();
            for (auto& instPtr : bb->getInstructions()) {
                sysy::Instruction* inst = instPtr.get();
                if (isAlive(inst)) addAlive(inst);
            }
        }
        // 2. 删除未被标记为活的指令
        for (auto& bbPtr : func->getBasicBlocks()) {
            sysy::BasicBlock* bb = bbPtr.get();
            for (auto it = bb->getInstructions().begin(); it != bb->getInstructions().end(); ) {
                sysy::Instruction* inst = it->get();
                if (alive.count(inst) == 0) {
                    it = bb->getInstructions().erase(it);
                } else {
                    ++it;
                }
            }
        }
    }
private:
    std::unordered_set<sysy::Instruction*> alive;
    bool isAlive(sysy::Instruction* inst) {
        // 只保留store、终结指令、call等有副作用的指令
        return inst->isTerminator() || inst->getKind() == sysy::Value::kStore || inst->getKind() == sysy::Value::kCall;
    }
    void addAlive(sysy::Instruction* inst) {
        if (!inst || alive.count(inst)) return;
        alive.insert(inst);
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            if (auto opInst = dynamic_cast<sysy::Instruction*>(inst->getOperand(i))) {
                addAlive(opInst);
            }
        }
    }
};

} // namespace pass
