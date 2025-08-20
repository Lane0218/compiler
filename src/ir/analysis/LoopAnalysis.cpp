#include "analysis/LoopAnalysis.h"
#include <stack>
#include <queue>
#include <iostream>
//#include "passes/LoopOptimization.h"

namespace IRpass {

// LoopAnalysis 实现
void LoopAnalysis::analyze(sysy::Function* func, DomTreeInfo* domTreeInfo, LoopInfo* loopInfo) {
    if (!func || func->isExternal()) return;
    loopInfo->clear();
    

    
    // 初始化所有基本块的循环级别为0
    for (auto& bb : func->getBasicBlocks()) {
        loopInfo->setLooplevel(bb.get(), 0);
    }
    
    // 查找所有循环头（有反向边）
    for (auto& bb : func->getBasicBlocks()) {
        auto* block = bb.get();
        if (block->getPredecessors().empty()) continue;
        
        for (auto* pred : block->getPredecessors()) {
            if (domTreeInfo->getDominators(pred).count(block)) { // 反向边，block为循环头
                addLoopBlocks(func, block, pred, loopInfo);
            }
        }
    }
    
    // 分析每个循环的出口
    for (auto* loop : loopInfo->getLoops()) {
        loopGetExits(loop, func);
    }
    
    std::vector<Loop*>& allLoops = loopInfo->getLoops();
    for (auto* outer : allLoops) {
        for (auto* inner : allLoops) {
            if (outer == inner) continue;
            // inner 的所有块都在 outer 里，且 outer 块数大于 inner
            bool isSub = true;
            for (auto* bb : inner->getBlocks()) {
                if (!outer->getBlocks().count(bb)) {
                    isSub = false;
                    break;
                }
            }
            if (isSub && outer->getBlocks().size() > inner->getBlocks().size()) {
                // 只挂直接父子关系
                if (inner->getParent() == nullptr || outer->getBlocks().size() < inner->getParent()->getBlocks().size()) {
                    if (inner->getParent()) {
                        inner->getParent()->getSubLoops().erase(inner);
                    }
                    inner->setParent(outer);
                    outer->getSubLoops().insert(inner);
                }
            }
        }
    }

    // 注意：subLoops现在使用自定义比较器的std::set，会自动按循环级别排序
    // 基本块数量多的循环（嵌套浅的）排在前面，基本块数量少的循环（嵌套深的）排在后面

}

LoopInfo* LoopAnalysis::build(sysy::Function* func) {
    // 兼容性接口，需外部先构建DomTreeInfo
    return nullptr; // 仅做接口占位，实际应由PassManager统一调度
}

bool LoopAnalysis::isLoopHeader(sysy::BasicBlock* block, DomTreeInfo* domInfo) {
    if (!block || !domInfo) return false;
    for (auto* pred : block->getPredecessors()) {
        if (pred != block && domInfo->getDominators(pred).count(block)) {
            return true;
        }
    }
    return false;
}

bool LoopAnalysis::isLoopLatch(sysy::BasicBlock* block, LoopInfo* loopInfo) {
    if (!block || !loopInfo) return false;
    for (auto* loop :  loopInfo->getLoops()) {
        if (loop->latches.count(block)) return true;
    }
    return false;
}

bool LoopAnalysis::isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header, DomTreeInfo* domInfo) {
    if (!block || !header || !domInfo) return false;
    if (block == header) return true;
    if (!isLoopHeader(header, domInfo)) return false;
    std::set<sysy::BasicBlock*> visited;
    std::queue<sysy::BasicBlock*> queue;
    for (auto* succ : header->getSuccessors()) {
        if (succ != header) queue.push(succ);
    }
    while (!queue.empty()) {
        auto* current = queue.front(); queue.pop();
        if (current == block) return true;
        if (visited.insert(current).second) {
            for (auto* succ : current->getSuccessors()) {
                if (succ != header || current == header) {
                    queue.push(succ);
                }
            }
        }
    }
    return false;
}

bool LoopAnalysis::isLoopExitBlock(sysy::BasicBlock* exitBlock, LoopInfo* loopInfo) {
    if (!exitBlock || !loopInfo) return false;
    for (auto* loop :  loopInfo->getLoops()) {
        if (loop->exits.count(exitBlock)) return true;
    }
    return false;
}

sysy::Value* LoopAnalysis::findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca) {
    if (!header || !alloca) return nullptr;
    for (auto& inst : header->getInstructions()) {
        if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            if (phi->getAlloca() == alloca) {
                return phi;
            }
        } else {
            break;
        }
    }
    return nullptr;
}

// 私有辅助函数
void LoopAnalysis::addLoopBlocks(sysy::Function* func, sysy::BasicBlock* header, sysy::BasicBlock* tail, LoopInfo* loopInfo) {
    // 验证header和tail基本块是否仍然有效
    bool headerValid = false, tailValid = false;
    for (auto& blockPtr : func->getBasicBlockList()) {
        if (blockPtr.get() == header) headerValid = true;
        if (blockPtr.get() == tail) tailValid = true;
        if (headerValid && tailValid) break;
    }

    if (!headerValid || !tailValid) {
        // 基本块已被删除，跳过此循环
        return;
    }

    Loop* curLoop = loopInfo->getHead2loop(header);
    if (!curLoop) {
        curLoop = new Loop(header, func);
        curLoop->latches.insert(tail);
         loopInfo->getLoops().push_back(curLoop);
        loopInfo->setHead2loop(header, curLoop);
        loopInfo->setLooplevel(header, loopInfo->getLooplevel(header) + 1);
    } else {
        curLoop->latches.insert(tail);
    }
    std::stack<sysy::BasicBlock*> bbStack;
    bbStack.push(tail);
    if (tail == header) return;
    while (!bbStack.empty()) {
        auto* curBB = bbStack.top(); bbStack.pop();

        // 验证基本块是否仍然有效（未被SimplifyCFG删除）
        bool isValidBB = false;
        for (auto& blockPtr : func->getBasicBlockList()) {
            if (blockPtr.get() == curBB) {
                isValidBB = true;
                break;
            }
        }

        if (!isValidBB) {
            // 基本块已被删除，跳过
            continue;
        }

        curLoop->blocks.insert(curBB);
        loopInfo->setLooplevel(curBB, loopInfo->getLooplevel(curBB) + 1);
        for (auto* pred : curBB->getPredecessors()) {
            if (pred == header) continue;

            // 验证前驱基本块是否仍然有效
            bool isValidPred = false;
            for (auto& blockPtr : func->getBasicBlockList()) {
                if (blockPtr.get() == pred) {
                    isValidPred = true;
                    break;
                }
            }

            if (isValidPred && curLoop->blocks.find(pred) == curLoop->blocks.end()) {
                bbStack.push(pred);
            }
        }
    }
}

void LoopAnalysis::loopGetExits(Loop* loop, sysy::Function* func) {
    loop->blocks.insert(loop->header);
    for (auto* bb : loop->blocks) {
        for (auto* succ : bb->getSuccessors()) {
            if (loop->blocks.count(succ) == 0) {
                loop->exits.insert(succ);
            }
        }
    }
}

// LoopInfoCheck 实现
void LoopInfoCheck::run(sysy::Function* func, LoopInfo* loopInfo) {
    using namespace std;
    if (!func || func->isExternal()) return;
    cout << "In Function " << func->getName() << ": " << endl;
    int cnt = 0;
    for (auto* loop : loopInfo->getLoops()) {
        cout << "Loop " << cnt << ":" << endl;
        cout << "Header: " << loop->header->getName() << endl;
        cout << "Loop Blocks: " << endl;
        for (auto* bb : loop->blocks) {
            cout << bb->getName() << "\t";
        }
        cout << endl;
        cout << "Loop latches: " << endl;
        for (auto* bb : loop->latches) {
            cout << bb->getName() << "\t";
        }
        cout << endl;
        cout << "Loop exits: " << endl;
        for (auto* bb : loop->exits) {
            cout << bb->getName() << "\t";
        }
        cout << endl << endl;
        cnt++;
    }
    cout << "Loop Level:" << endl;
    for (auto& bb : func->getBasicBlocks()) {
        cout << bb->getName() << " : " << loopInfo->getLooplevel(bb.get()) << endl;
    }
}

} // namespace IRpass 