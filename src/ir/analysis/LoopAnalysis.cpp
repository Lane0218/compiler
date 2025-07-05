#include "ir/analysis/LoopAnalysis.h"
#include <stack>
#include <queue>
#include <iostream>
//#include "ir/passes/LoopOptimization.h"

namespace IRpass {

// LoopAnalysis 实现
void LoopAnalysis::analyze(sysy::Function* func, DomTreeInfo* domTreeInfo, LoopInfo* loopInfo) {
    if (!func || func->isExternal()) return;
    loopInfo->clear();
    
    std::cout << "[DEBUG][LoopAnalysis] Analyzing function: " << func->getName() << std::endl;
    
    // 初始化所有基本块的循环级别为0
    for (auto& bb : func->getBasicBlocks()) {
        loopInfo->setLooplevel(bb.get(), 0);
    }
    
    // 查找所有循环头（有反向边）
    for (auto& bb : func->getBasicBlocks()) {
        auto* block = bb.get();
        if (block->getPredecessors().empty()) continue;
        
        std::cout << "[DEBUG][LoopAnalysis] Checking block: " << block->getName() << std::endl;
        for (auto* pred : block->getPredecessors()) {
            std::cout << "[DEBUG][LoopAnalysis]   Predecessor: " << pred->getName() 
                      << ", dominators: ";
            for (auto* dom : domTreeInfo->getDominators(pred)) {
                std::cout << dom->getName() << " ";
            }
            std::cout << std::endl;
            
            if (domTreeInfo->getDominators(pred).count(block)) { // 反向边，block为循环头
                std::cout << "[DEBUG][LoopAnalysis]   Found back edge: " << pred->getName() 
                          << " -> " << block->getName() << std::endl;
                addLoopBlocks(func, block, pred, loopInfo);
            }
        }
    }
    
    // 分析每个循环的出口
    for (auto* loop : loopInfo->getLoops()) {
        loopGetExits(loop, func);
    }
    
    std::cout << "[DEBUG][LoopAnalysis] Found " << loopInfo->getLoops().size() << " loops" << std::endl;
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
        curLoop->blocks.insert(curBB);
        loopInfo->setLooplevel(curBB, loopInfo->getLooplevel(curBB) + 1);
        for (auto* pred : curBB->getPredecessors()) {
            if (pred == header) continue;
            if (curLoop->blocks.find(pred) == curLoop->blocks.end()) {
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