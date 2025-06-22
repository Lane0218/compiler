#include "ir/analysis/LoopAnalysis.h"
#include <algorithm>
#include <stack>
#include <unordered_map>
#include <iostream>

namespace IRpass {

// LoopAnalysisContext 实现
void LoopAnalysisContext::run(sysy::Function* func, IRpass::DominatorTree* domTree, LoopInfo* loopInfo) {
    if (!func || func->isExternal()) return;
    
    domctx = domTree;
    lpctx = loopInfo;
    lpctx->clearAll();

    // 初始化所有基本块的循环级别为0
    for (auto& bb : func->getBasicBlocks()) {
        lpctx->setLooplevel(bb.get(), 0);
    }
    
    // 查找所有循环
    for (auto& bb : func->getBasicBlocks()) {
        auto* block = bb.get();
        if (block->getPredecessors().empty()) continue;
        
        for (auto* pred : block->getPredecessors()) {
            if (domctx->dominates(block, pred)) {  // 反向边，block为循环头
                addLoopBlocks(func, block, pred);
            }
        }
    }
    
    // 分析每个循环的出口
    for (auto* loop : lpctx->getLoops()) {
        loopGetExits(loop);
    }
}

void LoopAnalysisContext::addLoopBlocks(sysy::Function* func,
                                        sysy::BasicBlock* header,
                                        sysy::BasicBlock* tail) {
    Loop* curLoop;
    
    auto* findLoop = lpctx->getHead2loop(header);
    if (findLoop == nullptr) {
        curLoop = new Loop(header, func);
        curLoop->setParent(nullptr);
        curLoop->getLatches().insert(tail);

        lpctx->getLoops().push_back(curLoop);
        lpctx->setHead2loop(header, curLoop);
        lpctx->setLooplevel(header, lpctx->getLooplevel(header) + 1);
    } else {
        curLoop = lpctx->getHead2loop(header);
        curLoop->getLatches().insert(tail);
    }
    
    // 使用栈来收集循环体中的所有块
    std::stack<sysy::BasicBlock*> bbStack;
    bbStack.push(tail);
    if (tail == header) return;
    
    while (!bbStack.empty()) {
        auto* curBB = bbStack.top();
        bbStack.pop();
        
        curLoop->getBlocks().insert(curBB);
        lpctx->setLooplevel(curBB, lpctx->getLooplevel(curBB) + 1);
        
        for (auto* pred : curBB->getPredecessors()) {
            if (pred == header) continue;
            if (curLoop->getBlocks().find(pred) == curLoop->getBlocks().end()) {
                bbStack.push(pred);
            }
        }
    }
}

void LoopAnalysisContext::loopGetExits(Loop* plp) {
    plp->getBlocks().insert(plp->header);
    
    for (auto* bb : plp->getBlocks()) {
        // 检查嵌套循环
        if (lpctx->isHeader(bb) && bb != plp->header) {
            auto* subLoop = lpctx->getHead2loop(bb);
            subLoop->setParent(plp);
            plp->getSubLoops().insert(subLoop);
        }
        
        // 查找循环出口
        for (auto* succ : bb->getSuccessors()) {
            if (plp->getBlocks().count(succ) == 0) {
                plp->getExits().insert(succ);
            }
        }
    }
}

// LoopInfoCheck 实现
void LoopInfoCheck::run(sysy::Function* func, LoopInfo* lpctx) {
    using namespace std;
    if (!func || func->isExternal()) return;
    
    cout << "In Function " << func->getName() << ": " << endl;
    int cnt = 0;
    
    for (auto* loop : lpctx->getLoops()) {
        cout << "Loop " << cnt << ":" << endl;
        cout << "Header: " << loop->header->getName() << endl;
        
        cout << "Loop Blocks: " << endl;
        for (auto* bb : loop->getBlocks()) {
            cout << bb->getName() << "\t";
        }
        cout << endl;
        
        cout << "Loop latches: " << endl;
        for (auto* bb : loop->getLatches()) {
            cout << bb->getName() << "\t";
        }
        cout << endl;
        
        cout << "Loop exits: " << endl;
        for (auto* bb : loop->getExits()) {
            cout << bb->getName() << "\t";
        }
        cout << endl << endl;
        
        cout << "SubLoop Headers:" << endl;
        for (auto* subLoop : loop->getSubLoops()) {
            cout << subLoop->header->getName() << "\t";
        }
        cout << endl << endl;
        
        cout << "loop parent header:";
        if (loop->getParent() != nullptr)
            cout << loop->getParent()->header->getName() << endl;
        else
            cout << "No parent." << endl;
        cout << endl;
        
        cnt++;
    }
    
    cout << "Loop Level:" << endl;
    for (auto& bb : func->getBasicBlocks()) {
        cout << bb->getName() << " : " << lpctx->getLooplevel(bb.get()) << endl;
    }
}

// 原有的LoopAnalysis实现（保持向后兼容）
LoopAnalysis::LoopAnalysis(sysy::Function* func, IRpass::DominatorTree* dt) 
    : function(func), domTree(dt) {
}

void LoopAnalysis::build() {
    collectLoops();
    for (auto& loop : loops) {
        analyzeLoopStructure(loop);
    }
}

void LoopAnalysis::analyze() {
    build(); // 兼容性接口
}

void LoopAnalysis::collectLoops() {
    loops.clear();
    
    // 遍历所有基本块，查找循环头
    for (auto& bb : function->getBasicBlocks()) {
        auto* block = bb.get();
        if (isLoopHeader(block)) {
            Loop loop;
            loop.header = block;
            loop.blocks = getLoopBlocks(block);
            loops.push_back(loop);
        }
    }
}

void LoopAnalysis::analyzeLoopStructure(Loop& loop) {
    // 分析循环的出口块
    for (auto* block : loop.blocks) {
        for (auto* succ : block->getSuccessors()) {
            if (loop.blocks.find(succ) == loop.blocks.end()) {
                loop.exits.insert(block);
                break;
            }
        }
    }
    
    // 分析循环的latch块
    for (auto* block : loop.blocks) {
        if (isLoopLatch(block)) {
            loop.latches.insert(block);
        }
    }
}

bool LoopAnalysis::isLoopHeader(sysy::BasicBlock* block) {
    if (!block || !domTree) return false;
    
    for (auto pred : block->getPredecessors()) {
        if (pred != block && domTree->dominates(block, pred)) {
            return true;
        }
    }
    return false;
}

bool LoopAnalysis::isLoopLatch(sysy::BasicBlock* block) {
    if (!block || !domTree) return false;
    
    // 检查是否是循环的latch块（有回边到循环头）
    for (auto succ : block->getSuccessors()) {
        if (isLoopHeader(succ)) {
            return true;
        }
    }
    return false;
}

bool LoopAnalysis::isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header) {
    if (!block || !header || !domTree) return false;
    
    // 简化实现：检查block是否在header的循环中
    if (block == header) return true;
    
    // 修复：更准确的循环检测
    // 只有当header是真正的循环头，且block在循环体中时，才返回true
    if (!isLoopHeader(header)) {
        return false; // 如果header不是循环头，那么block不可能在循环中
    }
    
    // 检查block是否可以通过header到达，但排除header本身
    std::set<sysy::BasicBlock*> visited;
    std::queue<sysy::BasicBlock*> queue;
    
    // 从header的后继开始，而不是从header开始
    for (auto succ : header->getSuccessors()) {
        if (succ != header) { // 避免自环
            queue.push(succ);
        }
    }
    
    while (!queue.empty()) {
        auto current = queue.front();
        queue.pop();
        
        if (current == block) return true;
        if (visited.insert(current).second) {
            for (auto succ : current->getSuccessors()) {
                // 避免回到header，除非是真正的回边
                if (succ != header || current == header) {
                    queue.push(succ);
                }
            }
        }
    }
    return false;
}

std::set<sysy::BasicBlock*> LoopAnalysis::getLoopBlocks(sysy::BasicBlock* header) {
    std::set<sysy::BasicBlock*> loopBlocks;
    if (!header) return loopBlocks;
    
    // 简化实现：收集循环中的所有块
    std::queue<sysy::BasicBlock*> queue;
    queue.push(header);
    
    while (!queue.empty()) {
        auto block = queue.front();
        queue.pop();
        
        if (loopBlocks.insert(block).second) {
            for (auto succ : block->getSuccessors()) {
                if (isInLoop(succ, header)) {
                    queue.push(succ);
                }
            }
        }
    }
    
    return loopBlocks;
}

bool LoopAnalysis::isLoopExitBlock(sysy::BasicBlock* exitBlock) {
    if (!exitBlock || !domTree) return false;
    
    for (auto succ : exitBlock->getSuccessors()) {
        if (isLoopHeader(succ) && isInLoop(exitBlock, succ)) {
            return true;
        }
    }
    return false;
}

std::vector<sysy::BasicBlock*> LoopAnalysis::getLoopHeadersForExit(sysy::BasicBlock* exitBlock) {
    std::vector<sysy::BasicBlock*> headers;
    if (!exitBlock || !function) return headers;
    
    for (auto& bb : function->getBasicBlocks()) {
        if (isLoopHeader(bb.get()) && isInLoop(exitBlock, bb.get())) {
            headers.push_back(bb.get());
        }
    }
    return headers;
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

// LoopInfoLegacy 兼容性实现
LoopInfoLegacy::LoopInfoLegacy(sysy::Function* func) : function(func) {}

void LoopInfoLegacy::analyze() {
    loops.clear();
    if (!function) return;
    
    IRpass::DominatorTree domTree(function);
    domTree.build();
    
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        for (auto* succ : bb->getSuccessors()) {
            if (domTree.dominates(succ, bb)) { // 反向边，succ为循环头
                // 收集循环体
                std::set<sysy::BasicBlock*> loopBlocks;
                std::queue<sysy::BasicBlock*> q;
                loopBlocks.insert(succ);
                if (bb != succ) q.push(bb);
                while (!q.empty()) {
                    auto* cur = q.front(); q.pop();
                    if (loopBlocks.insert(cur).second) {
                        for (auto* pred : cur->getPredecessors()) {
                            q.push(pred);
                        }
                    }
                }
                // 检查是否已记录该循环
                bool exists = false;
                for (const auto& l : loops) {
                    if (l.header == succ && l.blocks == loopBlocks) {
                        exists = true; break;
                    }
                }
                if (!exists) {
                    loops.push_back({succ, loopBlocks});
                }
            }
        }
    }
}

} // namespace IRpass 