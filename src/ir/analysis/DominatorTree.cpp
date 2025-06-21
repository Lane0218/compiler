#include "ir/analysis/DominatorTree.h"
#include <queue>
#include <iostream>

using namespace std;
using namespace sysy;

namespace IRpass {

// ================= DominatorTree Constructor =================
DominatorTree::DominatorTree(sysy::Function* func) : function(func), numBlocks(0) {}

// ================= DominatorTree Implementation =================
void DominatorTree::initializeBitVectors() {
    // 为每个基本块分配索引
    numBlocks = 0;
    for (auto& block_ptr : function->getBasicBlocks()) {
        blockIndexMap[block_ptr.get()] = numBlocks++;
    }
    
    // 初始化位向量大小
    domBitVectors.resize(numBlocks);
}

void DominatorTree::convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, 
                                        std::vector<bool>& bitVector) {
    bitVector.assign(numBlocks, false);
    for (auto block : domSet) {
        if (blockIndexMap.count(block)) {
            bitVector[blockIndexMap[block]] = true;
        }
    }
}

void DominatorTree::convertBitVectorToSet(const std::vector<bool>& bitVector,
                                        std::set<sysy::BasicBlock*>& domSet) {
    domSet.clear();
    for (size_t i = 0; i < numBlocks; ++i) {
        if (bitVector[i]) {
            for (auto& pair : blockIndexMap) {
                if (pair.second == i) {
                    domSet.insert(pair.first);
                    break;
                }
            }
        }
    }
}

void DominatorTree::intersectBitVectors(std::vector<bool>& result,
                                      const std::vector<bool>& v1,
                                      const std::vector<bool>& v2) {
    result.resize(numBlocks);
    for (size_t i = 0; i < numBlocks; ++i) {
        result[i] = v1[i] && v2[i];
    }
}

void DominatorTree::computeDominance() {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    // 1. 初始化位向量
    initializeBitVectors();
    
    // 2. 计算逆后序遍历
    vector<sysy::BasicBlock*> reversePostOrder;
    computeReversePostOrder(entry, reversePostOrder);
    
    // 3. 初始化支配者集合和对应的位向量
    std::vector<std::vector<bool>> localDomBitVectors(numBlocks, std::vector<bool>(numBlocks, false));
    
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        size_t blockIdx = blockIndexMap[block];
        
        if (block == entry) {
            localDomBitVectors[blockIdx][blockIdx] = true;
            doms[block].insert(block);
        } else {
            std::fill(localDomBitVectors[blockIdx].begin(), localDomBitVectors[blockIdx].end(), true);
            for (auto& b_ptr : function->getBasicBlocks()) {
                doms[block].insert(b_ptr.get());
            }
        }
    }
    
    // 4. 使用位向量计算支配者
    bool changed = true;
    std::vector<bool> tempBitVector(numBlocks);
    
    while (changed) {
        changed = false;
        for (auto block : reversePostOrder) {
            if (block == entry) continue;
            
            size_t blockIdx = blockIndexMap[block];
            std::vector<bool> newDomBits(numBlocks, true);
            bool firstPred = true;
            
            for (auto pred : block->getPredecessors()) {
                size_t predIdx = blockIndexMap[pred];
                if (firstPred) {
                    newDomBits = localDomBitVectors[predIdx];
                    firstPred = false;
                } else {
                    intersectBitVectors(tempBitVector, newDomBits, localDomBitVectors[predIdx]);
                    newDomBits = tempBitVector;
                }
            }
            
            // 将当前块加入其支配者集合
            newDomBits[blockIdx] = true;
            
            // 检查是否有变化
            if (newDomBits != localDomBitVectors[blockIdx]) {
                localDomBitVectors[blockIdx] = newDomBits;
                convertBitVectorToSet(newDomBits, doms[block]);
                changed = true;
            }
        }
    }
    
    // 5. 计算直接支配者
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block == entry) {
            idom[block] = nullptr;
            continue;
        }
        // 直接支配者 = 支配者集合（去掉自身）中编号最大的那个
        sysy::BasicBlock* idomCandidate = nullptr;
        int maxIdx = -1;
        for (auto dom_node : doms[block]) {
            if (dom_node == block) continue;
            int idx = blockIndexMap[dom_node];
            if (idx > maxIdx) {
                maxIdx = idx;
                idomCandidate = dom_node;
            }
        }
        idom[block] = idomCandidate;
    }
    
    // 6. 构建children映射
    children.clear();
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block != entry && idom.find(block) != idom.end() && idom[block]) {
            children[idom[block]].push_back(block);
        }
    }
}

void DominatorTree::computeReversePostOrder(sysy::BasicBlock* entry, vector<sysy::BasicBlock*>& order) {
    order.clear();
    set<sysy::BasicBlock*> visited;
    stack<pair<sysy::BasicBlock*, bool>> s; 
    
    s.push({entry, false});
    while (!s.empty()) {
        auto [block, isPostOrder] = s.top();
        s.pop();
        
        if (isPostOrder) {
            order.push_back(block);
            continue;
        }
        
        if (visited.insert(block).second) {
            s.push({block, true}); 
            auto successors = block->getSuccessors();
            for (auto it = successors.rbegin(); it != successors.rend(); ++it) {
                s.push({*it, false});
            }
        }
    }
}

sysy::BasicBlock* DominatorTree::intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2) {
    if (!b1) return b2;
    if (!b2) return b1;
    
    while (b1 != b2) {
        if (doms[b1].size() < doms[b2].size()) {
            swap(b1, b2);
        }
        b1 = idom[b1];
        if (!b1) return b2;
    }
    return b1;
}

void DominatorTree::computeDominanceFrontier() {
    dominanceFrontier.clear();
    
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* bb = block_ptr.get();
        
        if (bb->getPredecessors().size() < 2) {
            continue;
        }
        
        for (auto pred : bb->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
            
            while (runner != idom[bb] && runner != function->getEntryBlock()) {
                dominanceFrontier[runner].insert(bb);
                
                auto it = idom.find(runner);
                if (it == idom.end() || !it->second) {
                    break;
                }
                runner = it->second;
            }
        }
    }
}

void DominatorTree::getDominanceOrder(vector<BasicBlock*>& order) {
    order.clear();
    queue<BasicBlock*> q;
    set<BasicBlock*> visited;
    
    q.push(function->getEntryBlock());
    while (!q.empty()) {
        auto block = q.front();
        q.pop();
        
        if (visited.insert(block).second) {
            order.push_back(block);
            for (auto child : getChildren(block)) {
                q.push(child);
            }
        }
    }
}

void DominatorTree::getDominanceOrderDFS(std::vector<sysy::BasicBlock*>& order) {
    order.clear();
    if (!function || !function->getEntryBlock()) return;
    std::stack<sysy::BasicBlock*> s;
    std::set<sysy::BasicBlock*> visited;
    s.push(function->getEntryBlock());
    visited.insert(function->getEntryBlock());
    while (!s.empty()) {
        auto block = s.top();
        s.pop();
        order.push_back(block);
        const auto& childrenList = getChildren(block);
        std::vector<sysy::BasicBlock*> reverseChildren(childrenList.rbegin(), childrenList.rend());
        for (auto child : reverseChildren) {
            if (visited.insert(child).second) {
                s.push(child);
            }
        }
    }
}

const std::vector<sysy::BasicBlock*>& DominatorTree::getChildren(sysy::BasicBlock* block) const {
    static const std::vector<sysy::BasicBlock*> empty;
    auto it = children.find(block);
    if (it != children.end()) return it->second;
    return empty;
}

const std::set<sysy::BasicBlock*>& DominatorTree::getDominators(sysy::BasicBlock* block) const {
    static const std::set<sysy::BasicBlock*> empty;
    auto it = doms.find(block);
    if (it != doms.end()) return it->second;
    return empty;
}

void DominatorTree::build() {
    computeDominance();
    computeDominanceFrontier();
}

bool DominatorTree::dominates(sysy::BasicBlock* a, sysy::BasicBlock* b) {
    if (!a || !b) {
        return false;
    }
    auto it = doms.find(b);
    if (it == doms.end()) {
        return false;
    }
    return it->second.count(a);
}

const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& DominatorTree::getDominanceFrontier() const {
    return dominanceFrontier;
}

} // namespace IR 