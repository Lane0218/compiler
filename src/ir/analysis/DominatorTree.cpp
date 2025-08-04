#include "analysis/DominatorTree.h"
#include <queue>
#include <stack>
#include <set>
#include <map>
#include <vector>
#include <algorithm>
#include <iostream>
#include <unordered_map>
#include <functional>

using namespace sysy;

namespace IRpass {

void DominatorTree::analyze(sysy::Function* func, DomTreeInfo* domInfo) {
    if (!func || !domInfo) return;
    //DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "computeDominance function ptr: " + std::to_string(func));
    //DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "computeDominance domTreeInfo ptr: " + std::to_string(domInfo));
    computeDominance(func, domInfo);
    computeDominanceFrontier(func, domInfo);
}

/*
void DominatorTree::computeDominance(sysy::Function* func, DomTreeInfo* domInfo) {
    auto* entry = func->getEntryBlock();
    if (!entry) return;

    // 1. 分配索引
    std::map<sysy::BasicBlock*, size_t> blockIndexMap;
    size_t numBlocks = 0;
    for (auto& block_ptr : func->getBasicBlocks()) {
        blockIndexMap[block_ptr.get()] = numBlocks++;
    }
    std::vector<std::vector<bool>> domBitVectors(numBlocks, std::vector<bool>(numBlocks, false));

    // 2. 逆后序遍历
    std::vector<sysy::BasicBlock*> reversePostOrder;
    computeReversePostOrder(entry, reversePostOrder);

    // 3. 初始化支配者集合
    for (auto& block_ptr : func->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        size_t blockIdx = blockIndexMap[block];
        if (block == entry) {
            domBitVectors[blockIdx][blockIdx] = true;
            domInfo->mIDom[block] = nullptr;
        } else {
            std::fill(domBitVectors[blockIdx].begin(), domBitVectors[blockIdx].end(), true);
        }
    }

    // 4. 迭代计算支配者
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
                    newDomBits = domBitVectors[predIdx];
                    firstPred = false;
                } else {
                    intersectBitVectors(tempBitVector, newDomBits, domBitVectors[predIdx], numBlocks);
                    newDomBits = tempBitVector;
                }
            }
            newDomBits[blockIdx] = true;
            if (newDomBits != domBitVectors[blockIdx]) {
                domBitVectors[blockIdx] = newDomBits;
                changed = true;
            }
        }
    }

    // 5. 写入 DomTreeInfo
    domInfo->clear();
    for (auto& block_ptr : func->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        size_t blockIdx = blockIndexMap[block];
        std::set<sysy::BasicBlock*> domSet;
        convertBitVectorToSet(domBitVectors[blockIdx], domSet, blockIndexMap, numBlocks);
        // 计算直接支配者
        sysy::BasicBlock* idom = nullptr;
        int maxIdx = -1;
        for (auto dom_node : domSet) {
            if (dom_node == block) continue;
            int idx = blockIndexMap[dom_node];
            if (idx > maxIdx) {
                maxIdx = idx;
                idom = dom_node;
            }
        }
        domInfo->mIDom[block] = idom;
        // 记录支配树结构
        if (idom) {
            auto& children = domInfo->mChildren[idom];
            children.push_back(block);
        }
        domInfo->mDominators[block] = domSet;
    }
    
}

*/
void DominatorTree::computeDominance(sysy::Function* func, DomTreeInfo* domInfo) {
    auto* entry = func->getEntryBlock();
    if (!entry) return;

    // 1. 初始化索引映射和数据结构
    std::vector<sysy::BasicBlock*> blocks;
    std::unordered_map<sysy::BasicBlock*, size_t> dfn;
    std::unordered_map<size_t, sysy::BasicBlock*> id2block;
    std::unordered_map<sysy::BasicBlock*, sysy::BasicBlock*> parent, semi, idom, ancestor, label;
    std::vector<std::vector<sysy::BasicBlock*>> bucket;
    size_t N = 0;

    // 2. DFS 遍历构建 DFS 树
    std::function<void(sysy::BasicBlock*)> dfs = [&](sysy::BasicBlock* u) {
        dfn[u] = N;
        id2block[N] = u;
        label[u] = u;
        semi[u] = u;
        blocks.push_back(u);
        N++;
        for (auto v : u->getSuccessors()) {
            if (dfn.find(v) == dfn.end()) {
                parent[v] = u;
                dfs(v);
            }
        }
    };
    dfs(entry);
    bucket.resize(N);

    // 3. 并查集辅助函数
    std::function<void(sysy::BasicBlock*)> compress = [&](sysy::BasicBlock* v) {
        if (ancestor.find(v) != ancestor.end() && ancestor.find(ancestor[v]) != ancestor.end()) {
            sysy::BasicBlock* av = ancestor[v];
            if (ancestor.find(av) != ancestor.end() && ancestor[av]) {
                compress(av);
                if (dfn[semi[label[av]]] < dfn[semi[label[v]]])
                    label[v] = label[av];
                ancestor[v] = ancestor[av];
            }
        }
    };
    auto eval = [&](sysy::BasicBlock* v) -> sysy::BasicBlock* {
        if (!ancestor[v]) return label[v];
        compress(v);
        return dfn[semi[label[ancestor[v]]]] < dfn[semi[label[v]]] ? label[ancestor[v]] : label[v];
    };

    // 4. 逆DFS序处理半支配点
    for (int i = N - 1; i >= 1; --i) {
        auto w = blocks[i];
        for (auto v : w->getPredecessors()) {
            if (dfn.find(v) == dfn.end()) continue; // 跳过不可达
            sysy::BasicBlock* u = eval(v);
            if (dfn[semi[u]] < dfn[semi[w]])
                semi[w] = semi[u];
        }
        bucket[dfn[semi[w]]].push_back(w);
        ancestor[w] = parent[w];
        for (auto v : bucket[dfn[parent[w]]]) {
            sysy::BasicBlock* u = eval(v);
            idom[v] = (semi[u] == semi[v]) ? parent[w] : u;
        }
        bucket[dfn[parent[w]]].clear();
    }
    // 5. 修正直接支配点
    for (size_t i = 1; i < N; ++i) {
        auto w = blocks[i];
        if (idom[w] != semi[w])
            idom[w] = idom[idom[w]];
    }
    idom[entry] = nullptr;

    // 6. 构建支配树结构和支配者集合
    domInfo->clear();
    for (size_t i = 0; i < N; ++i) {
        auto block = blocks[i];
        domInfo->mIDom[block] = idom[block];
        if (idom[block])
            domInfo->mChildren[idom[block]].push_back(block);
    }
    
    // 7. 计算完整的支配者集合
    for (size_t i = 0; i < N; ++i) {
        auto block = blocks[i];
        std::set<sysy::BasicBlock*> domSet;
        domSet.insert(block); // 每个块支配自己
        
        // 从直接支配者开始，向上遍历支配树
        sysy::BasicBlock* current = idom[block];
        while (current) {
            domSet.insert(current);
            current = idom[current];
        }
        
        domInfo->mDominators[block] = domSet;
    }
}

void DominatorTree::computeDominanceFrontier(sysy::Function* func, DomTreeInfo* domInfo) {
    domInfo->mDominanceFrontier.clear(); // 只清空边界，不要清空整个domInfo
    for (auto& block_ptr : func->getBasicBlocks()) {
        sysy::BasicBlock* bb = block_ptr.get();
        if (bb->getPredecessors().size() < 2) continue;
        for (auto pred : bb->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
            while (runner != domInfo->idom(bb) && runner != func->getEntryBlock()) {
                auto& df = domInfo->mDominanceFrontier[runner];
                df.insert(bb);
                runner = domInfo->idom(runner);
                if (!runner) break;
            }
        }
    }
}

void DominatorTree::computeReversePostOrder(sysy::BasicBlock* entry, std::vector<sysy::BasicBlock*>& order) {
    order.clear();
    std::set<sysy::BasicBlock*> visited;
    std::stack<std::pair<sysy::BasicBlock*, bool>> s;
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

sysy::BasicBlock* DominatorTree::intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2, DomTreeInfo* domInfo) {
    if (!b1) return b2;
    if (!b2) return b1;
    while (b1 != b2) {
        b1 = domInfo->idom(b1);
        b2 = domInfo->idom(b2);
        if (!b1 || !b2) break;
    }
    return b1;
}

void DominatorTree::initializeBitVectors(sysy::Function* func, DomTreeInfo* domInfo,
                              std::map<sysy::BasicBlock*, size_t>& blockIndexMap,
                              std::vector<std::vector<bool>>& domBitVectors, size_t& numBlocks) {
    numBlocks = 0;
    for (auto& block_ptr : func->getBasicBlocks()) {
        blockIndexMap[block_ptr.get()] = numBlocks++;
    }
    domBitVectors.resize(numBlocks);
}

void DominatorTree::convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, std::vector<bool>& bitVector,
                               const std::map<sysy::BasicBlock*, size_t>& blockIndexMap, size_t numBlocks) {
    bitVector.assign(numBlocks, false);
    for (auto block : domSet) {
        if (blockIndexMap.count(block)) {
            bitVector[blockIndexMap.at(block)] = true;
        }
    }
}

void DominatorTree::convertBitVectorToSet(const std::vector<bool>& bitVector, std::set<sysy::BasicBlock*>& domSet,
                               const std::map<sysy::BasicBlock*, size_t>& blockIndexMap, size_t numBlocks) {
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

void DominatorTree::intersectBitVectors(std::vector<bool>& result, const std::vector<bool>& v1, const std::vector<bool>& v2, size_t numBlocks) {
    result.resize(numBlocks);
    for (size_t i = 0; i < numBlocks; ++i) {
        result[i] = v1[i] && v2[i];
    }
}

} // namespace IRpass 