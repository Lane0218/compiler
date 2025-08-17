#pragma once

#include "ir/IR.h"
#include "ir/IRPassInfo.h"
#include <map>
#include <set>
#include <vector>
#include <stack>

namespace sysy {
class Function;
class BasicBlock;
}

namespace IRpass {
class DomTreeInfo;

// 支配树分析器（只做分析，不持有数据）
class DominatorTree {
public:
    DominatorTree() = default;
    ~DominatorTree() = default;

    // 分析接口：分析结果写入 DomTreeInfo
    void analyze(sysy::Function* func, DomTreeInfo* domInfo);
    
    // 兼容性接口：构建并返回 DomTreeInfo
    DomTreeInfo* build(sysy::Function* func);

private:
    // 核心分析算法
    void computeDominance(sysy::Function* func, DomTreeInfo* domInfo);
    void computeDominanceFrontier(sysy::Function* func, DomTreeInfo* domInfo);
    void computeReversePostOrder(sysy::BasicBlock* entry, std::vector<sysy::BasicBlock*>& order);
    sysy::BasicBlock* intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2, DomTreeInfo* domInfo);
    
    // For bitvector implementation
    void initializeBitVectors(sysy::Function* func, DomTreeInfo* domInfo,
                              std::map<sysy::BasicBlock*, size_t>& blockIndexMap,
                              std::vector<std::vector<bool>>& domBitVectors, size_t& numBlocks);
    void convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, std::vector<bool>& bitVector,
                               const std::map<sysy::BasicBlock*, size_t>& blockIndexMap, size_t numBlocks);
    void convertBitVectorToSet(const std::vector<bool>& bitVector, std::set<sysy::BasicBlock*>& domSet,
                               const std::map<sysy::BasicBlock*, size_t>& blockIndexMap, size_t numBlocks);
    void intersectBitVectors(std::vector<bool>& result, const std::vector<bool>& v1, const std::vector<bool>& v2, size_t numBlocks);
};

} // namespace IRpass 