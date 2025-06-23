#pragma once

#include "ir/IR.h"
#include <map>
#include <set>
#include <vector>
#include <stack>

namespace sysy {
class Function;
class BasicBlock;
}

namespace IRpass {

class DominatorTree {
public:
    DominatorTree(sysy::Function* func);
    void build();

    sysy::Function* getFunction() const { return function; }

    bool dominates(sysy::BasicBlock* a, sysy::BasicBlock* b);
    const std::vector<sysy::BasicBlock*>& getChildren(sysy::BasicBlock* block) const;
    const std::set<sysy::BasicBlock*>& getDominators(sysy::BasicBlock* block) const;
    const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& getDominanceFrontier() const;
    const std::map<sysy::BasicBlock*, sysy::BasicBlock*>& getIdom() const { return idom; }
    void getDominanceOrder(std::vector<sysy::BasicBlock*>& order);
    void getDominanceOrderDFS(std::vector<sysy::BasicBlock*>& order);

private:
    void computeDominance();
    void computeDominanceFrontier();
    void computeReversePostOrder(sysy::BasicBlock* entry, std::vector<sysy::BasicBlock*>& order);
    sysy::BasicBlock* intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2);
    
    // For bitvector implementation
    void initializeBitVectors();
    void convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, std::vector<bool>& bitVector);
    void convertBitVectorToSet(const std::vector<bool>& bitVector, std::set<sysy::BasicBlock*>& domSet);
    void intersectBitVectors(std::vector<bool>& result, const std::vector<bool>& v1, const std::vector<bool>& v2);

private:
    sysy::Function* function;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> doms;
    std::map<sysy::BasicBlock*, sysy::BasicBlock*> idom;
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> children;
    std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> dominanceFrontier;
    
    // For bitvector implementation
    std::map<sysy::BasicBlock*, size_t> blockIndexMap;
    size_t numBlocks;
    std::vector<std::vector<bool>> domBitVectors; // Renamed from dominanceBitVector for clarity
};

} // namespace IR 