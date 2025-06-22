#pragma once

#include "ir/IR.h"
#include "ir/analysis/DominatorTree.h"
#include <set>
#include <vector>
#include <queue>
#include <unordered_map>

namespace IRpass {

// 独立的Loop类定义
class Loop {
public:
    sysy::BasicBlock* header;
    sysy::Function* parent;
    Loop* parentLoop;
    std::set<sysy::BasicBlock*> blocks;
    std::set<sysy::BasicBlock*> exits;
    std::set<sysy::BasicBlock*> latches;
    std::set<Loop*> subLoops;
    
    Loop(sysy::BasicBlock* h, sysy::Function* f) 
        : header(h), parent(f), parentLoop(nullptr) {}
    
    void setParent(Loop* p) { parentLoop = p; }
    Loop* getParent() const { return parentLoop; }
    
    // 访问器方法
    const std::set<sysy::BasicBlock*>& getBlocks() const { return blocks; }
    const std::set<sysy::BasicBlock*>& getExits() const { return exits; }
    const std::set<sysy::BasicBlock*>& getLatches() const { return latches; }
    const std::set<Loop*>& getSubLoops() const { return subLoops; }
    
    // 修改器方法
    std::set<sysy::BasicBlock*>& getBlocks() { return blocks; }
    std::set<sysy::BasicBlock*>& getExits() { return exits; }
    std::set<sysy::BasicBlock*>& getLatches() { return latches; }
    std::set<Loop*>& getSubLoops() { return subLoops; }
};

// 循环信息上下文
class LoopInfo {
public:
    std::vector<Loop*> loops;
    std::unordered_map<sysy::BasicBlock*, Loop*> headToLoop;
    std::unordered_map<sysy::BasicBlock*, int> loopLevel;
    
    void clearAll() {
        loops.clear();
        headToLoop.clear();
        loopLevel.clear();
    }
    
    void setLooplevel(sysy::BasicBlock* bb, int level) {
        loopLevel[bb] = level;
    }
    
    int getLooplevel(sysy::BasicBlock* bb) const {
        auto it = loopLevel.find(bb);
        return it != loopLevel.end() ? it->second : 0;
    }
    
    Loop* getHead2loop(sysy::BasicBlock* header) const {
        auto it = headToLoop.find(header);
        return it != headToLoop.end() ? it->second : nullptr;
    }
    
    void setHead2loop(sysy::BasicBlock* header, Loop* loop) {
        headToLoop[header] = loop;
    }
    
    bool isHeader(sysy::BasicBlock* bb) const {
        return headToLoop.find(bb) != headToLoop.end();
    }
    
    const std::vector<Loop*>& getLoops() const { return loops; }
    std::vector<Loop*>& getLoops() { return loops; }
};

// 循环分析上下文
class LoopAnalysisContext {
private:
    IRpass::DominatorTree* domctx;
    LoopInfo* lpctx;
    
public:
    void run(sysy::Function* func, IRpass::DominatorTree* domTree, LoopInfo* loopInfo);
    void addLoopBlocks(sysy::Function* func, sysy::BasicBlock* header, sysy::BasicBlock* tail);
    void loopGetExits(Loop* plp);
};

class LoopAnalysis {
public:
    // 循环信息结构（保持向后兼容）
    struct Loop {
        sysy::BasicBlock* header;           // 循环头
        std::set<sysy::BasicBlock*> blocks; // 循环中的所有块
        std::set<sysy::BasicBlock*> exits;  // 循环出口块
        std::set<sysy::BasicBlock*> latches; // 循环latch块
    };

private:
    sysy::Function* function;
    IRpass::DominatorTree* domTree;
    std::vector<Loop> loops;

public:
    LoopAnalysis(sysy::Function* func, IRpass::DominatorTree* dt);
    ~LoopAnalysis() = default;

    // 构建循环分析
    void build();
    void analyze(); // 兼容性接口，等同于build()

    // 循环检测方法
    bool isLoopHeader(sysy::BasicBlock* block);
    bool isLoopLatch(sysy::BasicBlock* block);
    bool isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header);
    bool isLoopExitBlock(sysy::BasicBlock* exitBlock);

    // 获取循环信息
    std::set<sysy::BasicBlock*> getLoopBlocks(sysy::BasicBlock* header);
    std::vector<sysy::BasicBlock*> getLoopHeadersForExit(sysy::BasicBlock* exitBlock);
    const std::vector<Loop>& getLoops() const { return loops; }

    // 查找循环头中变量的当前值
    sysy::Value* findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca);

private:
    // 私有辅助方法
    void collectLoops();
    void analyzeLoopStructure(Loop& loop);
};

// 为了向后兼容，保留LoopInfo类
class LoopInfoLegacy {
public:
    struct Loop {
        sysy::BasicBlock* header;
        std::set<sysy::BasicBlock*> blocks;
    };
    
    explicit LoopInfoLegacy(sysy::Function* func);
    void analyze();
    const std::vector<Loop>& getLoops() const { return loops; }
    
private:
    sysy::Function* function;
    std::vector<Loop> loops;
};

// 循环信息检查类
class LoopInfoCheck {
public:
    static void run(sysy::Function* func, LoopInfo* loopInfo);
};

} // namespace IRpass 