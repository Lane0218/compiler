// IRPassInfo.h
#pragma once
#include <map>
#include <memory>
#include <set>
#include <vector>
#include <unordered_map>
#include "IR.h"
#include "analysis/DominatorTree.h"
//#include "analysis/PostDominatorTree.h"
#include "analysis/LoopAnalysis.h"
//#include "analysis/CallGraph.h"
//#include "analysis/IndVarInfo.h"
//#include "analysis/SideEffectInfo.h"
//#include "analysis/DependenceInfo.h"

namespace IRpass {

// 向前声明，避免不必要的头文件依赖
class DominatorTree;
//class PostDominatorTree;
class LoopInfo;
class ParallelizabilityInfo;
//class CallGraph;
//class IndVarInfo;
//class SideEffectInfo;
//class DependenceInfo;

// 模板基类：分析信息基类
template<typename PassUnit>
class AnalysisInfo {
protected:
    PassUnit* passUnit;
    bool isValid;

public:
    AnalysisInfo(PassUnit* unit, bool valid = false)
        : passUnit(unit), isValid(valid) {}
    
    void setValid(bool valid) { isValid = valid; }
    bool getValid() const { return isValid; }
    
    // 刷新分析结果
    void refresh() {
        if (!passUnit) return;
        performAnalysis();
        setValid(true);
    }
    
    virtual void clear() = 0;

protected:
    // 子类需要实现的具体的分析逻辑
    virtual void performAnalysis() = 0;
};

// 类型别名
using ModuleAnalysisInfo = AnalysisInfo<sysy::Module>;
using FunctionAnalysisInfo = AnalysisInfo<sysy::Function>;

// 循环信息结构（统一在这里定义）
class Loop {
public:
    sysy::BasicBlock* header;
    sysy::Function* parent;
    Loop* parentLoop;
    std::set<sysy::BasicBlock*> blocks;
    std::set<sysy::BasicBlock*> exits;
    std::set<sysy::BasicBlock*> latches;

    // 循环比较器：按循环嵌套深度排序（基本块数量少的循环嵌套更深，排在后面）
    struct LoopComparator {
        bool operator()(const Loop* a, const Loop* b) const {
            if (a->blocks.size() != b->blocks.size()) {
                return a->blocks.size() > b->blocks.size(); // 基本块多的排在前面（嵌套浅的）
            }
            return a < b; // 如果基本块数量相同，按指针地址排序保证唯一性
        }
    };

    std::set<Loop*, LoopComparator> subLoops;
    
    Loop() : header(nullptr), parent(nullptr), parentLoop(nullptr) {}
    Loop(sysy::BasicBlock* h, sysy::Function* f)
        : header(h), parent(f), parentLoop(nullptr) {}
    
    void setParent(Loop* p) { parentLoop = p; }
    Loop* getParent() const { return parentLoop; }
    
    // 访问器方法
    const std::set<sysy::BasicBlock*>& getBlocks() const { return blocks; }
    const std::set<sysy::BasicBlock*>& getExits() const { return exits; }
    const std::set<sysy::BasicBlock*>& getLatches() const { return latches; }
    const std::set<Loop*, LoopComparator>& getSubLoops() const { return subLoops; }

    // 修改器方法
    std::set<sysy::BasicBlock*>& getBlocks() { return blocks; }
    std::set<sysy::BasicBlock*>& getExits() { return exits; }
    std::set<sysy::BasicBlock*>& getLatches() { return latches; }
    std::set<Loop*, LoopComparator>& getSubLoops() { return subLoops; }
};

// 循环分析信息
class LoopInfo : public FunctionAnalysisInfo {
public:
    explicit LoopInfo(sysy::Function* func, DomTreeInfo* domTreeInfo = nullptr)
        : FunctionAnalysisInfo(func), domTreeInfo_(domTreeInfo) {}
    std::vector<Loop*> loops;
    std::unordered_map<sysy::BasicBlock*, Loop*> headToLoop;
    std::unordered_map<sysy::BasicBlock*, int> loopLevel;
    DomTreeInfo* domTreeInfo_ = nullptr;
    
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

    void clear() override {
        // 正确释放Loop对象的内存
        for (auto* loop : loops) {
            delete loop;
        }
        loops.clear();
        headToLoop.clear();
        loopLevel.clear();
        setValid(false);
    }

protected:
    void performAnalysis() override;
};

// 支配树分析信息
class DomTreeInfo : public FunctionAnalysisInfo {
public:
    std::unordered_map<sysy::BasicBlock*, sysy::BasicBlock*> mIDom;
    std::unordered_map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> mDominators;
    std::unordered_map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> mChildren;
    std::unordered_map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> mDominanceFrontier;
    DomTreeInfo(sysy::Function* func) : FunctionAnalysisInfo(func) {}
    sysy::BasicBlock* idom(sysy::BasicBlock* bb) const {
        auto it = mIDom.find(bb);
        return it != mIDom.end() ? it->second : nullptr;
    }
    const std::set<sysy::BasicBlock*>& getDominators(sysy::BasicBlock* bb) const {
        static std::set<sysy::BasicBlock*> empty;
        auto it = mDominators.find(bb);
        return it != mDominators.end() ? it->second : empty;
    }
    const std::vector<sysy::BasicBlock*>& getChildren(sysy::BasicBlock* bb) const {
        static std::vector<sysy::BasicBlock*> empty;
        auto it = mChildren.find(bb);
        return it != mChildren.end() ? it->second : empty;
    }
    const std::set<sysy::BasicBlock*>& getDominanceFrontier(sysy::BasicBlock* bb) const {
        static std::set<sysy::BasicBlock*> empty;
        auto it = mDominanceFrontier.find(bb);
        return it != mDominanceFrontier.end() ? it->second : empty;
    }
    void clear() override {
        mIDom.clear();
        mDominators.clear();
        mChildren.clear();
        mDominanceFrontier.clear();
        setValid(false);
    }
protected:
    void performAnalysis() override;
};

// 调用图分析信息
class CallGraphInfo : public ModuleAnalysisInfo {
protected:
    std::unordered_map<sysy::Function*, std::set<sysy::Function*>> mCallees;
    std::unordered_map<sysy::Function*, std::set<sysy::Function*>> mCallers;

public:
    CallGraphInfo(sysy::Module* module) : ModuleAnalysisInfo(module) {}
    
    auto& callees(sysy::Function* func) { return mCallees[func]; }
    auto& callers(sysy::Function* func) { return mCallers[func]; }
    
    void clear() override {
        mCallees.clear();
        mCallers.clear();
        setValid(false);
    }
    
protected:
    void performAnalysis() override;
};

// 副作用分析信息
class SideEffectInfo : public ModuleAnalysisInfo {
protected:
    std::unordered_map<sysy::Function*, bool> mHasSideEffects;

public:
    SideEffectInfo(sysy::Module* module) : ModuleAnalysisInfo(module) {}
    
    bool hasSideEffect(sysy::Function* f) { return mHasSideEffects[f]; }
    void setHasSideEffect(sysy::Function* f, bool b) { mHasSideEffects[f] = b; }
    
    void clear() override {
        mHasSideEffects.clear();
        setValid(false);
    }
    
protected:
    void performAnalysis() override;
};

// 统一的 Pass 信息管理器
class IRPassInfoManager {
public:
    /**
     * @brief 构造函数
     * @param module 需要进行分析的IR模块
     */
    IRPassInfoManager(sysy::Module* module);
    ~IRPassInfoManager();

    void initialize();

    // Function 级别的分析
    LoopInfo* getLoopInfo(sysy::Function* f);
    DomTreeInfo* getDomTreeInfo(sysy::Function* f);
    ParallelizabilityInfo* getParallelizabilityInfo(sysy::Function* f);
    
    // Module 级别的分析
    CallGraphInfo* getCallGraph();
    SideEffectInfo* getSideEffectInfo();
    
    // 管理接口
    void refresh(sysy::Function* f);
    void refresh();
    void clear();
    bool isValid(sysy::Function* f);

    // 确保分析结果是最新的（如果无效则刷新）
    void ensureFresh(sysy::Function* f);

    // 标记分析结果需要刷新（在CFG修改后调用）
    void markStale(sysy::Function* f);

    sysy::Module* getModule() const { return mModule; }

private:
    // 持有指向IR模块的指针，这是所有分析的上下文
    sysy::Module* mModule;
    //std::unique_ptr<CallGraph> mCallGraph;
    //std::unique_ptr<SideEffectInfo> mSideEffectInfo;
    std::map<sysy::Function*, std::unique_ptr<DominatorTree>> mDomTree;
    //std::map<sysy::Function*, std::unique_ptr<PostDominatorTree>> mPDomTree;
    std::map<sysy::Function*, std::unique_ptr<LoopInfo>> mLoopInfo;
    //std::map<sysy::Function*, std::unique_ptr<IndVarInfo>> mIndVarInfo;
    //std::map<sysy::Function*, std::unique_ptr<DependenceInfo>> mDepInfo;
    std::map<sysy::Function*, std::unique_ptr<DomTreeInfo>> mDomTreeInfo;
    std::map<sysy::Function*, std::unique_ptr<ParallelizabilityInfo>> mParallelizabilityInfo;
    std::unique_ptr<CallGraphInfo> mCallGraph;
    std::unique_ptr<SideEffectInfo> mSideEffectInfo;
    
    // 内部构建方法
    void buildLoopInfo(sysy::Function* f);
    void buildDomTreeInfo(sysy::Function* f);
    void buildParallelizabilityInfo(sysy::Function* f);
    void buildCallGraph();
    void buildSideEffectInfo();
};

} // namespace IRpass