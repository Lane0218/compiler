// IRPassInfo.h
#pragma once
#include <map>
#include <memory>
#include <set>
#include <vector>
#include <unordered_map>
#include "ir/IR.h"
#include "ir/analysis/DominatorTree.h"
//#include "ir/analysis/PostDominatorTree.h"
#include "ir/analysis/LoopAnalysis.h"
//#include "ir/analysis/CallGraph.h"
//#include "ir/analysis/IndVarInfo.h"
//#include "ir/analysis/SideEffectInfo.h"
//#include "ir/analysis/DependenceInfo.h"

namespace IRpass {

// 向前声明，避免不必要的头文件依赖
class DominatorTree;
//class PostDominatorTree;
class LoopInfo;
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
struct Loop {
    sysy::BasicBlock* header;
    std::set<sysy::BasicBlock*> blocks;
    std::set<sysy::BasicBlock*> exits;
    std::set<sysy::BasicBlock*> latches;
};

// 循环分析信息
class LoopInfo : public FunctionAnalysisInfo {
protected:
    std::vector<Loop*> mLoops;
    std::unordered_map<sysy::BasicBlock*, Loop*> mHeader2Loop;
    std::unordered_map<sysy::BasicBlock*, int> mLoopLevel;

public:
    LoopInfo(sysy::Function* func) : FunctionAnalysisInfo(func) {}
    
    auto& loops() { return mLoops; }
    Loop* head2loop(sysy::BasicBlock* bb) {
        auto it = mHeader2Loop.find(bb);
        return it != mHeader2Loop.end() ? it->second : nullptr;
    }
    void setHead2loop(sysy::BasicBlock* bb, Loop* lp) { mHeader2Loop[bb] = lp; }
    int looplevel(sysy::BasicBlock* bb) { return mLoopLevel[bb]; }
    void setLooplevel(sysy::BasicBlock* bb, int lv) { mLoopLevel[bb] = lv; }
    bool isHeader(sysy::BasicBlock* bb) { return mHeader2Loop.count(bb); }
    
    void clear() override {
        mLoops.clear();
        mHeader2Loop.clear();
        mLoopLevel.clear();
        setValid(false);
    }
    
protected:
    void performAnalysis() override;
};

// 支配树分析信息
class DomTreeInfo : public FunctionAnalysisInfo {
protected:
    std::unordered_map<sysy::BasicBlock*, sysy::BasicBlock*> mIDom;
    std::unordered_map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> mDomTree;
    std::unordered_map<sysy::BasicBlock*, int> mDomLevel;
    std::unordered_map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> mChildren;
    std::unordered_map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>> mDominanceFrontier;

public:
    DomTreeInfo(sysy::Function* func) : FunctionAnalysisInfo(func) {}
    
    sysy::BasicBlock* idom(sysy::BasicBlock* bb) { return mIDom[bb]; }
    void setIDom(sysy::BasicBlock* bb, sysy::BasicBlock* idbb) { mIDom[bb] = idbb; }
    int domlevel(sysy::BasicBlock* bb) { return mDomLevel[bb]; }
    void setDomlevel(sysy::BasicBlock* bb, int lv) { mDomLevel[bb] = lv; }
    bool dominates(sysy::BasicBlock* a, sysy::BasicBlock* b) {
        auto it = mDomTree.find(a);
        return it != mDomTree.end() && it->second.count(b);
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
        mDomTree.clear();
        mDomLevel.clear();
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
    
    // Module 级别的分析
    CallGraphInfo* getCallGraph();
    SideEffectInfo* getSideEffectInfo();
    
    // 管理接口
    void refresh(sysy::Function* f);
    void refresh();
    void clear();
    bool isValid(sysy::Function* f);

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
    std::unique_ptr<CallGraphInfo> mCallGraph;
    std::unique_ptr<SideEffectInfo> mSideEffectInfo;
    
    // 内部构建方法
    void buildLoopInfo(sysy::Function* f);
    void buildDomTreeInfo(sysy::Function* f);
    void buildCallGraph();
    void buildSideEffectInfo();
};

} // namespace IRpass