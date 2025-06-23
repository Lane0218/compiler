// IRPassInfo.h
#pragma once
#include <map>
#include <memory>
#include "ir/IR.h"

namespace IRpass {

// 向前声明，避免不必要的头文件依赖
class DominatorTree;
//class PostDominatorTree;
class LoopInfo;
//class CallGraph;
//class IndVarInfo;
//class SideEffectInfo;
//class DependenceInfo;

/**
 * @brief IR分析信息管理器
 * 
 * 这是一个有状态的缓存区，负责持有、管理和提供
 * 针对某一个特定IR模块（Module）的各种分析结果（如支配树、循环信息等）。
 * 它的生命周期应与一个优化过程绑定。
 */
class IRPassInfoManager {
public:
    /**
     * @brief 构造函数
     * @param module 需要进行分析的IR模块
     */
    IRPassInfoManager(sysy::Module* module);
    ~IRPassInfoManager();

    /**
     * @brief 初始化所有分析遍
     * 
     * 遍历模块中的所有函数，为它们创建相应的分析数据结构。
     */
    void initialize();

    /**
     * @brief 获取指定函数的支配树
     * @param f 目标函数
     * @return 支配树的指针，如果不存在则返回nullptr
     */
    DominatorTree* getDomTree(sysy::Function* f) const;
    
    /**
     * @brief 获取指定函数的循环信息
     * @param f 目标函数
     * @return 循环信息的指针，如果不存在则返回nullptr
     */
    LoopInfo* getLoopInfo(sysy::Function* f) const;
    //PostDominatorTree* getPDomTree(sysy::Function* f) const;
    //CallGraph* getCallGraph() const;
    //IndVarInfo* getIndVarInfo(sysy::Function* f) const;
    //SideEffectInfo* getSideEffectInfo() const;
    //DependenceInfo* getDependenceInfo(sysy::Function* f) const;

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
};

} // namespace IRpass