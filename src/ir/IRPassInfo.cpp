#include "ir/IRPassInfo.h"
#include "ir/analysis/DominatorTree.h"
#include "ir/analysis/LoopAnalysis.h"
#include <iostream>

namespace IRpass {



// DomTreeInfo 实现
void DomTreeInfo::performAnalysis() {
    if (!passUnit) return;
    
    DominatorTree analyzer;
    analyzer.analyze(passUnit, this);
    setValid(true);
}

// CallGraphInfo 实现
void CallGraphInfo::performAnalysis() {
    if (!passUnit) return;
    
    // 这里需要实现调用图分析逻辑
    // 暂时留空，等待 CallGraphAnalysis 实现
    std::cout << "CallGraph analysis not implemented yet" << std::endl;
}

// SideEffectInfo 实现
void SideEffectInfo::performAnalysis() {
    if (!passUnit) return;
    
    // 这里需要实现副作用分析逻辑
    // 暂时留空，等待 SideEffectAnalysis 实现
    std::cout << "SideEffect analysis not implemented yet" << std::endl;
}

void LoopInfo::performAnalysis() {
    if (!passUnit || !domTreeInfo_) return;
    LoopAnalysis analyzer;
    analyzer.analyze(passUnit, domTreeInfo_, this);
}

// IRPassInfoManager 实现
IRPassInfoManager::IRPassInfoManager(sysy::Module* module) : mModule(module) {
    initialize();
}

IRPassInfoManager::~IRPassInfoManager() = default;

void IRPassInfoManager::initialize() {
    // 创建 Module 级别的分析信息
    mCallGraph = std::make_unique<CallGraphInfo>(mModule);
    mSideEffectInfo = std::make_unique<SideEffectInfo>(mModule);
    
    // 为每个函数创建 Function 级别的分析信息
    // 注意：这里需要根据实际的 Module 接口来获取函数列表
    // 假设 Module 有 getFunctions() 方法返回函数列表
    if (mModule) {
        // 这里需要根据实际的 Module 接口调整
        for (auto& [name, func] : *(mModule->getFunctions())) {
            mDomTreeInfo[func] = std::make_unique<DomTreeInfo>(func);
            mLoopInfo[func] = std::make_unique<LoopInfo>(func, mDomTreeInfo[func].get());
            
        }
    }
}

LoopInfo* IRPassInfoManager::getLoopInfo(sysy::Function* f) {
    auto it = mLoopInfo.find(f);
    if (it == mLoopInfo.end()) {
        mLoopInfo[f] = std::make_unique<LoopInfo>(f, mDomTreeInfo[f].get());
        it = mLoopInfo.find(f);
    }
    if (!it->second->getValid()) {
        it->second->refresh();
    }
    
    return it->second.get();
}

DomTreeInfo* IRPassInfoManager::getDomTreeInfo(sysy::Function* f) {
    auto it = mDomTreeInfo.find(f);
    if (it == mDomTreeInfo.end()) {
        mDomTreeInfo[f] = std::make_unique<DomTreeInfo>(f);
        it = mDomTreeInfo.find(f);
    } 
    //std::cout << "[DEBUG][getDomTreeInfo] valid=" << it->second->getValid() << std::endl;
    if (!it->second->getValid()) {
        //std::cout << "[DEBUG][getDomTreeInfo] call refresh()" << std::endl;
        it->second->refresh();
    }
    return it->second.get();
}

CallGraphInfo* IRPassInfoManager::getCallGraph() {
    if (!mCallGraph->getValid()) {
        mCallGraph->refresh();
    }
    return mCallGraph.get();
}

SideEffectInfo* IRPassInfoManager::getSideEffectInfo() {
    if (!mSideEffectInfo->getValid()) {
        mSideEffectInfo->refresh();
    }
    return mSideEffectInfo.get();
}

void IRPassInfoManager::refresh(sysy::Function* f) {
    auto loopIt = mLoopInfo.find(f);
    if (loopIt != mLoopInfo.end()) {
        loopIt->second->clear();
        loopIt->second->refresh();
    }
    
    auto domIt = mDomTreeInfo.find(f);
    if (domIt != mDomTreeInfo.end()) {
        domIt->second->clear();
        domIt->second->refresh();
    }
}

void IRPassInfoManager::refresh() {
    // 刷新所有分析信息
    for (auto& [func, loopInfo] : mLoopInfo) {
        loopInfo->clear();
        loopInfo->refresh();
    }
    
    for (auto& [func, domInfo] : mDomTreeInfo) {
        domInfo->clear();
        domInfo->refresh();
    }
    
    mCallGraph->clear();
    mCallGraph->refresh();
    
    mSideEffectInfo->clear();
    mSideEffectInfo->refresh();
}

void IRPassInfoManager::clear() {
    for (auto& [func, loopInfo] : mLoopInfo) {
        loopInfo->clear();
    }
    
    for (auto& [func, domInfo] : mDomTreeInfo) {
        domInfo->clear();
    }
    
    mCallGraph->clear();
    mSideEffectInfo->clear();
}

bool IRPassInfoManager::isValid(sysy::Function* f) {
    auto loopIt = mLoopInfo.find(f);
    auto domIt = mDomTreeInfo.find(f);
    
    return (loopIt != mLoopInfo.end() && loopIt->second->getValid()) &&
           (domIt != mDomTreeInfo.end() && domIt->second->getValid());
}





} // namespace IRpass