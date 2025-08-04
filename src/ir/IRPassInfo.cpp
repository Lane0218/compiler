#include "IRPassInfo.h"
#include "analysis/DominatorTree.h"
#include "analysis/LoopAnalysis.h"
#include "utils/Debug.h"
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
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "CallGraph analysis not implemented yet");
}

// SideEffectInfo 实现
void SideEffectInfo::performAnalysis() {
    if (!passUnit) return;
    
    // 这里需要实现副作用分析逻辑
    // 暂时留空，等待 SideEffectAnalysis 实现
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "SideEffect analysis not implemented yet");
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
        // 确保支配树信息存在
        auto* domInfo = getDomTreeInfo(f);
        mLoopInfo[f] = std::make_unique<LoopInfo>(f, domInfo);
        it = mLoopInfo.find(f);
        // 首次创建时进行分析
        it->second->refresh();
    }
    // 移除自动刷新，改为手动控制
    // if (!it->second->getValid()) {
    //     it->second->refresh();
    // }

    return it->second.get();
}

DomTreeInfo* IRPassInfoManager::getDomTreeInfo(sysy::Function* f) {
    auto it = mDomTreeInfo.find(f);
    if (it == mDomTreeInfo.end()) {
        mDomTreeInfo[f] = std::make_unique<DomTreeInfo>(f);
        it = mDomTreeInfo.find(f);
        // 首次创建时进行分析
        it->second->refresh();
    }
    // 移除自动刷新，改为手动控制
    // if (!it->second->getValid()) {
    //     it->second->refresh();
    // }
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
    std::cout << "[IRPassInfo] 手动刷新函数 " << f->getName() << " 的分析结果" << std::endl;

    auto domIt = mDomTreeInfo.find(f);
    if (domIt != mDomTreeInfo.end()) {
        domIt->second->clear();
        domIt->second->refresh();
        std::cout << "[IRPassInfo] 刷新支配树分析完成" << std::endl;
    }

    auto loopIt = mLoopInfo.find(f);
    if (loopIt != mLoopInfo.end()) {
        loopIt->second->clear();
        loopIt->second->refresh();
        std::cout << "[IRPassInfo] 刷新循环分析完成" << std::endl;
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

void IRPassInfoManager::ensureFresh(sysy::Function* f) {
    if (!isValid(f)) {
        std::cout << "[IRPassInfo] 分析结果过期，刷新函数 " << f->getName() << " 的分析结果" << std::endl;
        refresh(f);
    }
}

void IRPassInfoManager::markStale(sysy::Function* f) {
    std::cout << "[IRPassInfo] 标记函数 " << f->getName() << " 的分析结果为过期" << std::endl;

    auto domIt = mDomTreeInfo.find(f);
    if (domIt != mDomTreeInfo.end()) {
        domIt->second->setValid(false);
    }

    auto loopIt = mLoopInfo.find(f);
    if (loopIt != mLoopInfo.end()) {
        loopIt->second->setValid(false);
    }
}





} // namespace IRpass