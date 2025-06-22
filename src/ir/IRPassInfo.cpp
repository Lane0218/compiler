#include "ir/IRPassInfo.h"
#include "ir/analysis/DominatorTree.h"
//#include "ir/analysis/PostDominatorTree.h"
#include "ir/analysis/LoopInfo.h"
//#include "ir/analysis/CallGraph.h"
//#include "ir/analysis/IndVarInfo.h"
//#include "ir/analysis/SideEffectInfo.h"
//#include "ir/analysis/DependenceInfo.h"

namespace IRpass {

IRPassInfoManager::IRPassInfoManager(sysy::Module* module) : mModule(module) {}
IRPassInfoManager::~IRPassInfoManager() = default;

void IRPassInfoManager::initialize() {
    
    for (auto& [name, func] : *mModule->getFunctions())
    {
      
        if (func->getBasicBlocks().empty()) continue;
        mDomTree[func] = std::make_unique<DominatorTree>(func);
        //mPDomTree[func] = std::make_unique<PDomTree>(func);
        mLoopInfo[func] = std::make_unique<LoopInfo>(mDomTree.at(func).get());
        //mIndVarInfo[func] = std::make_unique<IndVarInfo>(func);
        //mDepInfo[func] = std::make_unique<DependenceInfo>(func);
    }
}

DominatorTree* IRPassInfoManager::getDomTree(sysy::Function* f) const {
    auto it = mDomTree.find(f);
    return it != mDomTree.end() ? it->second.get() : nullptr;
}

LoopInfo* IRPassInfoManager::getLoopInfo(sysy::Function* f) const {
    auto it = mLoopInfo.find(f);
    return it != mLoopInfo.end() ? it->second.get() : nullptr;
}

} // namespace IRpass