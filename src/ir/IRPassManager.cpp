// IRPassManager.cpp
#include "IRPassManager.h"
#include "IRPassInfo.h"

#include <string.h>
namespace IRpass {

IRPassManager::IRPassManager(sysy::Module* module) 
    : passInfo(std::make_unique<IRPassInfoManager>(module)),
      totalTransformations(0),
      passesRun(0)
{}

void IRPassManager::addPass(std::unique_ptr<BasePass> pass) {
    if (!pass) return;
    pass->setPassInfoManager(passInfo.get());
    passes.push_back(std::move(pass));
}

bool IRPassManager::runOnModule(sysy::Module* module) {
    bool changed = false;
    for (auto& pass : passes) {
        // ModulePass
        if (auto* mp = dynamic_cast<ModulePass*>(pass.get())) {
            mp->setTarget(module);
            if (mp->run()) {
                changed = true;
                totalTransformations++;
            }
            passesRun++;
        }
        // FunctionPass
        else if (auto* fp = dynamic_cast<FunctionPass*>(pass.get())) {
            auto functions = module->getFunctions();
            for (auto iter = functions->begin(); iter != functions->end(); ++iter) {
                sysy::Function *func = iter->second;
                if (func->isExternal()) {
                    //std::cout << "IRPassManager: Skipping external function " << func->getName() << std::endl;
                    continue;
                }
                //std::cout << "IRPassManager: Running " << pass->getName() << " on function " << func->getName() << std::endl;
                fp->setTarget(func);
                if (fp->run()) {
                    changed = true;
                    totalTransformations++;
                }
                passesRun++;
            }
        }
        // BasicBlockPass
        else if (auto* bbp = dynamic_cast<BasicBlockPass*>(pass.get())) {
            auto functions = module->getFunctions();
            for (auto iter = functions->begin(); iter != functions->end(); ++iter) {
                sysy::Function *func = iter->second;
                if (func->isExternal()) continue;
                for (auto& bb_ptr : func->getBasicBlocks()) {
                    auto* bb = bb_ptr.get();
                    bbp->setTarget(bb);
                    if (bbp->run()) {
                        changed = true;
                        totalTransformations++;
                    }
                    passesRun++;
                }
            }
        }
    }
    return changed;
}

} // namespace IRpass