// IRPassManager.cpp
#include "ir/IRPassManager.h"
#include "ir/passes/DeadCodeElimination.h"
#include <string.h>
namespace IRpass {

IRPassManager::IRPassManager() 
    : totalTransformations(0), passesRun(0) {}

void IRPassManager::addPass(std::unique_ptr<BasePass> pass) {
    passes.push_back(std::move(pass));
}

bool IRPassManager::runOnModule(sysy::Module* module) {
    bool changed = false;
    
    for (auto& pass : passes) {
        if (auto* fp = dynamic_cast<FunctionPass*>(pass.get())) {
            auto functions = module->getFunctions();
            for (auto iter = functions->begin(); iter != functions->end(); ++iter)
            {
                std::string name = iter->first;
                sysy::Function *func = iter->second;
                if (func->isExternal()) continue;
                std::cout << "Function name: "<< name << std::endl;
                fp->setFunction(func);
                
                // 特殊处理DeadCodeElimination，在mem2reg之前运行
                if (fp->runOnFunction(func)) { // 检查返回值
                    changed = true;
                    totalTransformations++;
                }

                passesRun++;
            }
        }
    }
    
    return changed;
}


bool IRPassManager::runOnFunction(sysy::Function* function) {
    bool changed = false;
    
    for (auto& pass : passes) {
        if (auto* fp = dynamic_cast<FunctionPass*>(pass.get())) {
            fp->setFunction(function);
                
                // 特殊处理DeadCodeElimination，在mem2reg之前运行
                if (fp->runOnFunction(function)) { // 检查返回值
                    changed = true;
                    totalTransformations++;
                }

                passesRun++;
        }
    }
    
    return changed;
}


bool IRPassManager::runOnBasicBlock(sysy::BasicBlock* basicBlock) {
    bool changed = false;
    
    for (auto& pass : passes) {
        if (auto* fp = dynamic_cast<BasicBlockPass*>(pass.get())) {
            fp->setBasicBlock(basicBlock);
                
                // 特殊处理DeadCodeElimination，在mem2reg之前运行
                if (fp->runOnBasicBlock(basicBlock)) { // 检查返回值
                    changed = true;
                    totalTransformations++;
                }

                passesRun++;
        }
    }
    
    return changed;
}
} // namespace pass