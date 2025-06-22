// IRPassManager.cpp
#include "ir/IRPassManager.h"
#include "ir/passes/DeadCodeElimination.h"
#include <string.h>
namespace IRpass {

IRPassManager::IRPassManager() 
    : totalTransformations(0), passesRun(0) {}

void IRPassManager::addPass(std::unique_ptr<IRPass> pass) {
    passes.push_back(std::move(pass));
}

// 修改 IRPassManager.cpp
/*bool IRPassManager::runOnModule(sysy::Module* module) {
    bool changed = false;
    
    for (auto& pass : passes) {
        // 直接调用基类的 run() 方法
        if (pass->run()) {  // ✅ 正确调用多态接口
            changed = true;
            totalTransformations++;
        }
        passesRun++;
    }
    return changed;
}*/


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
                if (auto* dce = dynamic_cast<DeadCodeElimination*>(fp)) {
                    if (dce->runOnFunctionBeforeMem2Reg(func)) {
                        changed = true;
                        totalTransformations++;
                    }
                } else {
                    // 其他Pass正常调用
                    if (fp->runOnFunction(func)) {
                        changed = true;
                        totalTransformations++;
                    }
                }
                passesRun++;
            }
        }
    }
    
    return changed;
}

} // namespace pass