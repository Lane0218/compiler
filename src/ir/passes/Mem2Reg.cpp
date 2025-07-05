#include "ir/passes/Mem2Reg.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"

#include <algorithm>
#include <queue>
#include <iostream>
#include <unordered_set>
#include <chrono>
using namespace std;
using namespace sysy;

namespace IRpass {

// ================= 新增：安全的指令删除辅助方法 =================
void Mem2RegPass::removeInstruction(Instruction* inst) {
    if (!inst) return;
    
    if (auto block = inst->getParent()) {
        // 1. 断开所有操作数链接，确保use列表正确更新
        inst->dropAllUses();
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            inst->setOperand(i, nullptr);
        }
        
        // 2. 从基本块中删除指令
        auto& instList = block->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ) {
            if (it->get() == inst) {
                // 删除PhiInst调试输出
                it = instList.erase(it);
                return;
            } else {
                ++it;
            }
        }
    }
}

// ================= 删除重复的DominatorTree实现，使用独立的DominatorTree类 =================

void Mem2RegPass::renameVariables(sysy::Function* function,
                             vector<sysy::AllocaInst*>& candidates,
                             map<sysy::AllocaInst*, VariableState>& states,
                             IRpass::DomTreeInfo* domTreeInfo) 
{
    // ========== 新增：输出所有块的后继关系 ==========
    /*
    std::cout << "[mem2reg][CFG后继关系]" << std::endl;
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        std::cout << "  Block: ";
        if (bb->hasName()) std::cout << bb->getName();
        else std::cout << "unnamed";
        std::cout << "  Successors: ";
        for (auto succ : bb->getSuccessors()) {
            if (succ->hasName()) std::cout << succ->getName() << " ";
            else std::cout << "unnamed ";
        }
        std::cout << std::endl;
    }
    */
    // ========== 新增结束 ==========

    // 1. 初始化值栈 - 修复：使用candidates中的所有alloca
    map<sysy::AllocaInst*, stack<sysy::Value*>> currentValues;
    std::vector<sysy::AllocaInst*> allAllocas;
    auto entry = function->getEntryBlock();
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            allAllocas.push_back(alloca);
        }
    }
    // 初始化所有alloca的值栈
    for (auto alloca : allAllocas) {
        currentValues[alloca].push(getUndefValue(alloca->getType()));
    }

    // ========== 新增：分支点栈保存与恢复 ==========
    // 分支点栈，每个元素是 pair<分支点块, currentValues快照>
    std::vector<std::pair<sysy::BasicBlock*, std::map<sysy::AllocaInst*, std::stack<sysy::Value*>>>> branchStack;

    // 2. 使用IR生成的自然顺序
    // 生成DFS顺序
    std::vector<sysy::BasicBlock*> dfsBlocks;
    getDFSDomOrder(function->getEntryBlock(), domTreeInfo, dfsBlocks);
    
    // 3. 遍历所有基本块
    for (auto block : dfsBlocks) {
        // ====== 分支点快照恢复（支持嵌套） ======
        // 从栈顶向下遍历
        int foundIdx = -1;
        for (int i = branchStack.size() - 1; i >= 0; --i) {
            auto& [branchBlock, savedState] = branchStack[i];
            if (domTreeInfo->idom(block) == branchBlock) {
                currentValues = savedState;
                foundIdx = i;
                break;
            }
        }
        
        if (foundIdx != -1) {
            branchStack.resize(foundIdx + 1);
        }
        
        // 3.1 保存进入块时的栈大小
        map<sysy::AllocaInst*, size_t> incomingStackSizes;
        for (auto alloca : candidates) {
            incomingStackSizes[alloca] = currentValues[alloca].size();
        }
        
       

        // 1. 记录本块所有phi
        std::vector<std::pair<AllocaInst*, PhiInst*>> phisInBlock;
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                auto alloca = phi->getAlloca();
                if (alloca && currentValues.count(alloca)) {
                    phisInBlock.emplace_back(alloca, phi);
                }
            } else {
                break;
            }
        }

        // 2. 处理load/store...

        // 3. 设置phi的incoming...

        // 4. 现在才把phi push进栈（遍历到phi所在块时才入栈，保证SSA重命名正确性）
        for (auto& [alloca, phi] : phisInBlock) {
            currentValues[alloca].push(phi);
            /*
            // ====== push调试输出 ======
            std::cout << "[mem2reg][push] BasicBlock: ";
            if (block->hasName()) std::cout << block->getName();
            else std::cout << "unnamed";
            std::cout << ", alloca: ";
            if (alloca->hasName()) std::cout << alloca->getName();
            else std::cout << "unnamed_alloca";
            std::cout << ", value stack size: " << currentValues[alloca].size();
            std::cout << ", stack top: ";
            if (!currentValues[alloca].empty() && currentValues[alloca].top()) {
                std::cout << typeid(*currentValues[alloca].top()).name();
                if (auto instVal = dynamic_cast<Instruction*>(currentValues[alloca].top())) {
                    if (instVal->hasName()) std::cout << ":" << instVal->getName();
                }
            } else {
                std::cout << "nullptr";
            }
            std::cout << std::endl;
            // ====== push调试输出结束 ======
            */
        }

        // 3.3 处理普通指令
        for (auto& inst : block->getInstructions()) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                if (!alloca || !currentValues.count(alloca) || currentValues[alloca].empty()) continue;
                
                // 直接替换为当前值
                Value* newValue = currentValues[alloca].top();
                
                /*
                // ====== 新增调试输出（所有alloca的值栈信息） ======
                std::cout << "[mem2reg][值栈快照] BasicBlock: ";
                if (block->hasName()) std::cout << block->getName();
                else std::cout << "unnamed";
                // 输出当前分支点快照里保存的所有块
                if (!branchStack.empty()) {
                    std::cout << "  [分支点快照保存的块]: ";
                    for (const auto& [savedBlock, _] : branchStack) {
                        if (savedBlock->hasName()) std::cout << savedBlock->getName() << " ";
                        else std::cout << "unnamed ";
                    }
                    std::cout << std::endl;
                }
                for (const auto& [allocaIt, stackVal] : currentValues) {
                    std::cout << "  alloca: ";
                    if (allocaIt->hasName()) std::cout << allocaIt->getName();
                    else std::cout << "unnamed_alloca";
                    std::cout << ", value stack size: " << stackVal.size();
                    std::cout << ", stack top: ";
                    if (!stackVal.empty() && stackVal.top()) {
                        std::cout << typeid(*stackVal.top()).name();
                        if (auto instVal = dynamic_cast<Instruction*>(stackVal.top())) {
                            if (instVal->hasName()) std::cout << ":" << instVal->getName();
                        }
                    } else {
                        std::cout << "nullptr";
                    }
                    std::cout << std::endl;
                }
                // ====== 新增调试输出结束 ======
                */
                
                // 收集所有使用点
                std::vector<Use*> usesToReplace;
                for (auto use : load->getUses()) {
                    if (use && use->getUser()) {
                        usesToReplace.push_back(use);
                    }
                }
                
                // 只收集要删除的指令
                states[alloca].deadInstructions.insert(load);

                for (auto use : usesToReplace) {
                    if (use && use->getUser()) {
                        if (auto phi = dynamic_cast<sysy::PhiInst*>(use->getUser())) {
                            // phi 的 block 在奇数下标，不能替换
                            if (use->getIndex() % 2 == 1) continue;
                        }
                        if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                            userInst->replaceOperand(use->getIndex(), newValue);
                        }
                    }
                }
            } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer());
                if (!alloca || !currentValues.count(alloca)) continue;
                
                // 更新当前值
                Value* storeValue = store->getValue();
                currentValues[alloca].push(storeValue);
                /*
                // ====== push调试输出 ======
                std::cout << "[mem2reg][push] BasicBlock: ";
                if (block->hasName()) std::cout << block->getName();
                else std::cout << "unnamed";
                std::cout << ", alloca: ";
                if (alloca->hasName()) std::cout << alloca->getName();
                else std::cout << "unnamed_alloca";
                std::cout << ", value stack size: " << currentValues[alloca].size();
                std::cout << ", stack top: ";
                if (!currentValues[alloca].empty() && currentValues[alloca].top()) {
                    std::cout << typeid(*currentValues[alloca].top()).name();
                    if (auto instVal = dynamic_cast<Instruction*>(currentValues[alloca].top())) {
                        if (instVal->hasName()) std::cout << ":" << instVal->getName();
                    }
                } else {
                    std::cout << "nullptr";
                }
                std::cout << std::endl;
                // ====== push调试输出结束 ======
                */
                states[alloca].deadInstructions.insert(store);
            }
        }

        // 3.4 设置 successor 块里的 Phi 输入（标准写法，fallback 到 undef）
        for (auto succ : block->getSuccessors()) {
            for (auto& inst : succ->getInstructions()) {
                if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    auto alloca = phi->getAlloca();
                    if (!alloca || !currentValues.count(alloca)) continue;
                    Value* incomingValue = currentValues[alloca].empty() 
                        ? getUndefValue(alloca->getType()) 
                        : currentValues[alloca].top();
                    // 每个 phi 都应该来自所有 predecessor
                    bool alreadyAdded = false;
                    for (int i = 0; i < phi->getNumIncomings(); i++) {
                        if (phi->getIncomingBlock(i) == block) {
                            alreadyAdded = true;
                            break;
                        }
                    }
                    if (!alreadyAdded) {
                        phi->addIncoming(incomingValue, block);
                    }
                } else {
                    // phi 必须在基本块前部，遇到非-phi退出
                    break;
                }
            }
        }
        
        // ====== 分支点快照保存 ======
        if (block->getSuccessors().size() > 0) {
            branchStack.emplace_back(block, currentValues);
            /*
            // ====== 新增：分支点快照调试输出 ======
            std::cout << "[mem2reg][分支点快照加入] Block: ";
            if (block->hasName()) std::cout << block->getName();
            else std::cout << "unnamed";
            std::cout << "  当前branchStack: ";
            for (const auto& [b, _] : branchStack) {
                if (b->hasName()) std::cout << b->getName() << " ";
                else std::cout << "unnamed ";
            }
            std::cout << std::endl;
            // ====== 新增结束 ======
            */
        }
        
       
    }

    return;
}

void Mem2RegPass::removeUnusedAlloca(sysy::Function* func) {
    for (auto& bb : func->getBasicBlocks()) {
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto alloca = dynamic_cast<sysy::AllocaInst*>(it->get())) {
                if (alloca->getUses().empty()) {
                    // 先断开 use/user 链
                    alloca->dropAllUses();
                    for (size_t i = 0; i < alloca->getNumOperands(); ++i) {
                        alloca->setOperand(i, nullptr);
                    }
                    it = instList.erase(it);
                    continue;
                }
            }
            ++it;
        }
    }
}

bool Mem2RegPass::hasSingleStore(sysy::AllocaInst* alloca) {
    if (!alloca) {
        return false;
    }

    int storeCount = 0;
    try {
        // 修复：遍历所有基本块，查找对该alloca的store指令
        for (auto& bb : alloca->getParent()->getParent()->getBasicBlocks()) {
            for (auto& inst : bb->getInstructions()) {
                if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                    if (store->getPointer() == alloca) {
                        storeCount++;
                    }
                }
            }
        }
    } catch (const std::exception& e) {
        return false;
    } catch (...) {
        return false;
    }
    
    return storeCount == 1;
}

bool Mem2RegPass::optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, IRpass::DomTreeInfo* domTreeInfo, IRpass::LoopInfo* loopInfo) {
    if (!alloca) {
        return false;
    }

    // 添加局部states变量
    std::map<sysy::AllocaInst*, VariableState> states;

    sysy::StoreInst* store = nullptr;
    std::vector<sysy::LoadInst*> loads;
    bool canOptimize = true;

    // 直接通过uses列表获取
    for (auto use : alloca->getUses()) {
        if (auto store = dynamic_cast<sysy::StoreInst*>(use->getUser())) {
            if (store) {
                canOptimize = false;
                break;
            }
            store = store;
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(use->getUser())) {
            if (load->getPointer() == alloca) {
                loads.push_back(load);
            }
        }
    }

    if (!store || !canOptimize) {
        return false;
    }

    // 获取store的值
    Value* storeValue = store->getValue();
    if (!storeValue) {
        return false;
    }


    auto storeBlock = store->getParent();
    if (storeBlock && loopInfo->isHeader(storeBlock)) {
        // 如果store在循环头中，需要更仔细的检查
        return false;
    }

    // 检查所有load指令
    for (auto load : loads) {
        if (!load) continue;
        
        auto loadBlock = load->getParent();
        
        // 简化：移除过于激进的循环检测，只保留必要的检查
        // 对于简单的线性代码，循环检测会导致误判
        
        if (load->getParent() == store->getParent()) {
            bool storeBeforeLoad = false;
            for (auto& inst : load->getParent()->getInstructions()) {
                if (inst.get() == store) {
                    storeBeforeLoad = true;
                    break;
                }
                if (inst.get() == load) {
                    break;
                }
            }
            if (!storeBeforeLoad) {
                return false;
            }
        } else {
            if (!domTreeInfo->getDominators(load->getParent()).count(store->getParent())) {
                return false;
            }
        }
    }

    if (canOptimize) {
        for (auto load : loads) {
            if (!load) continue;
            
            // 收集所有使用点
            std::vector<Use*> usesToReplace;
            for (auto use : load->getUses()) {
                if (use && use->getUser()) {
                    usesToReplace.push_back(use);
                }
            }
            
            for (auto use : usesToReplace) {
                if (use && use->getUser()) {
                    if (auto phi = dynamic_cast<sysy::PhiInst*>(use->getUser())) {
                        // phi 的 block 在奇数下标，不能替换
                        if (use->getIndex() % 2 == 1) continue;
                    }
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        userInst->replaceOperand(use->getIndex(), storeValue);
                    }
                }
            }
        }

        for (auto load : loads) {
            if (!load) continue;
            states[alloca].deadInstructions.insert(load);
        }

        if (store) {
            states[alloca].deadInstructions.insert(store);
        }

        if (alloca) {
            states[alloca].deadInstructions.insert(alloca);
        }
        
        return true;
    }
    
    return false;
}

sysy::Value* Mem2RegPass::getUndefValue(sysy::Type* type) {
    if (auto ptrType = type->as<sysy::PointerType>()) {
        type = ptrType->getBaseType();
    }
    
    if (type->isI32()) return sysy::ConstantValue::get(0);
    if (type->isFloat()) return sysy::ConstantValue::get(0.0f);
    if (type->isI1()) return sysy::ConstantValue::get(0);
    return nullptr;
}

void Mem2RegPass::collectCandidates(sysy::Function* func, 
                                  std::vector<sysy::AllocaInst*>& candidates) {
    candidates.clear();
    auto entry = func->getEntryBlock();
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            if (isAllocaPromotable(alloca)) {
                candidates.push_back(alloca);
            }
        }
    }
}

void Mem2RegPass::insertPhiNodes(sysy::AllocaInst* alloca,
                                 sysy::Function* func,
                                 IRpass::DomTreeInfo* domTreeInfo)
{
    // 参考Mem2RegContext::insertphi的经典算法
    std::unordered_set<sysy::BasicBlock*> Phiset;
    std::vector<sysy::BasicBlock*> W;
    // 1. 收集所有定义该alloca的块（即包含store的块）
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (store->getPointer() == alloca) {
                    W.push_back(bb.get());
                    break;
                }
            }
        }
    }
    // 2. 在所有定义块的支配边界插入phi
    while (!W.empty()) {
        auto x = W.back();
        W.pop_back();
        auto* domInfo = passInfo->getDomTreeInfo(func);
        const auto& domFrontier = domInfo->getDominanceFrontier(x);
        for (auto Y : domFrontier) {
            if (Phiset.find(Y) == Phiset.end()) {
                auto allocabaseType = alloca->getType()->as<sysy::PointerType>()->getBaseType();
                auto phi = new sysy::PhiInst(allocabaseType, Y);
                phi->setAlloca(alloca);
                Y->getInstructions().push_front(std::unique_ptr<sysy::Instruction>(phi));
                Phiset.insert(Y);
                // 若Y不是定义块，则加入W
                bool isDef = false;
                for (auto& inst : Y->getInstructions()) {
                    if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                        if (store->getPointer() == alloca) {
                            isDef = true;
                            break;
                        }
                    }
                }
                if (!isDef) {
                    W.push_back(Y);
                }
            }
        }
    }
}

bool Mem2RegPass::isAllocaPromotable(sysy::AllocaInst* alloca) {
    if (!alloca) return false;
    
    // 只处理标量变量
    sysy::Type* baseType = alloca->getType()->as<sysy::PointerType>()->getBaseType();
    if (baseType->isArray()) {
        return false;
    }
    
    // 检查所有uses
    for (auto use : alloca->getUses()) {
        if (!use) continue;
        
        auto user = use->getUser();
        if (!user) continue;
        
        // 检查是否只用于load/store
        if (!dynamic_cast<sysy::LoadInst*>(user) && 
            !dynamic_cast<sysy::StoreInst*>(user)) {
            return false;
        }
    }
    
    return true;
}

bool Mem2RegPass::runOnTarget(sysy::Function *function) {
    auto startTime = std::chrono::high_resolution_clock::now();
    std::cout << "[Mem2Reg] 开始处理函数: " << (function->hasName() ? function->getName() : "unnamed") << std::endl;
    
    bool changed = false;
    
    // ====== 新增：预处理 - 删除没有load只有store的局部变量 ======
    auto preprocessStart = std::chrono::high_resolution_clock::now();
    std::vector<std::pair<sysy::AllocaInst*, std::vector<sysy::StoreInst*>>> toRemoveAllocas;
    
    // 1. 查找所有alloca指令（只在入口块中）
    auto findAllocaStart = std::chrono::high_resolution_clock::now();
    auto entry = function->getEntryBlock();
    std::vector<sysy::AllocaInst*> entryAllocas;
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            // 只处理局部变量（非全局变量）
            if (alloca->getParent() && alloca->getParent()->getParent() == function) {
                entryAllocas.push_back(alloca);
            }
        }
    }
    auto findAllocaEnd = std::chrono::high_resolution_clock::now();
    auto findAllocaDuration = std::chrono::duration_cast<std::chrono::microseconds>(findAllocaEnd - findAllocaStart);
    std::cout << "[Mem2Reg] 查找入口块alloca耗时: " << findAllocaDuration.count() << " μs, 找到: " << entryAllocas.size() << " 个" << std::endl;
    
    // 2. 收集该alloca的所有store和load指令
    auto collectStoreLoadStart = std::chrono::high_resolution_clock::now();
    for (auto alloca : entryAllocas) {
        std::vector<sysy::StoreInst*> stores;
        std::vector<sysy::LoadInst*> loads;
        
        // 直接通过uses列表获取
        for (auto use : alloca->getUses()) {
            if (auto store = dynamic_cast<sysy::StoreInst*>(use->getUser())) {
                stores.push_back(store);
            } else if (auto load = dynamic_cast<sysy::LoadInst*>(use->getUser())) {
                loads.push_back(load);
            }
        }
        
        // 3. 检查是否只有store没有load
        if (!stores.empty() && loads.empty()) {
            toRemoveAllocas.emplace_back(alloca, stores);
        }
    }
    auto collectStoreLoadEnd = std::chrono::high_resolution_clock::now();
    auto collectStoreLoadDuration = std::chrono::duration_cast<std::chrono::microseconds>(collectStoreLoadEnd - collectStoreLoadStart);
    std::cout << "[Mem2Reg] 收集store/load指令耗时: " << collectStoreLoadDuration.count() << " μs, 待删除: " << toRemoveAllocas.size() << " 个alloca" << std::endl;
    
    // 4. 删除这些alloca和对应的store指令
    auto deleteStart = std::chrono::high_resolution_clock::now();
    int deletedStores = 0;
    int deletedAllocas = 0;
    for (auto& [alloca, stores] : toRemoveAllocas) {
        // 删除store指令
        for (auto store : stores) {
            if (store) {
                // 断开use/user关系
                store->dropAllUses();
                for (size_t i = 0; i < store->getNumOperands(); ++i) {
                    store->setOperand(i, nullptr);
                }
                
                // 从基本块中删除
                if (auto parent = store->getParent()) {
                    auto& instList = parent->getInstructions();
                    for (auto it = instList.begin(); it != instList.end(); ) {
                        if (it->get() == store) {
                            it = instList.erase(it);
                            deletedStores++;
                            break;
                        } else {
                            ++it;
                        }
                    }
                }
            }
        }
        
        // 删除alloca指令
        if (alloca) {
            // 断开use/user关系
            alloca->dropAllUses();
            for (size_t i = 0; i < alloca->getNumOperands(); ++i) {
                alloca->setOperand(i, nullptr);
            }
            
            // 从基本块中删除
            if (auto parent = alloca->getParent()) {
                auto& instList = parent->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ) {
                    if (it->get() == alloca) {
                        it = instList.erase(it);
                        deletedAllocas++;
                        break;
                    } else {
                        ++it;
                    }
                }
            }
        }
        
        changed = true;
    }
    auto deleteEnd = std::chrono::high_resolution_clock::now();
    auto deleteDuration = std::chrono::duration_cast<std::chrono::microseconds>(deleteEnd - deleteStart);
    std::cout << "[Mem2Reg] 删除指令耗时: " << deleteDuration.count() << " μs, 删除store: " << deletedStores << " 个, 删除alloca: " << deletedAllocas << " 个" << std::endl;
    
    auto preprocessEnd = std::chrono::high_resolution_clock::now();
    auto preprocessDuration = std::chrono::duration_cast<std::chrono::microseconds>(preprocessEnd - preprocessStart);
    std::cout << "[Mem2Reg] 预处理总耗时: " << preprocessDuration.count() << " μs" << std::endl;
    // ====== 预处理结束 ======
    
    // ====== 删除前驱后继调试输出，改为支配树信息输出 ======
  
    // 2. 收集可提升的alloca指令
    auto collectStart = std::chrono::high_resolution_clock::now();
    std::vector<sysy::AllocaInst*> candidates;
    collectCandidates(function, candidates);
    auto collectEnd = std::chrono::high_resolution_clock::now();
    auto collectDuration = std::chrono::duration_cast<std::chrono::microseconds>(collectEnd - collectStart);
    std::cout << "[Mem2Reg] 收集候选耗时: " << collectDuration.count() << " μs, 候选数量: " << candidates.size() << std::endl;

    // 3. 处理每个候选alloca
    auto processStart = std::chrono::high_resolution_clock::now();
    std::map<sysy::AllocaInst*, VariableState> states;
    std::vector<sysy::AllocaInst*> multiStoreAllocas; // 存储需要完整mem2reg的alloca
    
    // 获取支配树分析
    auto domTreeStart = std::chrono::high_resolution_clock::now();
    auto* domTreeInfo = passInfo->getDomTreeInfo(function);
    auto domTreeEnd = std::chrono::high_resolution_clock::now();
    auto domTreeDuration = std::chrono::duration_cast<std::chrono::microseconds>(domTreeEnd - domTreeStart);
    std::cout << "[Mem2Reg] 支配树分析耗时: " << domTreeDuration.count() << " μs" << std::endl;

    // ====== 支配树调试输出 ======
    /*
    std::cout << "[mem2reg][支配树 idom]" << std::endl;
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        std::cout << "  Block: ";
        if (bb->hasName()) std::cout << bb->getName();
        else std::cout << "unnamed";
        auto* idom = domTreeInfo->idom(bb);
        std::cout << "  idom: ";
        if (idom) {
            if (idom->hasName()) std::cout << idom->getName();
            else std::cout << "unnamed";
        } else {
            std::cout << "(entry or null)";
        }
        std::cout << std::endl;
    }
    std::cout << "[mem2reg][支配者集合]" << std::endl;
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        std::cout << "  Block: ";
        if (bb->hasName()) std::cout << bb->getName();
        else std::cout << "unnamed";
        std::cout << "  Dominators: ";
        for (auto* dom : domTreeInfo->getDominators(bb)) {
            if (dom->hasName()) std::cout << dom->getName() << " ";
            else std::cout << "unnamed ";
        }
        std::cout << std::endl;
    }
    std::cout << "[mem2reg][支配边界]" << std::endl;
    for (auto& bb_ptr : function->getBasicBlocks()) {
        auto* bb = bb_ptr.get();
        std::cout << "  Block: ";
        if (bb->hasName()) std::cout << bb->getName();
        else std::cout << "unnamed";
        std::cout << "  Frontier: ";
        for (auto* df : domTreeInfo->getDominanceFrontier(bb)) {
            if (df->hasName()) std::cout << df->getName() << " ";
            else std::cout << "unnamed ";
        }
        std::cout << std::endl;
    }
    */
    // ====== 支配树调试输出结束 ======
    
    // 获取循环分析
    auto loopStart = std::chrono::high_resolution_clock::now();
    auto* loopInfo = passInfo->getLoopInfo(function);
    auto loopEnd = std::chrono::high_resolution_clock::now();
    auto loopDuration = std::chrono::duration_cast<std::chrono::microseconds>(loopEnd - loopStart);
    std::cout << "[Mem2Reg] 循环分析耗时: " << loopDuration.count() << " μs" << std::endl;

    auto candidateProcessStart = std::chrono::high_resolution_clock::now();
    for (auto alloca : candidates) {
        bool isSingleStore = hasSingleStore(alloca);
        
        if (isSingleStore) {
            if (optimizeSingleStoreAlloca(alloca, domTreeInfo, loopInfo)) {
                changed = true;
            } else {
                multiStoreAllocas.push_back(alloca); // 单一store优化失败时，也要添加到多store处理列表
                insertPhiNodes(alloca, function, domTreeInfo); // 插入Phi节点
            }
        } else {
            multiStoreAllocas.push_back(alloca); // 记录需要完整处理的alloca
            insertPhiNodes(alloca, function, domTreeInfo); // 插入Phi节点
        }
    }
    auto candidateProcessEnd = std::chrono::high_resolution_clock::now();
    auto candidateProcessDuration = std::chrono::duration_cast<std::chrono::microseconds>(candidateProcessEnd - candidateProcessStart);
    std::cout << "[Mem2Reg] 候选处理耗时: " << candidateProcessDuration.count() << " μs, 多store候选: " << multiStoreAllocas.size() << std::endl;

    // 4. 修复：先完成重命名，再删除指令
    auto renameStart = std::chrono::high_resolution_clock::now();
    if (!multiStoreAllocas.empty()) {
        renameVariables(function, multiStoreAllocas, states, domTreeInfo);
        changed = true;
    }
    auto renameEnd = std::chrono::high_resolution_clock::now();
    auto renameDuration = std::chrono::duration_cast<std::chrono::microseconds>(renameEnd - renameStart);
    std::cout << "[Mem2Reg] 变量重命名耗时: " << renameDuration.count() << " μs" << std::endl;

    // 5. 修复：在重命名完成后收集并删除死亡指令
    auto cleanupStart = std::chrono::high_resolution_clock::now();
    std::vector<sysy::Instruction*> toRemove;
    for (auto& [alloca, state] : states) {
        toRemove.insert(toRemove.end(), 
                       state.deadInstructions.begin(),
                       state.deadInstructions.end());
    }
    removeDeadInstructions(function, toRemove);
    
    // 6. 删除未使用的alloca
    removeUnusedAlloca(function);

    // 新增：遍历所有use表为空的alloca/load/store指令，直接删除
    auto allBlocks = function->getBasicBlocks();
    std::vector<sysy::BasicBlock*> blockList;
    for (auto& bb_ptr : allBlocks) {
        blockList.push_back(bb_ptr.get());
    }

    for (auto bb_it = blockList.rbegin(); bb_it != blockList.rend(); ++bb_it) {
        auto* bb = *bb_it;
        auto& instList = bb->getInstructions();
        for (auto it = instList.rbegin(); it != instList.rend(); ) {
            auto* inst = it->get();
            if (inst && inst->getUses().empty()) {
                if (auto store = dynamic_cast<sysy::StoreInst*>(inst)) {
                    if (store->getPointer()->getKind() == Value::kGlobal) {
                        ++it;
                        continue;
                    }
                    if (dynamic_cast<sysy::GetElementPtrInst*>(store->getPointer())) {
                        ++it;
                        continue;
                    }
                }

                if (dynamic_cast<sysy::AllocaInst*>(inst) ||
                    dynamic_cast<sysy::LoadInst*>(inst) ||
                    dynamic_cast<sysy::StoreInst*>(inst)) {
                    inst->dropAllUses();
                    for (size_t i = 0; i < inst->getNumOperands(); ++i) {
                        inst->setOperand(i, nullptr);
                    }
                    it = decltype(it)(instList.erase(std::next(it).base()));
                    continue;
                }
            }
            ++it;
        }
    }
    auto cleanupEnd = std::chrono::high_resolution_clock::now();
    auto cleanupDuration = std::chrono::duration_cast<std::chrono::microseconds>(cleanupEnd - cleanupStart);
    std::cout << "[Mem2Reg] 清理指令耗时: " << cleanupDuration.count() << " μs" << std::endl;

    auto endTime = std::chrono::high_resolution_clock::now();
    auto totalDuration = std::chrono::duration_cast<std::chrono::microseconds>(endTime - startTime);
    std::cout << "[Mem2Reg] 总耗时: " << totalDuration.count() << " μs" << std::endl;

    return changed;
}

void Mem2RegPass::removeDeadInstructions(sysy::Function* func, 
                                       const std::vector<sysy::Instruction*>& toRemove) {
    for (auto inst : toRemove) {
        // 1. 断开 use/user 链
        inst->dropAllUses();
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            inst->setOperand(i, nullptr);
        }
        // 2. 从基本块中删除
        if (auto parent = inst->getParent()) {
            auto& instList = parent->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ) {
                if (it->get() == inst) {
                    it = instList.erase(it);
                    break;
                } else {
                    ++it;
                }
            }
        }
    }
}

// 生成支配树DFS顺序的块列表
void Mem2RegPass::getDFSDomOrder(
    sysy::BasicBlock* entry,
    IRpass::DomTreeInfo* domTreeInfo,
    std::vector<sysy::BasicBlock*>& dfsOrder
) {
    dfsOrder.push_back(entry);
    for (auto child : domTreeInfo->mChildren[entry]) {
        getDFSDomOrder(child, domTreeInfo, dfsOrder);
    }
}

} // namespace IRpass