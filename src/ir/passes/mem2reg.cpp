#include "ir/passes/mem2reg.h"

#include <algorithm>
using namespace std;
using namespace sysy;
namespace pass {

// ================= DominatorTree 修正 =================
void DominatorTree::computeDominance() {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    // 初始化
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        doms[block].clear();
        if (block == entry) {
            doms[block].insert(block);
        } else {
            for (auto& b_ptr : function->getBasicBlocks()) {
                doms[block].insert(b_ptr.get());
            }
        }
    }
    
    // 迭代算法
    bool changed = true;
    int iteration = 0;
    const int MAX_ITERATIONS = 100; // 防止无限循环
    
    while (changed && iteration < MAX_ITERATIONS) {
        changed = false;
        iteration++;
        
        for (auto& block_ptr : function->getBasicBlocks()) {
            sysy::BasicBlock* block = block_ptr.get();
            if (block == entry) continue;
            
            set<sysy::BasicBlock*> newDoms;
            bool firstPred = true;
            
            for (auto pred : block->getPredecessors()) {
                if (firstPred) {
                    newDoms = doms[pred];
                    firstPred = false;
                } else {
                    set<sysy::BasicBlock*> intersection;
                    set_intersection(
                        newDoms.begin(), newDoms.end(),
                        doms[pred].begin(), doms[pred].end(),
                        inserter(intersection, intersection.begin())
                    );
                    newDoms = move(intersection);
                }
            }
            
            newDoms.insert(block);
            
            if (newDoms != doms[block]) {
                doms[block] = newDoms;
                changed = true;
            }
        }
    }
    
    // 构建直接支配者(idom)
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block == entry) {
            idom[block] = nullptr;
            continue;
        }
        
        // 使用改进的算法计算idom
        sysy::BasicBlock* idomCandidate = nullptr;
        int minDepth = -1;
        
        // 遍历所有支配者，找到深度最小的
        for (auto dom : doms[block]) {
            if (dom == block) continue; // 跳过自身
            
            // 计算支配者的深度
            int depth = 0;
            sysy::BasicBlock* current = dom;
            while (current != entry) {
                depth++;
                current = idom[current];
                if (current == nullptr) {
                    depth = -1;
                    break;
                }
            }
            
            // 更新最小深度的支配者
            if (depth != -1 && (minDepth == -1 || depth < minDepth)) {
                minDepth = depth;
                idomCandidate = dom;
            }
        }
        
        idom[block] = idomCandidate;
    }
    
    // 构建children映射
    children.clear();
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block != entry && idom.find(block) != idom.end()) {
            children[idom[block]].push_back(block);
        }
    }
}

void DominatorTree::computeDominanceFrontier() {
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        for (auto pred : block->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
            // 添加nullptr检查
            while (runner && runner != idom[block]) {
                dominanceFrontier[runner].insert(block);
                runner = idom[runner]; // 移动到直接支配者
            }
        }
    }
}


// 在 DominatorTree 中添加：
void DominatorTree::getDominanceOrder(vector<BasicBlock*>& order) {
    order.clear();
    stack<BasicBlock*> stack;
    set<BasicBlock*> visited;
    
    stack.push(function->getEntryBlock());
    while (!stack.empty()) {
        auto block = stack.top();
        stack.pop();
        
        if (visited.insert(block).second) {
            order.push_back(block);
            for (auto child : getChildren(block)) {
                stack.push(child);
            }
        }
    }
}

void Mem2RegPass::renameVariables(sysy::Function* function,
                             vector<sysy::AllocaInst*>& candidates,
                             map<sysy::AllocaInst*, VariableState>& states,
                             DominatorTree& domTree) 
{
    // 1. 初始化值栈
    map<sysy::AllocaInst*, stack<sysy::Value*>> currentValues;
    for (auto alloca : candidates) {
        // 初始化为undef (用0表示)
        currentValues[alloca].push(getUndefValue(alloca->getType()));
    }

    // 2. 获取支配树顺序
    vector<sysy::BasicBlock*> blocks;
    domTree.getDominanceOrder(blocks);

    // 3. 遍历所有基本块
    for (auto block : blocks) {
        // 3.1 保存进入块时的栈大小
        map<sysy::AllocaInst*, size_t> incomingStackSizes;
        for (auto alloca : candidates) {
            incomingStackSizes[alloca] = currentValues[alloca].size();
        }
        
        // 3.2 处理Phi节点
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                auto alloca = phi->getAlloca();
                if (alloca && currentValues.count(alloca)) {
                    currentValues[alloca].push(phi);
                }
            } else {
                break;
            }
        }

        // 3.3 处理普通指令
        for (auto& inst : block->getInstructions()) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                if (!alloca || !currentValues.count(alloca) || currentValues[alloca].empty()) continue;
                
                // 直接替换为当前值
                Value* newValue = currentValues[alloca].top();
                
                // 收集所有使用点
                std::vector<Use*> usesToReplace;
                for (auto use : load->getUses()) {
                    if (use && use->getUser()) {
                        usesToReplace.push_back(use);
                    }
                }
                
                // 执行替换
                for (auto use : usesToReplace) {
                    if (use && use->getUser()) {
                        if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                            userInst->replaceOperand(use->getIndex(), newValue);
                        }
                    }
                }
                
                // 标记load指令为待删除
                states[alloca].deadInstructions.insert(load);
                
            } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer());
                if (!alloca || !currentValues.count(alloca)) continue;
                
                // 更新当前值
                Value* storeValue = store->getValue();
                currentValues[alloca].push(storeValue);
                states[alloca].deadInstructions.insert(store);
            }
        }

        // 3.4 设置后继块的Phi输入
        for (auto succ : block->getSuccessors()) {
            for (auto& inst : succ->getInstructions()) {
                if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    auto alloca = phi->getAlloca();
                    if (!alloca || !currentValues.count(alloca) || currentValues[alloca].empty()) continue;
                    
                    // 添加当前值作为输入
                    Value* incomingValue = currentValues[alloca].top();
                    phi->addIncoming(incomingValue, block);
                } else {
                    break;
                }
            }
        }
        
        // 3.5 恢复栈状态（除了entry块）
        if (block != function->getEntryBlock()) {
            for (auto alloca : candidates) {
                size_t targetSize = incomingStackSizes[alloca];
                while (currentValues[alloca].size() > targetSize) {
                    currentValues[alloca].pop();
                }
            }
        }
    }

    // 4. 删除所有标记的指令
    for (auto& [alloca, state] : states) {
        for (auto inst : state.deadInstructions) {
            if (auto parent = inst->getParent()) {
                auto& instList = parent->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ++it) {
                    if (it->get() == inst) {
                        instList.erase(it);
                        break;
                    }
                }
            }
        }
    }

    // 5. 删除未使用的alloca指令
    for (auto alloca : candidates) {
        if (alloca->getUses().empty()) {
            if (auto parent = alloca->getParent()) {
                auto& instList = parent->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ++it) {
                    if (it->get() == alloca) {
                        instList.erase(it);
                        break;
                    }
                }
            }
        }
    }
}

void Mem2RegPass::removeUnusedAlloca(sysy::Function* func) {
    for (auto& bb : func->getBasicBlocks()) {
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto alloca = dynamic_cast<sysy::AllocaInst*>(it->get())) {
                if (alloca->getUses().empty()) {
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
        for (auto use : alloca->getUses()) {
            if (!use) {
                continue;
            }
            
            auto user = use->getUser();
            if (!user) {
                continue;
            }
            
            if (auto store = dynamic_cast<sysy::StoreInst*>(user)) {
                if (store->getPointer() == alloca) {
                    storeCount++;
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

bool Mem2RegPass::optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, DominatorTree& domTree) {
    if (!alloca) {
        return false;
    }

    sysy::StoreInst* store = nullptr;
    std::vector<sysy::LoadInst*> loads;
    bool canOptimize = true;

    // 第一次遍历：收集所有需要的信息
    std::vector<Use*> usesToProcess;
    for (auto use : alloca->getUses()) {
        if (!use) continue;
        
        auto user = use->getUser();
        if (!user) continue;

        if (auto s = dynamic_cast<sysy::StoreInst*>(user)) {
            if (s->getPointer() == alloca) {
                if (store) {
                    canOptimize = false;
                    break;
                }
                store = s;
            }
        } else if (auto load = dynamic_cast<sysy::LoadInst*>(user)) {
            if (load->getPointer() == alloca) {
                loads.push_back(load);
            }
        }
        usesToProcess.push_back(use);
    }

    if (!store || !canOptimize) return false;

    // 获取store的值
    Value* storeValue = store->getValue();
    if (!storeValue) return false;

    // 检查所有load指令
    for (auto load : loads) {
        if (!load) continue;
        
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
                canOptimize = false;
                break;
            }
        } else {
            if (!domTree.dominates(store->getParent(), load->getParent())) {
                canOptimize = false;
                break;
            }
        }
    }

    if (canOptimize) {
        // 1. 首先替换所有load指令的使用点
        for (auto load : loads) {
            if (!load) continue;
            
            // 收集所有使用点
            std::vector<Use*> usesToReplace;
            for (auto use : load->getUses()) {
                if (use && use->getUser()) {
                    usesToReplace.push_back(use);
                }
            }
            
            // 执行替换
            for (auto use : usesToReplace) {
                if (use && use->getUser()) {
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        userInst->replaceOperand(use->getIndex(), storeValue);
                    }
                }
            }
        }

        // 2. 删除load指令
        for (auto load : loads) {
            if (!load) continue;
            
            if (auto parent = load->getParent()) {
                auto& instList = parent->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ++it) {
                    if (it->get() == load) {
                        instList.erase(it);
                        break;
                    }
                }
            }
        }

        // 3. 删除store指令
        if (store && store->getParent()) {
            auto& instList = store->getParent()->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == store) {
                    instList.erase(it);
                    break;
                }
            }
        }

        // 4. 最后删除alloca指令
        if (alloca && alloca->getParent()) {
            auto& instList = alloca->getParent()->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == alloca) {
                    instList.erase(it);
                    break;
                }
            }
        }
        
        return true;
    }
    
    return false;
}

const std::vector<sysy::BasicBlock*>& DominatorTree::getChildren(sysy::BasicBlock* block) const {
    static const std::vector<sysy::BasicBlock*> empty;
    auto it = children.find(block);
    if (it != children.end()) return it->second;
    return empty;  // 返回空向量而不是未定义引用
}

const std::set<sysy::BasicBlock*>& DominatorTree::getDominators(sysy::BasicBlock* block) const {
    static const std::set<sysy::BasicBlock*> empty;
    auto it = doms.find(block);
    if (it != doms.end()) return it->second;
    return empty;
}

void DominatorTree::build() {
    computeDominance();
    computeDominanceFrontier();
}

bool DominatorTree::dominates(sysy::BasicBlock* a, sysy::BasicBlock* b) {
    return doms[b].count(a);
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
    sysy::BasicBlock* entry = func->getEntryBlock();
    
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
                             DominatorTree& domTree) 
{
    // 1. 计算活跃块
    set<sysy::BasicBlock*> liveInSet = computeLiveInBlocks(alloca);
    vector<sysy::BasicBlock*> liveInBlocks(liveInSet.begin(), liveInSet.end());
    
    // 2. 清除所有基本块的前驱关系
    for (auto& bb : func->getBasicBlocks()) {
        bb->clearPredecessors();
    }
    
    // 3. 重建基本块关系
    for (auto& bb : func->getBasicBlocks()) {
        auto terminator = bb->getTerminator();
        if (terminator) {
            if (auto br = dynamic_cast<sysy::UncondBrInst*>(terminator)) {
                auto target = br->getBlock();
                target->addPredecessor(bb.get());
            } else if (auto condBr = dynamic_cast<sysy::CondBrInst*>(terminator)) {
                auto thenBlock = condBr->getThenBlock();
                auto elseBlock = condBr->getElseBlock();
                thenBlock->addPredecessor(bb.get());
                elseBlock->addPredecessor(bb.get());
            }
        }
    }
    
    // 4. 找出包含store指令的块
    set<sysy::BasicBlock*> blocksWithStores;
    for (auto block : liveInBlocks) {
        for (auto& inst : block->getInstructions()) {
            if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (store->getPointer() == alloca) {
                    blocksWithStores.insert(block);
                    break;
                }
            }
        }
    }
    
    // 5. 计算支配边界
    set<sysy::BasicBlock*> dfBlocks;
    for (auto block : blocksWithStores) {
        auto it = domTree.getDominanceFrontier().find(block);
        if (it != domTree.getDominanceFrontier().end()) {
            dfBlocks.insert(it->second.begin(), it->second.end());
        }
    }
    
    // 6. 在支配边界块中插入Phi节点
    for (auto block : dfBlocks) {
        // 创建Phi节点
        auto phi = new sysy::PhiInst(alloca->getType()->as<sysy::PointerType>()->getBaseType(), block);
        phi->setAlloca(alloca);
        
        // 将Phi节点插入到基本块的开头
        block->getInstructions().push_front(std::unique_ptr<sysy::Instruction>(phi));
    }
}

bool Mem2RegPass::isAllocaPromotable(sysy::AllocaInst* alloca) {
    // 只处理标量变量
    sysy::Type* baseType = alloca->getType()->as<sysy::PointerType>()->getBaseType();
    if (baseType->isArray()) return false;
    
    // 检查所有uses
    for (auto use : alloca->getUses()) {
        auto user = use->getUser();
        
        // 检查是否只用于load/store
        if (!dynamic_cast<sysy::LoadInst*>(user) && 
            !dynamic_cast<sysy::StoreInst*>(user)) {
            return false;
        }
    }
    return true;
}

std::set<sysy::BasicBlock*> Mem2RegPass::computeLiveInBlocks(sysy::AllocaInst* alloca) {
    std::set<sysy::BasicBlock*> liveInBlocks;
    
    // 遍历alloca的所有uses
    for (auto use : alloca->getUses()) {
        auto user = use->getUser();
        // 将User转换为Instruction以使用getParent
        if (auto inst = dynamic_cast<sysy::Instruction*>(user)) {
            auto block = inst->getParent();
            
            // 如果是load指令，检查它是否在store之前
            if (auto load = dynamic_cast<sysy::LoadInst*>(user)) {
                bool hasStoreBefore = false;
                for (auto& inst : block->getInstructions()) {
                    if (inst.get() == load) break;
                    if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                        if (store->getPointer() == alloca) {
                            hasStoreBefore = true;
                            break;
                        }
                    }
                }
                if (!hasStoreBefore) {
                    liveInBlocks.insert(block);
                }
            }
        }
    }
    
    return liveInBlocks;
}

const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& DominatorTree::getDominanceFrontier() const {
    return dominanceFrontier;
}

void Mem2RegPass::removeDeadInstructions(sysy::Function* func, 
                                       const std::vector<sysy::Instruction*>& toRemove) {
    for (auto inst : toRemove) {
        if (auto parent = inst->getParent()) {
            auto& instList = parent->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == inst) {
                    instList.erase(it);
                    break;
                }
            }
        }
    }
}

bool Mem2RegPass::runOnFunction(sysy::Function *function) {
    bool changed = false;

    // 1. 构建支配树
    DominatorTree domTree(function);
    domTree.build();
    
    // 2. 收集可提升的alloca指令
    std::vector<sysy::AllocaInst*> candidates;
    collectCandidates(function, candidates);

    // 3. 处理每个候选alloca
    std::map<sysy::AllocaInst*, VariableState> states;
    std::vector<sysy::AllocaInst*> multiStoreAllocas; // 存储需要完整mem2reg的alloca
    
    for (auto alloca : candidates) {
        if (hasSingleStore(alloca)) {
            if (optimizeSingleStoreAlloca(alloca, domTree)) {
                changed = true;
            }
        } else {
            multiStoreAllocas.push_back(alloca); // 记录需要完整处理的alloca
            insertPhiNodes(alloca, function, domTree); // 插入Phi节点
        }
    }

    // ==== 关键修复：添加重命名步骤 ====
    if (!multiStoreAllocas.empty()) {
        renameVariables(function, multiStoreAllocas, states, domTree);
        changed = true;
    }

    // 收集并删除死亡指令
    std::vector<sysy::Instruction*> toRemove;
    for (auto& [alloca, state] : states) {
        toRemove.insert(toRemove.end(), 
                       state.deadInstructions.begin(),
                       state.deadInstructions.end());
    }
    removeDeadInstructions(function, toRemove);
    
    // 删除未使用的alloca
    removeUnusedAlloca(function);
    
    return changed;
}

}  // namespace pass