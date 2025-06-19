#include "ir/passes/mem2reg.h"

#include <algorithm>
#include <queue>
#include <iostream>
using namespace std;
using namespace sysy;
namespace pass {

// ================= 新增：安全的指令删除辅助方法 =================
void Mem2RegPass::removeInstruction(Instruction* inst) {
    if (!inst) return;
    
    if (auto block = inst->getParent()) {
        // 1. 断开所有操作数链接，确保use列表正确更新
        for (size_t i = 0; i < inst->getNumOperands(); ++i) {
            inst->setOperand(i, nullptr);
        }
        
        // 2. 从基本块中删除指令
        auto& instList = block->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ++it) {
            if (it->get() == inst) {
                instList.erase(it);
                return;
            }
        }
    }
}

// ================= DominatorTree 修正 =================
void DominatorTree::initializeBitVectors() {
    // 为每个基本块分配索引
    numBlocks = 0;
    for (auto& block_ptr : function->getBasicBlocks()) {
        blockIndexMap[block_ptr.get()] = numBlocks++;
    }
    
    // 初始化位向量大小
    dominanceBitVector.resize(numBlocks);
}

void DominatorTree::convertSetToBitVector(const std::set<sysy::BasicBlock*>& domSet, 
                                        std::vector<bool>& bitVector) {
    bitVector.assign(numBlocks, false);
    for (auto block : domSet) {
        if (blockIndexMap.count(block)) {
            bitVector[blockIndexMap[block]] = true;
        }
    }
}

void DominatorTree::convertBitVectorToSet(const std::vector<bool>& bitVector,
                                        std::set<sysy::BasicBlock*>& domSet) {
    domSet.clear();
    for (size_t i = 0; i < numBlocks; ++i) {
        if (bitVector[i]) {
            for (auto& pair : blockIndexMap) {
                if (pair.second == i) {
                    domSet.insert(pair.first);
                    break;
                }
            }
        }
    }
}

void DominatorTree::intersectBitVectors(std::vector<bool>& result,
                                      const std::vector<bool>& v1,
                                      const std::vector<bool>& v2) {
    result.resize(numBlocks);
    for (size_t i = 0; i < numBlocks; ++i) {
        result[i] = v1[i] && v2[i];
    }
}

void DominatorTree::computeDominance() {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    // 1. 初始化位向量
    initializeBitVectors();
    
    // 2. 计算逆后序遍历
    vector<sysy::BasicBlock*> reversePostOrder;
    computeReversePostOrder(entry, reversePostOrder);
    
    // 3. 初始化支配者集合和对应的位向量
    std::vector<std::vector<bool>> domBitVectors(numBlocks, std::vector<bool>(numBlocks, false));
    
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        size_t blockIdx = blockIndexMap[block];
        
        if (block == entry) {
            domBitVectors[blockIdx][blockIdx] = true;
            doms[block].insert(block);
        } else {
            std::fill(domBitVectors[blockIdx].begin(), domBitVectors[blockIdx].end(), true);
            for (auto& b_ptr : function->getBasicBlocks()) {
                doms[block].insert(b_ptr.get());
            }
        }
    }
    
    // 4. 使用位向量计算支配者
    bool changed = true;
    std::vector<bool> tempBitVector(numBlocks);
    
    while (changed) {
        changed = false;
        for (auto block : reversePostOrder) {
            if (block == entry) continue;
            
            size_t blockIdx = blockIndexMap[block];
            std::vector<bool> newDomBits(numBlocks, true);
            bool firstPred = true;
            
            for (auto pred : block->getPredecessors()) {
                size_t predIdx = blockIndexMap[pred];
                if (firstPred) {
                    newDomBits = domBitVectors[predIdx];
                    firstPred = false;
                } else {
                    intersectBitVectors(tempBitVector, newDomBits, domBitVectors[predIdx]);
                    newDomBits = tempBitVector;
                }
            }
            
            // 将当前块加入其支配者集合
            newDomBits[blockIdx] = true;
            
            // 检查是否有变化
            if (newDomBits != domBitVectors[blockIdx]) {
                domBitVectors[blockIdx] = newDomBits;
                convertBitVectorToSet(newDomBits, doms[block]);
                changed = true;
            }
        }
    }
    
    // 5. 计算直接支配者
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block == entry) {
            idom[block] = nullptr;
            continue;
        }
        
        // 找到支配者集合中除了自身之外的最小支配者
        sysy::BasicBlock* idomCandidate = nullptr;
        for (auto dom : doms[block]) {
            if (dom == block) continue;
            if (!idomCandidate || doms[dom].size() < doms[idomCandidate].size()) {
                idomCandidate = dom;
            }
        }
        
        idom[block] = idomCandidate;
    }
    
    // 6. 构建children映射
    children.clear();
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        if (block != entry && idom.find(block) != idom.end() && idom[block]) {
            children[idom[block]].push_back(block);
        }
    }
}

// 新增：计算逆后序遍历
void DominatorTree::computeReversePostOrder(sysy::BasicBlock* entry, vector<sysy::BasicBlock*>& order) {
    order.clear();
    set<sysy::BasicBlock*> visited;
    stack<pair<sysy::BasicBlock*, bool>> stack; // pair<block, isPostOrder>
    
    stack.push({entry, false});
    while (!stack.empty()) {
        auto [block, isPostOrder] = stack.top();
        stack.pop();
        
        if (isPostOrder) {
            order.push_back(block);
            continue;
        }
        
        if (visited.insert(block).second) {
            stack.push({block, true}); // 标记为后序遍历
            // 按逆序压入后继，保证正确的遍历顺序
            auto successors = block->getSuccessors();
            for (auto it = successors.rbegin(); it != successors.rend(); ++it) {
                stack.push({*it, false});
            }
        }
    }
}

// 新增：计算两个基本块的支配者交集
sysy::BasicBlock* DominatorTree::intersectDominators(sysy::BasicBlock* b1, sysy::BasicBlock* b2) {
    if (!b1) return b2;
    if (!b2) return b1;
    
    // 使用半路径压缩算法
    while (b1 != b2) {
        if (doms[b1].size() < doms[b2].size()) {
            swap(b1, b2);
        }
        b1 = idom[b1];
        if (!b1) return b2;
    }
    return b1;
}

void DominatorTree::computeDominanceFrontier() {
    dominanceFrontier.clear();
    
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* block = block_ptr.get();
        for (auto pred : block->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
            while (runner && runner != idom[block]) {
                dominanceFrontier[runner].insert(block);
                runner = idom[runner];
            }
        }
    }
}

// 修复：使用队列保证正确的支配顺序
void DominatorTree::getDominanceOrder(vector<BasicBlock*>& order) {
    order.clear();
    queue<BasicBlock*> queue;
    set<BasicBlock*> visited;
    
    queue.push(function->getEntryBlock());
    while (!queue.empty()) {
        auto block = queue.front();
        queue.pop();
        
        if (visited.insert(block).second) {
            order.push_back(block);
            for (auto child : getChildren(block)) {
                queue.push(child);
            }
        }
    }
}

void Mem2RegPass::renameVariables(sysy::Function* function,
                             vector<sysy::AllocaInst*>& candidates,
                             map<sysy::AllocaInst*, VariableState>& states,
                             DominatorTree& domTree) 
{
    // 1. 初始化值栈 - 修复：使用candidates中的所有alloca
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
        
        // 3.5 改进：更精确的循环处理逻辑
        // 只在非循环体块中恢复栈状态，或者当离开循环时恢复
        bool shouldRestoreStack = false;
        
        if (block == function->getEntryBlock()) {
            // 入口块不需要恢复
            shouldRestoreStack = false;
        } else if (isLoopLatch(block)) {
            // 循环latch块不需要恢复，因为循环头会处理
            shouldRestoreStack = false;
        } else {
            // 检查是否离开了循环
            bool isInLoop = false;
            for (auto& bb : function->getBasicBlocks()) {
                if (isLoopHeader(bb.get()) && this->isInLoop(block, bb.get())) {
                    isInLoop = true;
                    break;
                }
            }
            
            // 如果不在循环中，或者是从循环中退出，则恢复栈状态
            shouldRestoreStack = !isInLoop;
        }
        
        if (shouldRestoreStack) {
            for (auto alloca : candidates) {
                size_t targetSize = incomingStackSizes[alloca];
                while (currentValues[alloca].size() > targetSize) {
                    currentValues[alloca].pop();
                }
            }
        }
    }

    // 4. 删除所有标记的指令
    std::vector<sysy::Instruction*> toRemove;
    for (auto& [alloca, state] : states) {
        toRemove.insert(toRemove.end(), 
                       state.deadInstructions.begin(),
                       state.deadInstructions.end());
    }
    
    for (auto inst : toRemove) {
        removeInstruction(inst);
    }

    // 5. 删除未使用的alloca指令 - 确保use列表已更新
    for (auto alloca : candidates) {
        if (alloca->getUses().empty()) {
            removeInstruction(alloca);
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

bool Mem2RegPass::optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, DominatorTree& domTree) {
    if (!alloca) {
        return false;
    }

    sysy::StoreInst* store = nullptr;
    std::vector<sysy::LoadInst*> loads;
    bool canOptimize = true;

    // 修复：遍历所有基本块查找store和load指令
    for (auto& bb : alloca->getParent()->getParent()->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto s = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (s->getPointer() == alloca) {
                    if (store) {
                        canOptimize = false;
                        break;
                    }
                    store = s;
                }
            } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                if (load->getPointer() == alloca) {
                    loads.push_back(load);
                }
            }
        }
        if (!canOptimize) break;
    }

    if (!store || !canOptimize) {
        return false;
    }

    // 获取store的值
    Value* storeValue = store->getValue();
    if (!storeValue) {
        return false;
    }

    // 修复：添加循环检测
    auto storeBlock = store->getParent();
    if (storeBlock && isLoopHeader(storeBlock)) {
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
            if (!domTree.dominates(store->getParent(), load->getParent())) {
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
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        userInst->replaceOperand(use->getIndex(), storeValue);
                    }
                }
            }
        }

        for (auto load : loads) {
            if (!load) continue;
            removeInstruction(load);
        }

        if (store) {
            removeInstruction(store);
        }

        if (alloca) {
            removeInstruction(alloca);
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
    candidates.clear();
    
    for (auto& bb : func->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
                if (isAllocaPromotable(alloca)) {
                    candidates.push_back(alloca);
                }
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
    
    // 2. 找出包含store指令的块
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
    
    // 3. 修复：如果没有store指令，也要考虑alloca所在的块
    if (blocksWithStores.empty() && alloca->getParent()) {
        blocksWithStores.insert(alloca->getParent());
    }
    
    // 4. 计算支配边界 - 改进：基于活跃块分析结果
    set<sysy::BasicBlock*> dfBlocks;
    
    // 4.1 使用支配边界算法计算phi节点位置
    for (auto block : blocksWithStores) {
        auto it = domTree.getDominanceFrontier().find(block);
        if (it != domTree.getDominanceFrontier().end()) {
            dfBlocks.insert(it->second.begin(), it->second.end());
        }
    }
    
    // 4.2 改进：基于活跃块分析添加额外的phi节点位置
    for (auto block : liveInBlocks) {
        // 如果块有多个前驱，且变量在该块中活跃，可能需要phi节点
        if (block->getPredecessors().size() > 1) {
            bool needsPhi = false;
            
            // 检查是否有前驱包含store指令
            for (auto pred : block->getPredecessors()) {
                if (blocksWithStores.count(pred)) {
                    needsPhi = true;
                    break;
                }
            }
            
            // 检查是否有前驱在活跃块中
            if (!needsPhi) {
                for (auto pred : block->getPredecessors()) {
                    if (liveInSet.count(pred)) {
                        needsPhi = true;
                        break;
                    }
                }
            }
            
            if (needsPhi) {
                dfBlocks.insert(block);
            }
        }
    }

    // ====== 调试输出：phi插入相关信息 ======
    std::cout << "[mem2reg] alloca: ";
    if (alloca->hasName()) std::cout << alloca->getName();
    else std::cout << "unnamed";
    std::cout << " 活跃块: {";
    bool first = true;
    for (auto block : liveInBlocks) {
        if (!first) std::cout << ", ";
        std::cout << (block->hasName() ? block->getName() : "unnamed");
        first = false;
    }
    std::cout << "}";
    std::cout << " 有store的块: {";
    first = true;
    for (auto block : blocksWithStores) {
        if (!first) std::cout << ", ";
        std::cout << (block->hasName() ? block->getName() : "unnamed");
        first = false;
    }
    std::cout << "}";
    std::cout << " 支配边界: {";
    first = true;
    for (auto block : dfBlocks) {
        if (!first) std::cout << ", ";
        std::cout << (block->hasName() ? block->getName() : "unnamed");
        first = false;
    }
    std::cout << "}" << std::endl;
    // ====== 调试输出结束 ======
    
    // 5. 在支配边界块中插入Phi节点
    for (auto block : dfBlocks) {
        // 检查是否已经存在该alloca的phi节点
        bool phiExists = false;
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                if (phi->getAlloca() == alloca) {
                    phiExists = true;
                    break;
                }
            } else {
                break; // phi节点应该在块的开头
            }
        }
        
        if (!phiExists) {
            // 创建Phi节点
            auto phi = new sysy::PhiInst(alloca->getType()->as<sysy::PointerType>()->getBaseType(), block);
            phi->setAlloca(alloca);
            
            // 标记循环相关的phi节点
            if (isLoopHeader(block)) {
                // 这里可以添加循环相关的标记
                // phi->setLoopHeader(true);
            }
            
            // 将Phi节点插入到基本块的开头
            block->getInstructions().push_front(std::unique_ptr<sysy::Instruction>(phi));
            // ====== 调试输出：插入phi结点 ======
            std::cout << "[mem2reg] 插入phi结点于块: " << (block->hasName() ? block->getName() : "unnamed") << std::endl;
            // ====== 调试输出结束 ======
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

std::set<sysy::BasicBlock*> Mem2RegPass::computeLiveInBlocks(sysy::AllocaInst* alloca) {
    auto func = alloca->getParent()->getParent();
    std::set<sysy::BasicBlock*> liveInBlocks;
    std::map<sysy::BasicBlock*, bool> hasStore;
    std::map<sysy::BasicBlock*, bool> hasLoad;

    // 1. 收集每个块的信息
    for (auto& bb : func->getBasicBlocks()) {
        bool storeFound = false;
        bool loadFound = false;
        
        for (auto& inst : bb->getInstructions()) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                if (load->getPointer() == alloca) {
                    loadFound = true;
                }
            } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (store->getPointer() == alloca) {
                    storeFound = true;
                }
            }
        }
        
        hasStore[bb.get()] = storeFound;
        hasLoad[bb.get()] = loadFound;
    }

    // 2. 初始化活跃性集合
    std::set<sysy::BasicBlock*> liveOutBlocks;
    for (auto& bb : func->getBasicBlocks()) {
        if (hasLoad[bb.get()]) {
            liveOutBlocks.insert(bb.get());
        }
    }

    // 3. 迭代计算活跃性 (后向数据流分析)
    bool changed = true;
    int iteration = 0;
    const int MAX_ITERATIONS = 100; // 防止无限循环
    
    while (changed && iteration < MAX_ITERATIONS) {
        changed = false;
        iteration++;
        
        for (auto& bb_ptr : func->getBasicBlocks()) {
            auto bb = bb_ptr.get();
            
            // 计算块的live-out: 后继块的live-in的并集
            std::set<sysy::BasicBlock*> newLiveOut;
            for (auto succ : bb->getSuccessors()) {
                if (liveInBlocks.count(succ)) {
                    newLiveOut.insert(succ);
                }
            }
            
            // 计算块的live-in:
            // live-in = (hasLoad && !storeAfterLoad) || 
            //            (!hasStore && live-out)
            bool storeAfterLoad = false;
            bool seenLoad = false;
            
            // 检查store是否在最后一个load之后
            for (auto& inst : bb->getInstructions()) {
                if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                    if (load->getPointer() == alloca) {
                        seenLoad = true;
                    }
                } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                    if (store->getPointer() == alloca && seenLoad) {
                        storeAfterLoad = true;
                    }
                }
            }
            
            bool newLiveIn = false;
            if (hasLoad[bb] && !storeAfterLoad) {
                // 块中有load且没有store在load之后
                newLiveIn = true;
            } else if (!hasStore[bb] && !newLiveOut.empty()) {
                // 块中没有store但有活跃的后继
                newLiveIn = true;
            }
            
            // 更新变化
            if (newLiveIn != (liveInBlocks.count(bb) > 0)) {
                changed = true;
                if (newLiveIn) {
                    liveInBlocks.insert(bb);
                } else {
                    liveInBlocks.erase(bb);
                }
            }
        }
    }

    // 4. 添加必要的phi节点位置
    std::set<sysy::BasicBlock*> phiBlocks;
    
    // 4.1 控制流合并点需要phi节点
    for (auto block : liveInBlocks) {
        if (block->getPredecessors().size() > 1) {
            phiBlocks.insert(block);
        }
    }
    
    // 4.2 确保循环头包含phi节点
    for (auto& bb : func->getBasicBlocks()) {
        if (isLoopHeader(bb.get())) {
            bool hasUseInLoop = false;
            auto loopBlocks = getLoopBlocks(bb.get());
            
            for (auto blk : loopBlocks) {
                if (liveInBlocks.count(blk)) {
                    hasUseInLoop = true;
                    break;
                }
            }
            
            if (hasUseInLoop) {
                phiBlocks.insert(bb.get());
            }
        }
    }

    // 5. 合并结果
    liveInBlocks.insert(phiBlocks.begin(), phiBlocks.end());
    
    // ====== 调试输出：活跃块分析结果 ======
    std::cout << "[mem2reg] 变量 ";
    if (alloca->hasName()) std::cout << alloca->getName();
    else std::cout << "unnamed";
    std::cout << " 的活跃块分析 (迭代次数: " << iteration << "): {";
    bool first = true;
    for (auto block : liveInBlocks) {
        if (!first) std::cout << ", ";
        std::cout << (block->hasName() ? block->getName() : "unnamed");
        first = false;
    }
    std::cout << "}" << std::endl;
    // ====== 调试输出结束 ======
    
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
    
    // ====== 删除前驱后继调试输出，改为支配树信息输出 ======
    // 构建支配树
    DominatorTree domTree(function);
    domTree.build();
    
    // 调试输出：打印所有基本块的支配边界
    std::cout << "[mem2reg] 支配边界信息:" << std::endl;
    for (auto& block_ptr : function->getBasicBlocks()) {
        auto block = block_ptr.get();
        auto it = domTree.getDominanceFrontier().find(block);
        if (it != domTree.getDominanceFrontier().end() && !it->second.empty()) {
            std::cout << "  " << (block->hasName() ? block->getName() : "unnamed") << " -> {";
            bool first = true;
            for (auto dfBlock : it->second) {
                if (!first) std::cout << ", ";
                std::cout << (dfBlock->hasName() ? dfBlock->getName() : "unnamed");
                first = false;
            }
            std::cout << "}" << std::endl;
        }
    }
    
    // 2. 收集可提升的alloca指令
    std::vector<sysy::AllocaInst*> candidates;
    collectCandidates(function, candidates);

    // 3. 处理每个候选alloca
    std::map<sysy::AllocaInst*, VariableState> states;
    std::vector<sysy::AllocaInst*> multiStoreAllocas; // 存储需要完整mem2reg的alloca
    
    for (auto alloca : candidates) {
        bool isSingleStore = hasSingleStore(alloca);
        
        if (isSingleStore) {
            if (optimizeSingleStoreAlloca(alloca, domTree)) {
                changed = true;
            } else {
                multiStoreAllocas.push_back(alloca); // 单一store优化失败时，也要添加到多store处理列表
                insertPhiNodes(alloca, function, domTree); // 插入Phi节点
            }
        } else {
            multiStoreAllocas.push_back(alloca); // 记录需要完整处理的alloca
            insertPhiNodes(alloca, function, domTree); // 插入Phi节点
        }
    }

    // 4. 修复：先完成重命名，再删除指令
    if (!multiStoreAllocas.empty()) {
        renameVariables(function, multiStoreAllocas, states, domTree);
        changed = true;
    }

    // 5. 修复：在重命名完成后收集并删除死亡指令
    std::vector<sysy::Instruction*> toRemove;
    for (auto& [alloca, state] : states) {
        toRemove.insert(toRemove.end(), 
                       state.deadInstructions.begin(),
                       state.deadInstructions.end());
    }
    removeDeadInstructions(function, toRemove);
    
    // 6. 删除未使用的alloca
    removeUnusedAlloca(function);
    
    return changed;
}

// 新增：循环检测相关方法实现
bool Mem2RegPass::isLoopHeader(sysy::BasicBlock* block) {
    if (!block) return false;
    
    // 检查是否有回边指向这个块
    for (auto pred : block->getPredecessors()) {
        if (pred == block) continue; // 自环
        
        // 检查pred是否支配block（回边条件）
        // 这里需要更准确的支配关系检查
        // 简化处理：检查是否有回边
        for (auto succ : pred->getSuccessors()) {
            if (succ == block) {
                // 进一步检查：pred是否在block的支配树中
                // 如果pred支配block，那么这是一个真正的回边
                return true;
            }
        }
    }
    return false;
}

bool Mem2RegPass::isLoopLatch(sysy::BasicBlock* block) {
    if (!block) return false;
    
    // 检查是否是循环的latch块（有回边到循环头）
    for (auto succ : block->getSuccessors()) {
        if (isLoopHeader(succ)) {
            return true;
        }
    }
    return false;
}

bool Mem2RegPass::isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header) {
    if (!block || !header) return false;
    
    // 简化实现：检查block是否在header的循环中
    // 实际应该使用更复杂的循环分析
    if (block == header) return true;
    
    // 修复：更准确的循环检测
    // 只有当header是真正的循环头，且block在循环体中时，才返回true
    if (!isLoopHeader(header)) {
        return false; // 如果header不是循环头，那么block不可能在循环中
    }
    
    // 检查block是否可以通过header到达，但排除header本身
    set<sysy::BasicBlock*> visited;
    queue<sysy::BasicBlock*> queue;
    
    // 从header的后继开始，而不是从header开始
    for (auto succ : header->getSuccessors()) {
        if (succ != header) { // 避免自环
            queue.push(succ);
        }
    }
    
    while (!queue.empty()) {
        auto current = queue.front();
        queue.pop();
        
        if (current == block) return true;
        if (visited.insert(current).second) {
            for (auto succ : current->getSuccessors()) {
                // 避免回到header，除非是真正的回边
                if (succ != header || current == header) {
                    queue.push(succ);
                }
            }
        }
    }
    return false;
}

std::set<sysy::BasicBlock*> Mem2RegPass::getLoopBlocks(sysy::BasicBlock* header) {
    std::set<sysy::BasicBlock*> loopBlocks;
    if (!header) return loopBlocks;
    
    // 简化实现：收集循环中的所有块
    queue<sysy::BasicBlock*> queue;
    queue.push(header);
    
    while (!queue.empty()) {
        auto block = queue.front();
        queue.pop();
        
        if (loopBlocks.insert(block).second) {
            for (auto succ : block->getSuccessors()) {
                if (isInLoop(succ, header)) {
                    queue.push(succ);
                }
            }
        }
    }
    
    return loopBlocks;
}

}  // namespace pass 