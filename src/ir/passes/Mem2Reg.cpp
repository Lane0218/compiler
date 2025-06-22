#include "ir/passes/Mem2Reg.h"
#include "ir/IR.h"

#include <algorithm>
#include <queue>
#include <iostream>
#include <unordered_set>
using namespace std;
using namespace sysy;
namespace IR {

// ================= 新增：安全的指令删除辅助方法 =================
void Mem2RegPass::removeInstruction(Instruction* inst) {
    if (!inst) return;
    
    if (auto block = inst->getParent()) {
        // 1. 断开所有操作数链接，确保use列表正确更新
        inst->dropAllUses();
        for (size_t i = 0; i < inst->getNumOperands(); ++i) {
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
        // 直接支配者 = 支配者集合（去掉自身）中编号最大的那个
        sysy::BasicBlock* idomCandidate = nullptr;
        int maxIdx = -1;
        for (auto dom : doms[block]) {
            if (dom == block) continue;
            int idx = blockIndexMap[dom];
            if (idx > maxIdx) {
                maxIdx = idx;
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
    
    // 对每个基本块计算其支配边界
    for (auto& block_ptr : function->getBasicBlocks()) {
        sysy::BasicBlock* bb = block_ptr.get();
        
        // 跳过入口块（没有前驱）
        if (bb == function->getEntryBlock()) {
            continue;
        }
        
        // 只处理有多个前驱的块（控制流合并点）
        if (bb->getPredecessors().size() < 2) {
            continue;
        }
        
        // 对每个前驱，向上遍历支配树
        for (auto pred : bb->getPredecessors()) {
            sysy::BasicBlock* runner = pred;
            
            // 从pred开始，沿着支配树向上遍历，直到到达bb的直接支配者或入口块
            while (runner != idom[bb] && runner != function->getEntryBlock()) {
                // runner支配pred，但不严格支配bb
                // 所以bb属于runner的支配边界
                dominanceFrontier[runner].insert(bb);
                
                // 继续向上遍历支配树
                auto it = idom.find(runner);
                if (it == idom.end() || !it->second) {
                    break; // 到达根节点
                }
                runner = it->second;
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

// ================= 新增：DFS 支配树遍历顺序 =================
void DominatorTree::getDominanceOrderDFS(std::vector<sysy::BasicBlock*>& order) {
    order.clear();
    if (!function || !function->getEntryBlock()) return;
    std::stack<sysy::BasicBlock*> stack;
    std::set<sysy::BasicBlock*> visited;
    stack.push(function->getEntryBlock());
    visited.insert(function->getEntryBlock());
    while (!stack.empty()) {
        auto block = stack.top();
        stack.pop();
        order.push_back(block);
        // 将子节点按逆序压栈，保证正序访问
        const auto& childrenList = getChildren(block);
        std::vector<sysy::BasicBlock*> reverseChildren(childrenList.rbegin(), childrenList.rend());
        for (auto child : reverseChildren) {
            if (visited.insert(child).second) {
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
    // ========== 新增：输出所有块的后继关系 ==========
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
    vector<sysy::BasicBlock*> blocks;
    for (auto& bb_ptr : function->getBasicBlocks()) {
        blocks.push_back(bb_ptr.get());
    }

    // 3. 遍历所有基本块
    for (auto block : blocks) {
        // ====== 分支点快照恢复（支持嵌套） ======
        // 先处理size>=2的情况（top-1）
        if (branchStack.size() >= 2) {
            auto& [prevBranchBlock, prevSavedState] = branchStack[branchStack.size() - 2];
            // 如果当前块是top-1分支点的后继
            //if (std::find(prevBranchBlock->getSuccessors().begin(), prevBranchBlock->getSuccessors().end(), block) != prevBranchBlock->getSuccessors().end()) 
            // 判断是不是直接支配者
                auto& idomMap = domTree.getIdom();
                if (idomMap.count(block) && idomMap.at(block) == prevBranchBlock){
                branchStack.pop_back();
                currentValues = prevSavedState;
            }
        }
        
        // 再处理栈顶分支点
        if (!branchStack.empty()) {
            auto& [branchBlock, savedState] = branchStack.back();
            // 判断是不是直接支配者
            auto& idomMap = domTree.getIdom();
            if (idomMap.count(block) && idomMap.at(block) == branchBlock) {
                currentValues = savedState;
            }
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
        }

        // 3.3 处理普通指令
        for (auto& inst : block->getInstructions()) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                if (!alloca || !currentValues.count(alloca) || currentValues[alloca].empty()) continue;
                
                // 直接替换为当前值
                Value* newValue = currentValues[alloca].top();
                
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
        if (block->getSuccessors().size() > 1) {
            // 保存当前currentValues快照
            branchStack.emplace_back(block, currentValues);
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
    if (storeBlock && isLoopHeader(storeBlock, domTree)) {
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
    if (!a || !b) {
        return false;
    }
    if (doms.find(b) == doms.end()) {
        return false;
    }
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
                             DominatorTree& domTree) 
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
        auto it = domTree.getDominanceFrontier().find(x);
        if (it == domTree.getDominanceFrontier().end()) continue;
        for (auto Y : it->second) {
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



const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& DominatorTree::getDominanceFrontier() const {
    return dominanceFrontier;
}

void Mem2RegPass::removeDeadInstructions(sysy::Function* func, 
                                       const std::vector<sysy::Instruction*>& toRemove) {
    for (auto inst : toRemove) {
        // 1. 断开 use/user 链
        inst->dropAllUses();
        for (size_t i = 0; i < inst->getNumOperands(); ++i) {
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

bool Mem2RegPass::runOnFunction(sysy::Function *function) {
    bool changed = false;
    
    // ====== 新增：预处理 - 删除没有load只有store的局部变量 ======
    std::vector<std::pair<sysy::AllocaInst*, std::vector<sysy::StoreInst*>>> toRemoveAllocas;
    
    // 1. 查找所有alloca指令（只在入口块中）
    auto entry = function->getEntryBlock();
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            // 只处理局部变量（非全局变量）
            if (alloca->getParent() && alloca->getParent()->getParent() == function) {
                std::vector<sysy::StoreInst*> stores;
                std::vector<sysy::LoadInst*> loads;
                
                // 2. 收集该alloca的所有store和load指令
                for (auto& bb2 : function->getBasicBlocks()) {
                    for (auto& inst2 : bb2->getInstructions()) {
                        if (auto store = dynamic_cast<sysy::StoreInst*>(inst2.get())) {
                            if (store->getPointer() == alloca) {
                                stores.push_back(store);
                            }
                        } else if (auto load = dynamic_cast<sysy::LoadInst*>(inst2.get())) {
                            if (load->getPointer() == alloca) {
                                loads.push_back(load);
                            }
                        }
                    }
                }
                
                // 3. 检查是否只有store没有load
                if (!stores.empty() && loads.empty()) {
                    toRemoveAllocas.emplace_back(alloca, stores);
                }
            }
        }
    }
    
    // 4. 删除这些alloca和对应的store指令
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
                        break;
                    } else {
                        ++it;
                    }
                }
            }
        }
        
        changed = true;
    }
    // ====== 预处理结束 ======
    
    // ====== 删除前驱后继调试输出，改为支配树信息输出 ======
    // 构建支配树
    DominatorTree domTree(function);
    domTree.build();
    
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

    return changed;
}

// 新增：循环检测相关方法实现
bool Mem2RegPass::isLoopHeader(sysy::BasicBlock* block, DominatorTree& domTree) {
    for (auto pred : block->getPredecessors()) {
        if (pred != block && domTree.dominates(block, pred)) {
            return true;
        }
    }
    return false;
}

bool Mem2RegPass::isLoopLatch(sysy::BasicBlock* block, DominatorTree& domTree) {
    if (!block) return false;
    
    // 检查是否是循环的latch块（有回边到循环头）
    for (auto succ : block->getSuccessors()) {
        if (isLoopHeader(succ, domTree)) {
            return true;
        }
    }
    return false;
}

bool Mem2RegPass::isInLoop(sysy::BasicBlock* block, sysy::BasicBlock* header, DominatorTree& domTree) {
    if (!block || !header) return false;
    
    // 简化实现：检查block是否在header的循环中
    // 实际应该使用更复杂的循环分析
    if (block == header) return true;
    
    // 修复：更准确的循环检测
    // 只有当header是真正的循环头，且block在循环体中时，才返回true
    if (!isLoopHeader(header, domTree)) {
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

std::set<sysy::BasicBlock*> Mem2RegPass::getLoopBlocks(sysy::BasicBlock* header, DominatorTree& domTree) {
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
                if (isInLoop(succ, header, domTree)) {
                    queue.push(succ);
                }
            }
        }
    }
    
    return loopBlocks;
}

// 判断是否是循环出口块
bool Mem2RegPass::isLoopExitBlock(sysy::BasicBlock* exitBlock, DominatorTree& domTree) {
    for (auto succ : exitBlock->getSuccessors()) {
        if (isLoopHeader(succ, domTree) && isInLoop(exitBlock, succ, domTree)) {
            return true;
        }
    }
    return false;
}

// 获取块所属的循环头
std::vector<sysy::BasicBlock*> Mem2RegPass::getLoopHeadersForExit(sysy::BasicBlock* exitBlock, DominatorTree& domTree) {
    std::vector<sysy::BasicBlock*> headers;
    for (auto& bb : exitBlock->getParent()->getBasicBlocks()) {
        if (isLoopHeader(bb.get(), domTree) && isInLoop(exitBlock, bb.get(), domTree)) {
            headers.push_back(bb.get());
        }
    }
    return headers;
}

// 查找循环头中变量的当前值
sysy::Value* Mem2RegPass::findLoopHeaderValue(sysy::BasicBlock* header, sysy::AllocaInst* alloca, DominatorTree& domTree) {
    for (auto& inst : header->getInstructions()) {
        if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            if (phi->getAlloca() == alloca) {
                return phi;
            }
        } else {
            break;
        }
    }
    return nullptr;
}

}  // namespace pass