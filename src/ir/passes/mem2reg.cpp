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
    while (changed) {
        changed = false;
        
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
        
        set<sysy::BasicBlock*> temp = doms[block];
        temp.erase(block);
        
        // 修正后的idom计算逻辑
        for (auto d : temp) {
            bool isIDom = true;
            for (auto d2 : temp) {
                if (d2 == d) continue;
                // 改为检查d2是否支配d（原逻辑检查方向错误）
                if (doms[d].count(d2) == 0) {
                    isIDom = false;
                    break;
                }
            }
            if (isIDom) {
                idom[block] = d;
                break;
            }
        }
    }
    
    // 仅在迭代结束后构建children映射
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

// ================= Mem2RegPass 修正 =================
void Mem2RegPass::renameVariables(sysy::BasicBlock* block, sysy::AllocaInst* alloca, 
                             map<sysy::AllocaInst*, VariableState>& states, 
                             sysy::Function* func, DominatorTree& domTree) {
    // 使用支配树顺序进行遍历
    queue<sysy::BasicBlock*> worklist;
    set<sysy::BasicBlock*> visited;
    map<sysy::BasicBlock*, vector<sysy::Value*>> incomingVals;
    
    std::cout << "开始处理变量: " << alloca->getName() << std::endl;
    
    // 初始化
    worklist.push(func->getEntryBlock());
    visited.insert(func->getEntryBlock());
    
    // 在入口块中查找初始值
    Value* initialValue = nullptr;
    sysy::StoreInst* initialStore = nullptr;
    for (auto& inst : func->getEntryBlock()->getInstructions()) {
        if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
            if (store->getPointer() == alloca) {
                initialValue = store->getValue();
                initialStore = store;
                states[alloca].deadInstructions.insert(store);
                break;
            }
        }
    }
    
    // 如果没有找到初始值，使用未定义值
    if (!initialValue) {
        if (initialStore) {
            initialValue = initialStore->getValue();
        } else {
            initialValue = getUndefValue(alloca->getType());
        }
    }
    
    // 初始化值栈
    incomingVals[func->getEntryBlock()].push_back(initialValue);
    
    while (!worklist.empty()) {
        sysy::BasicBlock* block = worklist.front();
        worklist.pop();
        
        std::cout << "处理基本块: " << block->getName() << std::endl;
        
        // 处理当前块
        // 处理phi节点
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                if (phi->getAlloca() == alloca) {
                    std::cout << "  处理phi节点" << std::endl;
                    // 添加前驱值
                    for (auto pred : block->getPredecessors()) {
                        if (!incomingVals[pred].empty()) {
                            std::cout << "    添加前驱值，来自块: " << pred->getName() << std::endl;
                            phi->addIncoming(incomingVals[pred].back(), pred);
                        }
                    }
                    // 将phi节点的值加入当前块的值栈
                    incomingVals[block].push_back(phi);
                }
            } else {
                break;
            }
        }
        
        // 处理其他指令
        for (auto& inst : block->getInstructions()) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                if (load->getPointer() == alloca) {
                    std::cout << "  处理load指令" << std::endl;
                    // 用当前值替换load指令
                    if (!incomingVals[block].empty()) {
                        std::cout << "    替换load指令，使用值: ";
                        incomingVals[block].back()->print(std::cout);
                        std::cout << std::endl;
                        std::cout << "    load指令操作数数量: " << load->getNumOperands() << std::endl;
                        
                        // 保存要替换的值
                        Value* newValue = incomingVals[block].back();
                        
                        // 收集所有使用
                        std::vector<Use*> usesToReplace;
                        for (auto& use : load->getUses()) {
                            usesToReplace.push_back(use);
                        }
                        
                        // 安全地替换所有使用
                        for (auto use : usesToReplace) {
                            if (use->getUser() && use->getIndex() < use->getUser()->getNumOperands()) {
                                use->getUser()->setOperand(use->getIndex(), newValue);
                            }
                        }
                        
                        states[alloca].deadInstructions.insert(load);
                    }
                }
            } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (store->getPointer() == alloca) {
                    std::cout << "  处理store指令" << std::endl;
                    // 更新当前值
                    std::cout << "    存储新值: ";
                    store->getValue()->print(std::cout);
                    std::cout << std::endl;
                    if (auto constVal = dynamic_cast<sysy::ConstantValue*>(store->getValue())) {
                        incomingVals[block].push_back(constVal);
                    } else {
                        incomingVals[block].push_back(store->getValue());
                    }
                    states[alloca].deadInstructions.insert(store);
                }
            }
        }
        
        // 按照支配树顺序添加后继
        vector<sysy::BasicBlock*> orderedSuccessors;
        for (auto succ : block->getSuccessors()) {
            if (!visited.count(succ)) {
                orderedSuccessors.push_back(succ);
            }
        }
        
        // 按照支配树顺序排序后继
        sort(orderedSuccessors.begin(), orderedSuccessors.end(),
             [&domTree](sysy::BasicBlock* a, sysy::BasicBlock* b) {
                 return domTree.dominates(a, b);
             });
        
        // 添加排序后的后继
        for (auto succ : orderedSuccessors) {
            std::cout << "  添加后继块: " << succ->getName() << std::endl;
            visited.insert(succ);
            worklist.push(succ);
        }
    }
    
    std::cout << "变量处理完成" << std::endl;
}

void Mem2RegPass::removeDeadInstructions(sysy::AllocaInst* alloca, 
                                    const set<sysy::Instruction*>& deadInstructions,
                                    sysy::Function* func) {
    // 删除所有死指令
    for (auto& block : func->getBasicBlocks()) {
        auto& instList = block->getInstructions();
        for (auto it = instList.begin(); it != instList.end(); ) {
            if (deadInstructions.count(it->get())) {
                it = instList.erase(it);
            } else {
                ++it;
            }
        }
    }
    
    // 删除alloca指令本身
    auto& entryInsts = func->getEntryBlock()->getInstructions();
    for (auto it = entryInsts.begin(); it != entryInsts.end(); ++it) {
        if (it->get() == alloca) {
            entryInsts.erase(it);
            break;
        }
    }
}

// 添加getChildren实现
const std::vector<sysy::BasicBlock*>& DominatorTree::getChildren(sysy::BasicBlock* block) const {
    static const std::vector<sysy::BasicBlock*> empty;
    auto it = children.find(block);
    if (it != children.end()) return it->second;
    return empty;
}


void DominatorTree::build() {
    computeDominance();
    computeDominanceFrontier();
}

bool DominatorTree::dominates(sysy::BasicBlock* a, sysy::BasicBlock* b) {
    return doms[b].count(a);
}

const std::map<sysy::BasicBlock*, std::set<sysy::BasicBlock*>>& DominatorTree::getDominanceFrontier() const {
    return dominanceFrontier;
}

void DominatorTree::setFunction(sysy::Function* func) {
    function = func;
}


void Mem2RegPass::collectCandidates(sysy::Function* function, std::vector<sysy::AllocaInst*>& candidates) {
    sysy::BasicBlock* entry = function->getEntryBlock();
    
    for (auto& inst : entry->getInstructions()) {
        if (auto alloca = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            // 检查是否可提升
            if (isAllocaPromotable(alloca)) {
                candidates.push_back(alloca);
            }
        }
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

void Mem2RegPass::insertPhiNodes(sysy::AllocaInst* alloca, sysy::Function* func, DominatorTree& domTree) {
    // 计算live-in blocks
    set<sysy::BasicBlock*> liveInBlocks = computeLiveInBlocks(alloca);
    
    // 计算支配边界
    set<sysy::BasicBlock*> worklist;
    set<sysy::BasicBlock*> phiBlocks;
    
    // 找到所有包含store指令的块
    for (auto use : alloca->getUses()) {
        if (auto store = dynamic_cast<sysy::StoreInst*>(use->getUser())) {
            if (store->getPointer() == alloca) {
                worklist.insert(store->getParent());
            }
        }
    }
    
    // 计算支配边界闭包
    while (!worklist.empty()) {
        sysy::BasicBlock* block = *worklist.begin();
        worklist.erase(worklist.begin());
        
        // 获取当前块的支配边界
        const auto& frontiers = domTree.getDominanceFrontier();
        auto it = frontiers.find(block);
        if (it != frontiers.end()) {
            for (auto frontier : it->second) {
                if (phiBlocks.insert(frontier).second && 
                    liveInBlocks.count(frontier)) {
                    // 创建phi节点
                    createPhiNode(frontier, alloca);
                    worklist.insert(frontier);
                }
            }
        }
    }
}

sysy::PhiInst* Mem2RegPass::createPhiNode(sysy::BasicBlock* block, sysy::AllocaInst* alloca) {
    // 创建phi指令
    auto phi = new sysy::PhiInst(alloca->getType()->as<sysy::PointerType>()->getBaseType(), block);
    phi->setAlloca(alloca);
    
    // 将phi指令插入到基本块的开头
    auto& instList = block->getInstructions();
    instList.push_front(std::unique_ptr<sysy::Instruction>(phi));
    
    return phi;
}

// 辅助函数：获取对应类型的未定义值
sysy::Value* Mem2RegPass::getUndefValue(sysy::Type* type) {
    if (auto ptrType = type->as<sysy::PointerType>()) {
        type = ptrType->getBaseType();
    }
    
    if (type->isI32()) return sysy::ConstantValue::get(0);
    if (type->isFloat()) return sysy::ConstantValue::get(0.0f);
    if (type->isI1()) return sysy::ConstantValue::get(0);
    return nullptr; // 处理其他类型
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

bool Mem2RegPass::runOnFunction(sysy::Function *function) {
    // 1. 构建支配树（局部变量）
    DominatorTree domTree(function);
    domTree.build();  // [1,3](@ref)
    
    // 2. 收集候选alloca指令（通过参数传递容器）
    std::vector<sysy::AllocaInst*> candidates;
    collectCandidates(function, candidates);  // [2,6,8](@ref)
    
    if (candidates.empty()) return false;
    
    // 3. 处理每个候选alloca
    for (auto alloca : candidates) {
        // 4. 插入PHI节点（显式传递支配树）
        insertPhiNodes(alloca, function, domTree);  // [1,4](@ref)
        
        // 5. 准备变量状态
        std::map<sysy::AllocaInst*, VariableState> states;
        states[alloca].stack.push(getUndefValue(alloca->getType()));
        
        // 6. 变量重命名（显式传递函数和支配树）
        renameVariables(function->getEntryBlock(), alloca, states, function, domTree);  // [3,4,9](@ref)
        
        // 7. 移除死指令
        removeDeadInstructions(alloca, states[alloca].deadInstructions, function);  // [3](@ref)
    }
    return true;
}

}  // namespace pass