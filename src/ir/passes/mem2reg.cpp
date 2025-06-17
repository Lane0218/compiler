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
/*
void Mem2RegPass::renameVariables(sysy::BasicBlock* block, sysy::AllocaInst* alloca, 
                             map<sysy::AllocaInst*, VariableState>& states, 
                             sysy::Function* func, DominatorTree& domTree) {
    std::cout << "开始处理变量: " << alloca->getName() << std::endl;
    
    // 使用支配树顺序进行遍历
    queue<sysy::BasicBlock*> worklist;
    set<sysy::BasicBlock*> visited;
    map<sysy::BasicBlock*, map<sysy::AllocaInst*, vector<sysy::Value*>>> incomingVals;
    
    // 初始化
    worklist.push(func->getEntryBlock());
    visited.insert(func->getEntryBlock());
    
    std::cout << "初始化入口块" << std::endl;
    
    // 在入口块中查找所有变量的初始值
    for (auto& inst : func->getEntryBlock()->getInstructions()) {
        std::cout << "检查指令: ";
        inst->print(std::cout);
        std::cout << std::endl;
        
        if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
            std::cout << "找到store指令" << std::endl;
            auto storeAlloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer());
            if (storeAlloca) {
                std::cout << "store指令指向alloca: " << storeAlloca->getName() << std::endl;
                if (states.count(storeAlloca)) {
                    std::cout << "alloca在states中" << std::endl;
                    Value* initialValue = store->getValue();
                    states[storeAlloca].deadInstructions.insert(store);
                    incomingVals[func->getEntryBlock()][storeAlloca].push_back(initialValue);
                    std::cout << "添加初始值到incomingVals" << std::endl;
                }
            }
        }
    }
    
    // 为没有初始值的变量设置默认值
    for (auto& [alloca, state] : states) {
        std::cout << "检查变量 " << alloca->getName() << " 的初始值" << std::endl;
        if (incomingVals[func->getEntryBlock()][alloca].empty()) {
            std::cout << "设置默认初始值" << std::endl;
            incomingVals[func->getEntryBlock()][alloca].push_back(getUndefValue(alloca->getType()));
        }
    }
    
    while (!worklist.empty()) {
        sysy::BasicBlock* currentBlock = worklist.front();
        worklist.pop();
        
        std::cout << "处理基本块: " << currentBlock->getName() << std::endl;
        
        // 处理当前块中的所有phi节点
        for (auto& inst : currentBlock->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                std::cout << "处理phi节点" << std::endl;
                auto phiAlloca = phi->getAlloca();
                if (phiAlloca && states.count(phiAlloca)) {
                    std::cout << "phi节点关联的alloca: " << phiAlloca->getName() << std::endl;
                    // 添加前驱值
                    for (auto pred : currentBlock->getPredecessors()) {
                        std::cout << "检查前驱块: " << pred->getName() << std::endl;
                        if (!incomingVals[pred][phiAlloca].empty()) {
                            std::cout << "添加前驱值" << std::endl;
                            phi->addIncoming(incomingVals[pred][phiAlloca].back(), pred);
                        }
                    }
                    // 将phi节点的值加入当前块的值栈
                    incomingVals[currentBlock][phiAlloca].push_back(phi);
                }
            } else {
                break;
            }
        }
        
        // 处理其他指令
        for (auto& inst : currentBlock->getInstructions()) {
            std::cout << "处理指令: ";
            inst->print(std::cout);
            std::cout << std::endl;
            
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                std::cout << "处理load指令" << std::endl;
                auto loadAlloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                if (loadAlloca) {
                    std::cout << "load指令指向alloca: " << loadAlloca->getName() << std::endl;
                    if (states.count(loadAlloca) && !incomingVals[currentBlock][loadAlloca].empty()) {
                        std::cout << "替换load指令" << std::endl;
                        // 用当前值替换load指令
                        Value* newValue = incomingVals[currentBlock][loadAlloca].back();
                        
                        // 如果新值是常量，确保使用正确的ConstantValue对象
                        if (auto constVal = dynamic_cast<sysy::ConstantValue*>(newValue)) {
                            std::cout << "处理常量值" << std::endl;
                            if (constVal->isI32()) {
                                newValue = sysy::ConstantValue::get(constVal->getInt());
                            } else if (constVal->isFloat()) {
                                newValue = sysy::ConstantValue::get(constVal->getFloat());
                            } else if (constVal->isI1()) {
                                newValue = sysy::ConstantValue::get(constVal->getBool());
                            }
                        }
                        
                        // 安全地替换所有使用
                        std::vector<Use*> usesToReplace;
                        for (auto& use : load->getUses()) {
                            usesToReplace.push_back(use);
                        }
                        
                        std::cout << "替换使用点，数量: " << usesToReplace.size() << std::endl;
                        for (auto use : usesToReplace) {
                            if (use && use->getUser() && use->getIndex() < use->getUser()->getNumOperands()) {
                                std::cout << "替换使用点: ";
                                use->getUser()->print(std::cout);
                                std::cout << " 操作数 " << use->getIndex() << std::endl;
                                use->getUser()->setOperand(use->getIndex(), newValue);
                            }
                        }
                        
                        states[loadAlloca].deadInstructions.insert(load);
                    }
                }
            } else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                std::cout << "处理store指令" << std::endl;
                auto storeAlloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer());
                if (storeAlloca && states.count(storeAlloca)) {
                    std::cout << "store指令指向alloca: " << storeAlloca->getName() << std::endl;
                    // 更新当前值
                    Value* storeValue = store->getValue();
                    if (auto constVal = dynamic_cast<sysy::ConstantValue*>(storeValue)) {
                        std::cout << "处理常量值" << std::endl;
                        if (constVal->isI32()) {
                            storeValue = sysy::ConstantValue::get(constVal->getInt());
                        } else if (constVal->isFloat()) {
                            storeValue = sysy::ConstantValue::get(constVal->getFloat());
                        } else if (constVal->isI1()) {
                            storeValue = sysy::ConstantValue::get(constVal->getBool());
                        }
                    }
                    incomingVals[currentBlock][storeAlloca].push_back(storeValue);
                    states[storeAlloca].deadInstructions.insert(store);
                }
            } else if (auto binary = dynamic_cast<sysy::BinaryInst*>(inst.get())) {
                std::cout << "处理二元指令" << std::endl;
                // 检查操作数是否需要替换
                for (int i = 0; i < 2; i++) {
                    if (auto load = dynamic_cast<sysy::LoadInst*>(binary->getOperand(i))) {
                        std::cout << "检查操作数 " << i << std::endl;
                        auto loadAlloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                        if (loadAlloca && states.count(loadAlloca) && !incomingVals[currentBlock][loadAlloca].empty()) {
                            std::cout << "替换操作数 " << i << std::endl;
                            Value* newValue = incomingVals[currentBlock][loadAlloca].back();
                            if (auto constVal = dynamic_cast<sysy::ConstantValue*>(newValue)) {
                                if (constVal->isI32()) {
                                    newValue = sysy::ConstantValue::get(constVal->getInt());
                                } else if (constVal->isFloat()) {
                                    newValue = sysy::ConstantValue::get(constVal->getFloat());
                                } else if (constVal->isI1()) {
                                    newValue = sysy::ConstantValue::get(constVal->getBool());
                                }
                            }
                            binary->setOperand(i, newValue);
                        }
                    }
                }
            }
        }
        
        // 按照支配树顺序添加后继
        for (auto succ : currentBlock->getSuccessors()) {
            if (visited.insert(succ).second) {  // 如果成功插入（即之前未访问过）
                std::cout << "添加后继块: " << succ->getName() << std::endl;
                worklist.push(succ);
            }
        }
    }
    
    std::cout << "变量 " << alloca->getName() << " 处理完成" << std::endl;
}
*/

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
    std::cout << "开始重命名变量..." << std::endl;
    
    // 1. 初始化每个变量的值栈
    map<sysy::AllocaInst*, stack<sysy::Value*>> currentValues;
    for (auto alloca : candidates) {
        std::cout << "初始化变量: " << alloca->getName() << std::endl;
        currentValues[alloca].push(getUndefValue(alloca->getType()));
    }

    // 2. 获取支配树顺序
    vector<sysy::BasicBlock*> blocks;
    domTree.getDominanceOrder(blocks);
    std::cout << "获取到 " << blocks.size() << " 个基本块" << std::endl;

    // 3. 遍历所有基本块
    for (auto block : blocks) {
        std::cout << "\n处理基本块: " << block->getName() << std::endl;
        
        // 3.1 处理phi节点
        for (auto& inst : block->getInstructions()) {
            if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                std::cout << "处理phi节点" << std::endl;
                auto alloca = phi->getAlloca();
                if (!alloca) {
                    std::cout << "警告：phi节点没有关联的alloca" << std::endl;
                    continue;
                }
                std::cout << "phi节点关联的alloca: " << alloca->getName() << std::endl;
                currentValues[alloca].push(phi);
            } else break;
        }

        // 3.2 处理普通指令
        for (auto& inst : block->getInstructions()) {
            std::cout << "\n处理指令: ";
            inst->print(std::cout);
            std::cout << std::endl;
            
            if (auto load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer());
                if (!alloca) continue;
                
                if (currentValues.count(alloca)) {
                    Value* newValue = currentValues[alloca].top();
                    std::cout << "[Mem2Reg] 替换 load 指令: " << load->getName() 
                              << " -> 新值: " << newValue->getName()
                              << std::endl;
                    
                    const auto& uses = load->getUses();
                    std::vector<Use*> usesToReplace(uses.begin(), uses.end());
                    
                    for (auto use : usesToReplace) {
                        if (use && use->getUser()) {
                            Instruction* userInst = dynamic_cast<Instruction*>(use->getUser());
                            if (userInst) {
                                std::cout << "  [Mem2Reg] 替换使用点: " << userInst->getName()
                                          << " 操作数 " << use->getIndex()
                                          << std::endl;
                                
                                userInst->setOperand(use->getIndex(), newValue);
                                
                                std::cout << "  [Mem2Reg] 替换后: " << userInst->getName()
                                          << " 操作数 " << use->getIndex()
                                          << std::endl;
                            }
                        }
                    }
                    states[alloca].deadInstructions.insert(load);
                }
            }
            else if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                auto alloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer());
                if (alloca && states.count(alloca)) {
                    Value* storeValue = store->getValue();
                    std::cout << "[Mem2Reg] 处理 store 指令: " << store->getName()
                              << " 存储值: " << storeValue->getName()
                              << " 到 alloca: " << alloca->getName()
                              << std::endl;
                    
                    currentValues[alloca].push(storeValue);
                    states[alloca].deadInstructions.insert(store);
                }
            }
        }

        // 3.3 设置后继phi节点的输入
        for (auto succ : block->getSuccessors()) {
            std::cout << "\n处理后继块: " << succ->getName() << std::endl;
            for (auto& inst : succ->getInstructions()) {
                if (auto phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                    std::cout << "处理后继phi节点" << std::endl;
                    auto alloca = phi->getAlloca();
                    if (!alloca) {
                        std::cout << "警告：后继phi节点没有关联的alloca" << std::endl;
                        continue;
                    }
                    std::cout << "后继phi节点关联的alloca: " << alloca->getName() << std::endl;
                    if (currentValues.count(alloca)) {
                        std::cout << "添加phi节点的输入" << std::endl;
                        phi->addIncoming(currentValues[alloca].top(), block);
                    }
                } else break;
            }
        }
    }
    std::cout << "变量重命名完成" << std::endl;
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
        std::cerr << "错误：alloca为空" << std::endl;
        return false;
    }

    int storeCount = 0;
    try {
        std::cout << "检查alloca: " << (alloca->hasName() ? alloca->getName() : "unnamed") << std::endl;
        std::cout << "使用点数量: " << alloca->getUses().size() << std::endl;
        
        for (auto use : alloca->getUses()) {
            if (!use) {
                std::cout << "  [警告] 发现空的使用点" << std::endl;
                continue;
            }
            
            auto user = use->getUser();
            if (!user) {
                std::cout << "  [警告] 使用点的用户为空" << std::endl;
                continue;
            }
            
            // 输出用户类型信息
            auto userKind = user->getKind();
            std::string userKindStr;
            switch(userKind) {
                case Value::kAdd: userKindStr = "Add"; break;
                case Value::kSub: userKindStr = "Sub"; break;
                case Value::kMul: userKindStr = "Mul"; break;
                case Value::kDiv: userKindStr = "Div"; break;
                case Value::kRem: userKindStr = "Rem"; break;
                case Value::kAlloca: userKindStr = "Alloca"; break;
                case Value::kLoad: userKindStr = "Load"; break;
                case Value::kStore: userKindStr = "Store"; break;
                case Value::kConstant: userKindStr = "Constant"; break;
                case Value::kGlobal: userKindStr = "Global"; break;
                case Value::kGetElementPtr: userKindStr = "GetElementPtr"; break;
                case Value::kPhi: userKindStr = "Phi"; break;
                default: userKindStr = "Unknown";
            }
            
            std::cout << "  用户: " << (user->hasName() ? user->getName() : "unnamed") 
                      << " (类型: " << userKindStr << ")" << std::endl;
            
            if (auto store = dynamic_cast<sysy::StoreInst*>(user)) {
                if (store->getPointer() == alloca) {
                    storeCount++;
                    std::cout << "  找到store指令，当前计数: " << storeCount << std::endl;
                }
            }
        }
    } catch (const std::exception& e) {
        std::cerr << "错误：遍历使用点时发生异常: " << e.what() << std::endl;
        return false;
    } catch (...) {
        std::cerr << "错误：遍历使用点时发生未知异常" << std::endl;
        return false;
    }
    
    std::cout << "最终store指令数量: " << storeCount << std::endl;
    return storeCount == 1;
}

bool Mem2RegPass::optimizeSingleStoreAlloca(sysy::AllocaInst* alloca, DominatorTree& domTree) {
    sysy::StoreInst* store = nullptr;
    std::vector<sysy::LoadInst*> loads;
    bool canOptimize = true;

    // 第一次遍历：收集所有需要的信息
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
    }

    if (!store || !canOptimize) return false;

    // 获取store的值
    Value* storeValue = store->getValue();
    if (!storeValue) return false;

    // 检查所有load指令
    for (auto load : loads) {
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
        std::cout << "[Mem2Reg] 开始优化单一定义 alloca: " << alloca->getName() << std::endl;
        
        // 替换所有load指令
        for (auto load : loads) {
            std::cout << "[Mem2Reg] 替换 load 指令: " << load->getName() 
                      << " -> store值: " << storeValue->getName() << std::endl;
            
            // 收集所有使用点
            const auto& uses = load->getUses();
            std::vector<Use*> usesToReplace(uses.begin(), uses.end());
            
            // 执行替换
            for (auto use : usesToReplace) {
                if (use && use->getUser()) {
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        std::cout << "[Mem2Reg] 替换使用点: " << userInst->getName()
                                  << " 操作数 " << use->getIndex() << std::endl;
                        
                        userInst->setOperand(use->getIndex(), storeValue);
                        
                        std::cout << "[Mem2Reg] 替换后: " << userInst->getName() << std::endl;
                    }
                }
            }
            
            // 删除load指令
            if (auto parent = load->getParent()) {
                std::cout << "[Mem2Reg] 删除 load 指令: " << load->getName() << std::endl;
                auto& instList = parent->getInstructions();
                for (auto it = instList.begin(); it != instList.end(); ++it) {
                    if (it->get() == load) {
                        instList.erase(it);
                        break;
                    }
                }
            }
        }

        // 删除store指令
        if (auto parent = store->getParent()) {
            std::cout << "[Mem2Reg] 删除 store 指令" << std::endl;
            auto& instList = parent->getInstructions();
            for (auto it = instList.begin(); it != instList.end(); ++it) {
                if (it->get() == store) {
                    instList.erase(it);
                    break;
                }
            }
        }

        // 删除alloca指令
        if (auto parent = alloca->getParent()) {
            std::cout << "[Mem2Reg] 删除 alloca 指令: " << alloca->getName() << std::endl;
            auto& instList = parent->getInstructions();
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
                                DominatorTree& domTree) {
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
                if (phiBlocks.insert(frontier).second) {
                    // 创建phi节点
                    auto phi = new sysy::PhiInst(alloca->getType()->as<sysy::PointerType>()->getBaseType(), frontier);
                    phi->setAlloca(alloca);
                    frontier->getInstructions().push_front(std::unique_ptr<sysy::Instruction>(phi));
                    worklist.insert(frontier);
                }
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

bool Mem2RegPass::runOnFunction(sysy::Function *function) {
    std::cout << "[Mem2Reg] 开始处理函数: " << function->getName() << std::endl;
    bool changed = false;

    // 1. 构建支配树
    DominatorTree domTree(function);
    domTree.build();

    // 2. 移除没有 users 的 alloca
    for (auto& bb : function->getBasicBlocks()) {
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto alloca = dynamic_cast<sysy::AllocaInst*>(it->get())) {
                if (alloca->getUses().empty()) {
                    std::cout << "[Mem2Reg] 删除未使用的 alloca: " << alloca->getName() << std::endl;
                    it = instList.erase(it);
                    changed = true;
                    continue;
                }
            }
            ++it;
        }
    }

    // 3. 处理单一定义的 alloca
    for (auto& bb : function->getBasicBlocks()) {
        auto& instList = bb->getInstructions();
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto alloca = dynamic_cast<sysy::AllocaInst*>(it->get())) {
                if (hasSingleStore(alloca)) {
                    std::cout << "[Mem2Reg] 发现单一定义 alloca: " << alloca->getName() << std::endl;
                    if (optimizeSingleStoreAlloca(alloca, domTree)) {
                        std::cout << "[Mem2Reg] 成功优化单一定义 alloca: " << alloca->getName() << std::endl;
                        changed = true;
                        continue;
                    }
                }
            }
            ++it;
        }
    }

    // 4. 处理同一基本块内的 alloca 使用
    for (auto& bb : function->getBasicBlocks()) {
        std::map<sysy::AllocaInst*, sysy::Value*> currentValues;
        auto& instList = bb->getInstructions();

        // 第一次遍历：收集所有 store 指令的值
        for (auto& inst : instList) {
            if (auto store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                if (auto alloca = dynamic_cast<sysy::AllocaInst*>(store->getPointer())) {
                    currentValues[alloca] = store->getValue();
                }
            }
        }

        // 第二次遍历：替换 load 指令
        for (auto it = instList.begin(); it != instList.end();) {
            if (auto load = dynamic_cast<sysy::LoadInst*>(it->get())) {
                if (auto alloca = dynamic_cast<sysy::AllocaInst*>(load->getPointer())) {
                    auto valueIt = currentValues.find(alloca);
                    if (valueIt != currentValues.end()) {
                        std::cout << "[Mem2Reg] 替换同一基本块内的 load: " << load->getName() 
                                  << " -> " << valueIt->second->getName() << std::endl;
                        
                        // 替换所有使用点
                        const auto& uses = load->getUses();
                        std::vector<Use*> usesToReplace(uses.begin(), uses.end());
                        for (auto use : usesToReplace) {
                            if (use && use->getUser()) {
                                if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                                    userInst->setOperand(use->getIndex(), valueIt->second);
                                }
                            }
                        }
                        
                        // 删除 load 指令
                        it = instList.erase(it);
                        changed = true;
                        continue;
                    }
                }
            }
            ++it;
        }
    }

    std::cout << "[Mem2Reg] 函数优化完成: " << function->getName() << std::endl;
    return changed;
}

}  // namespace pass