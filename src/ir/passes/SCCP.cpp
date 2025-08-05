#include "passes/SCCP.h"
#include "Debug.h"
#include "IRPassInfo.h"



using namespace sysy;

namespace IRpass {

// 辅助函数：检查一个值是否依赖于指定的phi节点
bool isValueDependentOnPhi(Value* value, PhiInst* targetPhi, std::unordered_set<Value*>& visited) {
    if (!value || !targetPhi) return false;

    // 避免无限递归
    if (visited.find(value) != visited.end()) return false;
    visited.insert(value);

    // 如果值就是目标phi节点，返回true
    if (value == targetPhi) return true;

    // 如果值是指令，检查其操作数
    if (auto inst = dynamic_cast<Instruction*>(value)) {
        for (int i = 0; i < inst->getNumOperands(); i++) {
            if (isValueDependentOnPhi(inst->getOperand(i), targetPhi, visited)) {
                return true;
            }
        }
    }

    return false;
}

bool isValueDependentOnPhi(Value* value, PhiInst* targetPhi) {
    std::unordered_set<Value*> visited;
    return isValueDependentOnPhi(value, targetPhi, visited);
}

SCCPAnalysis::SCCPAnalysis(sysy::Function* func) : function(func) {
    constantPropagation = std::make_unique<ConstantPropagationAnalysis>(func);
}

void SCCPAnalysis::analyze() {
    if (!function) return;

    // 初始化状态
    constantPropagation->clearState();
    executableBlocks.clear();
    executableEdges.clear();

    // 为函数参数设置BOTTOM状态（非常数）
    if (!function->getBasicBlocks().empty()) {
        BasicBlock* entryBlock = function->getEntryBlock();
        for (auto& arg : entryBlock->getArguments()) {
            SCCPValueInfo bottomInfo;
            bottomInfo.state = ConstantPropagationValueState::BOTTOM;
            bottomInfo.constantValue = nullptr;
            constantPropagation->setValueState(arg.get(), bottomInfo);
            std::cerr << "[SCCP] 初始化函数参数: " << arg->getName() << " 为BOTTOM状态" << std::endl;
        }
    }
    
    // 清空工作列表
    while (!instWorkList.empty()) instWorkList.pop();
    while (!edgeWorkList.empty()) edgeWorkList.pop();
    
    // 标记入口基本块为可执行
    if (!function->getBasicBlocks().empty()) {
        BasicBlock* entry = function->getEntryBlock();
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "插入 entry block: " + std::to_string(reinterpret_cast<uintptr_t>(entry)) + " name=" + entry->getName());
        executableBlocks.insert(entry);

        // 先处理 phi 指令
        for (auto& inst : entry->getInstructions()) {
            if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                addInstructionToWorkList(phi);
            } else {
                break;
            }
        }
        // 再处理其它指令
        for (auto& inst : entry->getInstructions()) {
            if (!dynamic_cast<PhiInst*>(inst.get())) {
                addInstructionToWorkList(inst.get());
            }
        }
    }
    
    // 迭代处理工作列表直到收敛
    while (!instWorkList.empty() || !edgeWorkList.empty()) {
        // 处理指令工作列表
        while (!instWorkList.empty()) {
            Instruction* inst = instWorkList.front();
            instWorkList.pop();
            bool isExe = isExecutable(inst->getParent());
            if (isExe) {
                processInstruction(inst);
            }
        }
        
        // 处理边工作列表
        while (!edgeWorkList.empty()) {
            auto edge = edgeWorkList.front();
            edgeWorkList.pop();
            
            BasicBlock* to = edge.second;
            if (executableBlocks.find(to) == executableBlocks.end()) {
                // 新的可执行基本块
                executableBlocks.insert(to);
                
                // 先处理 phi 指令
                for (auto& inst : to->getInstructions()) {
                    if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                        addInstructionToWorkList(phi);
                    } else {
                        break;
                    }
                }
                // 再处理其它指令
                for (auto& inst : to->getInstructions()) {
                    if (!dynamic_cast<PhiInst*>(inst.get())) {
                        addInstructionToWorkList(inst.get());
                    }
                }
            } else {
                // 已可执行块，重新处理 phi
                for (auto& inst : to->getInstructions()) {
                    if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                        addInstructionToWorkList(phi);
                    } else {
                        break;
                    }
                }
            }
        }
    }
}

bool SCCPAnalysis::isExecutable(BasicBlock* bb) const {
    return executableBlocks.find(bb) != executableBlocks.end();
}

bool SCCPAnalysis::isExecutable(BasicBlock* from, BasicBlock* to) const {
    auto edge = std::make_pair(from, to);
    return executableEdges.find(edge) != executableEdges.end();
}

SCCPValueInfo SCCPAnalysis::getValueInfo(Value* value) {
    return constantPropagation->getValueInfo(value);
}

SCCPValueInfo SCCPAnalysis::meetValues(const SCCPValueInfo& a, const SCCPValueInfo& b) {
    return constantPropagation->meetValues(a, b);
}

SCCPValueInfo SCCPAnalysis::foldLoadInst(LoadInst* inst) {
    // 直接调用常量传播分析器的foldLoadInst方法
    return constantPropagation->foldLoadInst(inst);
}

void SCCPAnalysis::processInstruction(Instruction* inst) {
    if (!inst) return;

    if (auto phi = dynamic_cast<PhiInst*>(inst)) {
        processPhiInstruction(phi);
        return; // Phi 指令特殊处理后直接返回
    }

    if (inst->isTerminator()) {
        processBranchInstruction(inst);
        return; // 终结指令处理后直接返回
    }

    // 使用常量传播模块处理普通指令
    SCCPValueInfo newInfo;

    if (auto binary = dynamic_cast<BinaryInst*>(inst)) {
        if (inst->getKind() >= Value::kICmpEQ && inst->getKind() <= Value::kFCmpGE) {
            newInfo = constantPropagation->foldCmpInst(binary);
        } else {
            newInfo = constantPropagation->foldBinaryInst(binary);
        }
    } else if (auto unary = dynamic_cast<UnaryInst*>(inst)) {
        if (inst->getKind() == Value::kFtoI || inst->getKind() == Value::kIToF) {
            newInfo = constantPropagation->foldCastInst(inst);
        } else {
            newInfo = constantPropagation->foldUnaryInst(unary);
        }
    } else if (auto load = dynamic_cast<LoadInst*>(inst)) {
        // 尝试处理从全局常量数组的加载
        newInfo = foldLoadInst(load);
    } else {
        // 其他指令（如 Call, Store, GEP等）保守处理
        newInfo.markBottom();
    }

    // 更新值状态到常量传播模块
    auto oldInfo = constantPropagation->getValueInfo(inst);
    SCCPValueInfo meetResult = meetValues(oldInfo, newInfo);

    if (meetResult.state != oldInfo.state ||
        meetResult.constantValue != oldInfo.constantValue) {
        constantPropagation->setValueState(inst, meetResult);
        for (auto& use : inst->getUses()) {
            if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                addInstructionToWorkList(userInst);
            }
        }
    }
}

void SCCPAnalysis::processPhiInstruction(PhiInst* phi) {
    if (!phi) return;

    // 添加调试输出
    if (phi->getName().find("_phi") != std::string::npos) {
        std::cerr << "[SCCP] 处理PHI节点: " << phi->getName() << std::endl;
    }

    SCCPValueInfo resultInfo;
    bool hasExecutableInput = false;
    for (int i = 0; i < phi->getNumIncomings(); i++) {
        BasicBlock* incomingBB = phi->getIncomingBlock(i);
        Value* incomingValue = phi->getIncomingValue(i);
        // 只检查前驱块是否可执行
        if (isExecutable(incomingBB)) {
            hasExecutableInput = true;
            SCCPValueInfo incomingInfo = getValueInfo(incomingValue);

            // 添加调试输出
            if (phi->getName().find("_phi") != std::string::npos) {
                std::cerr << "[SCCP]   incoming[" << i << "]: " << incomingValue << " from " << incomingBB->getName()
                         << " state=" << (incomingInfo.isTop() ? "TOP" : incomingInfo.isConstant() ? "CONST" : "BOTTOM") << std::endl;
            }

            resultInfo = meetValues(resultInfo, incomingInfo);
        }
    }
    if (!hasExecutableInput) {
        return; // 保持 TOP 状态
    }

    // 更新值状态到常量传播模块
    auto oldInfo = constantPropagation->getValueInfo(phi);
    SCCPValueInfo meetResult = meetValues(oldInfo, resultInfo);

    // 添加调试输出
    if (phi->getName().find("_phi") != std::string::npos) {
        std::cerr << "[SCCP]   结果: " << phi->getName()
                 << " old_state=" << (oldInfo.isTop() ? "TOP" : oldInfo.isConstant() ? "CONST" : "BOTTOM")
                 << " new_state=" << (meetResult.isTop() ? "TOP" : meetResult.isConstant() ? "CONST" : "BOTTOM") << std::endl;
    }

    if (meetResult.state != oldInfo.state ||
        meetResult.constantValue != oldInfo.constantValue) {
        constantPropagation->setValueState(phi, meetResult);
        for (auto& use : phi->getUses()) {
            if(use&&use->getUser()){
                if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    addInstructionToWorkList(userInst);
                }
            }
        }
    }
}

void SCCPAnalysis::processBranchInstruction(Instruction* branch) {
    if (!branch) return;
    
    if (branch->getKind() == Value::kBr) {
        // 无条件分支
        auto uncondBr = static_cast<UncondBrInst*>(branch);
        BasicBlock* target = uncondBr->getBlock();
        addEdgeToWorkList(branch->getParent(), target);
    } else if (branch->getKind() == Value::kCondBr) {
        // 条件分支
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 处理条件分支: " + branch->getParent()->getName());
        if(branch->getParent()->getName()=="if.cond.1"){
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "1");
        }
        auto condBr = static_cast<CondBrInst*>(branch);
        Value* condition = condBr->getCondition();
        SCCPValueInfo condInfo = getValueInfo(condition);

        if (condInfo.isConstant()) {
            // 条件是常量，只有一个分支可执行
            auto constCond = static_cast<ConstantValue*>(condInfo.constantValue);
            bool condValue = (constCond->getBool());
            BasicBlock* target = condValue ? condBr->getThenBlock() : condBr->getElseBlock();
            addEdgeToWorkList(branch->getParent(), target);
        } else  {
            // 条件不确定，两个分支都可能执行
            addEdgeToWorkList(branch->getParent(), condBr->getThenBlock());
            addEdgeToWorkList(branch->getParent(), condBr->getElseBlock());
        }
        // TOP 状态不处理，等待条件变为确定
    }
}

void SCCPAnalysis::addInstructionToWorkList(Instruction* inst) {
    if (inst) {
        instWorkList.push(inst);
    }
}

void SCCPAnalysis::addEdgeToWorkList(BasicBlock* from, BasicBlock* to) {
    if (from && to) {
        auto edge = std::make_pair(from, to);
        if (executableEdges.find(edge) == executableEdges.end()) {
            executableEdges.insert(edge);
            edgeWorkList.push(edge);
        }
    }
}

void SCCPAnalysis::cleanupAfterBlockDeletion(const std::vector<BasicBlock*>& deletedBlocks,
                                             const std::vector<Instruction*>& deletedInstructions) {
    if (deletedBlocks.empty()) return;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 清理删除基本块后的分析状态");

    // 1. 清理工作列表中指向已删除基本块的边
    std::queue<std::pair<BasicBlock*, BasicBlock*>> cleanEdgeWorkList;
    while (!edgeWorkList.empty()) {
        auto edge = edgeWorkList.front();
        edgeWorkList.pop();

        bool isValid = true;
        for (auto* deletedBlock : deletedBlocks) {
            if (edge.first == deletedBlock || edge.second == deletedBlock) {
                isValid = false;
                break;
            }
        }

        if (isValid) {
            cleanEdgeWorkList.push(edge);
        }
    }
    edgeWorkList = std::move(cleanEdgeWorkList);

    // 2. 清理工作列表中指向已删除基本块中指令的指针
    std::queue<Instruction*> cleanInstWorkList;
    while (!instWorkList.empty()) {
        Instruction* inst = instWorkList.front();
        instWorkList.pop();

        if (!inst) continue;

        BasicBlock* instParent = inst->getParent();
        bool isValid = true;
        for (auto* deletedBlock : deletedBlocks) {
            if (instParent == deletedBlock) {
                isValid = false;
                break;
            }
        }

        if (isValid) {
            cleanInstWorkList.push(inst);
        }
    }
    instWorkList = std::move(cleanInstWorkList);

    // 3. 清理可执行基本块集合
    for (auto* deletedBlock : deletedBlocks) {
        executableBlocks.erase(deletedBlock);
    }

    // 4. 清理可执行边集合
    auto edgeIt = executableEdges.begin();
    while (edgeIt != executableEdges.end()) {
        bool shouldRemove = false;
        for (auto* deletedBlock : deletedBlocks) {
            if (edgeIt->first == deletedBlock || edgeIt->second == deletedBlock) {
                shouldRemove = true;
                break;
            }
        }

        if (shouldRemove) {
            edgeIt = executableEdges.erase(edgeIt);
        } else {
            ++edgeIt;
        }
    }

    // 5. 清理常量传播分析器中已删除指令的状态
    if (constantPropagation) {
        constantPropagation->cleanupDeletedInstructions(deletedInstructions);
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 清理完成，剩余指令工作列表: " + std::to_string(instWorkList.size()) +
                    ", 边工作列表: " + std::to_string(edgeWorkList.size()));
}

bool SCCPAnalysis::isConstant(Value* value) const {
    return constantPropagation->isConstant(value);
}

Value* SCCPAnalysis::getConstantValue(Value* value) const {
    return constantPropagation->getConstantValue(value);
}

// SCCP Pass 实现
bool SCCP::runonfunction(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 开始稀疏条件常量传播: " + function->getName());
    
    // 运行 SCCP 分析
    sccpAnalysis = std::make_unique<SCCPAnalysis>(function);
    sccpAnalysis->analyze();
    
    // 清理状态
    toReplace.clear();
    
    // 应用 SCCP 结果
    const auto& executableBlocks = sccpAnalysis->getExecutableBlocks();
    for (auto& block : function->getBasicBlocks()) {
        if (!block) continue;
        // 跳过不可执行的基本块
        if (executableBlocks.find(block.get()) == executableBlocks.end()) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 跳过不可执行基本块: " + block->getName());
            continue;
        }
        
        for (auto& instPtr : block->getInstructions()) {
            sysy::Instruction* inst = instPtr.get();
            if (!inst || inst->isTerminator()) continue; // 只跳过终结指令，phi也要处理

            try {
                // 对phi节点进行特殊检查，避免错误替换循环中的phi节点
                if (auto phi = dynamic_cast<PhiInst*>(inst)) {
                    // 检查phi节点是否在循环中且依赖于自身
                    bool isLoopPhi = false;
                    for (int i = 0; i < phi->getNumIncomings(); i++) {
                        Value* incomingValue = phi->getIncomingValue(i);
                        // BasicBlock* incomingBB = phi->getIncomingBlock(i); // 不需要这个变量

                        // 检查是否有来自循环回边的值（即依赖于phi自身的值）
                        if (isValueDependentOnPhi(incomingValue, phi)) {
                            isLoopPhi = true;
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 检测到循环phi节点，跳过常量替换: " + getNameOrPtr(phi));
                            break;
                        }
                    }

                    // 如果不是循环phi，才考虑常量替换
                    if (!isLoopPhi && sccpAnalysis->isConstant(inst)) {
                        Value* constValue = sccpAnalysis->getConstantValue(inst);
                        if (constValue && constValue != inst) {
                            toReplace.push_back({inst, constValue});
                            std::string constname = getNameOrPtr(constValue);
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "phi " + getNameOrPtr(phi) + " is replace to " + constname);
                            changed = true;
                        }
                    }
                } else {
                    // 非phi指令的常量替换
                    if (sccpAnalysis->isConstant(inst)) {
                        Value* constValue = sccpAnalysis->getConstantValue(inst);
                        if (constValue && constValue != inst) {
                            toReplace.push_back({inst, constValue});
                            std::string op1 = getNameOrPtr(inst->getOperand(0));
                            std::string op2 = getNameOrPtr(inst->getOperand(1));
                            std::string constname = getNameOrPtr(constValue);
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, inst->getOpcodeName() + " " + op1 + " " + op2 + " is replace to " + constname);
                            changed = true;
                        }
                    }
                }
            } catch (...) {
                continue;
            }
        }
    }
    
    // 执行替换操作
    for (auto& pair : toReplace) {
        try {
            replaceInstructionWithConstant(pair.first, pair.second);
        } catch (...) {
            continue;
        }
    }

    // 折叠常量条件分支
    bool foldedBranches = false;
    for (auto& block : function->getBasicBlocks()) {
        if (!block) continue;
        // 跳过不可执行的基本块
        if (executableBlocks.find(block.get()) == executableBlocks.end()) {
            continue;
        }

        // 检查终结指令是否为常量条件分支
        auto& instructions = block->getInstructions();
        if (!instructions.empty()) {
            auto& lastInst = instructions.back();
            if (lastInst && lastInst->getKind() == Value::kCondBr) {
                auto condBr = static_cast<CondBrInst*>(lastInst.get());
                Value* condition = condBr->getCondition();
                if (sccpAnalysis->isConstant(condition)) {
                    Value* constValue = sccpAnalysis->getConstantValue(condition);
                    if (auto constCond = dyncast<ConstantValue>(constValue)) {
                        bool condValue = constCond->getBool();
                        BasicBlock* target = condValue ? condBr->getThenBlock() : condBr->getElseBlock();
                        BasicBlock* unused = condValue ? condBr->getElseBlock() : condBr->getThenBlock();

                        // 更新未使用分支中的PHI节点，移除来自当前基本块的条目
                        for (auto& instPtr : unused->getInstructions()) {
                            if (auto phi = dyncast<PhiInst>(instPtr.get())) {
                                // 移除来自当前基本块的PHI条目
                                phi->removeIncomingValue(block.get());
                            }
                        }

                        // 更新CFG关系：移除到未使用分支的边
                        block->removeSuccessor(unused);
                        unused->removePredecessor(block.get());

                        // 创建无条件跳转替换条件跳转
                        IRBuilder builder(block.get());
                        block->removeInstructionSafe(lastInst.get());
                        builder.createUncondBrInst(target, {});

                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 将常量条件分支替换为无条件跳转: " +
                                        std::string(condValue ? "true" : "false") + " -> " + target->getName() +
                                        "，移除到 " + unused->getName() + " 的边");
                        changed = true;
                        foldedBranches = true;
                    }
                }
            }
        }
    }

    // 如果折叠了条件分支，CFG结构已改变，但不自动刷新分析结果
    if (foldedBranches) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 折叠了常量条件分支，CFG结构已改变");
        // 注意：分析结果现在需要手动刷新，不再自动标记无效
        return changed; // 返回，让外层决定是否需要刷新分析结果
    }

    // 删除死代码（不可执行的基本块）
    std::vector<BasicBlock*> blocksToDelete;
    std::vector<Instruction*> instructionsToCleanup; // 收集需要清理的指令

    for (auto& block : function->getBasicBlocks()) {
        if (executableBlocks.find(block.get()) == executableBlocks.end()) {
            blocksToDelete.push_back(block.get());

            // 在删除基本块之前，收集其中的所有指令
            for (auto& instPtr : block->getInstructions()) {
                if (instPtr) {
                    instructionsToCleanup.push_back(instPtr.get());
                }
            }
        }
    }
    
    // 在删除不可达基本块之前，先清理所有phi节点中对这些基本块的引用
    std::set<PhiInst*> phisToCheck;
    for (auto* blockToDelete : blocksToDelete) {
        if (!blockToDelete) continue;

        // 遍历所有基本块，查找引用了不可达基本块的phi节点
        for (auto& block : function->getBasicBlocks()) {
            if (!block) continue;

            for (auto& instPtr : block->getInstructions()) {
                if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
                    // 检查phi节点是否引用了不可达基本块
                    for (int i = phi->getNumIncomings() - 1; i >= 0; i--) {
                        if (phi->getIncomingBlock(i) == blockToDelete) {
                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 预清理: 从phi节点中移除不可达基本块引用: " +
                                            getNameOrPtr(phi) + " -> " + blockToDelete->getName());

                            // 检查是否是自引用的情况
                            Value* incomingValue = phi->getIncomingValue(i);
                            if (incomingValue == phi) {
                                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 检测到自引用phi节点，特殊处理: " + getNameOrPtr(phi));
                                // 对于自引用的情况，直接移除操作数，不调用removeIncomingValue
                                phi->removeOperand(i * 2);     // 移除值
                                phi->removeOperand(i * 2);     // 移除基本块
                            } else {
                                phi->removeIncoming(i);
                            }
                            phisToCheck.insert(phi);
                        }
                    }
                }
            }
        }
    }

    // 检查并处理变成无效的phi节点
    for (auto* phi : phisToCheck) {
        if (phi->getNumIncomings() == 0) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 预清理后phi节点变为空，标记删除: " + getNameOrPtr(phi));
            // 将空的phi节点替换为undef或者删除
            // 这里我们暂时跳过，让后续的优化处理
        }
    }

    for (auto* block : blocksToDelete) {
        if (block && block->getParent()) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 删除不可达基本块: " + block->getName());
            IRpass::removeBasicBlockSafe(block);
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 成功删除不可达基本块: " + block->getName());
            changed = true;
        }
    }

    // 如果删除了基本块，CFG结构已改变
    if (!blocksToDelete.empty()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 删除了 " + std::to_string(blocksToDelete.size()) + " 个基本块，CFG结构已改变");
        // 注意：分析结果现在需要手动刷新，不再自动标记无效
        return changed;
    }



    //std::ofstream fout("myfunc_cfg.dot");
    //IRpass::printCFG(function, fout);
    //fout.close();
    // 然后用 dot -Tpng myfunc_cfg.dot -o myfunc_cfg.png 可视化
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 完成: " + function->getName() +
                    " 替换了 " + std::to_string(toReplace.size()) + " 个常量" +
                    " 删除了 " + std::to_string(blocksToDelete.size()) + " 个死基本块" +
                    (changed ? " (有变化)" : " (无变化)"));
    
    return changed;
}



bool SCCP::runOnTarget(sysy::Function* function) {
    bool changed = false;
    bool localChanged;
    int rounds = 0;
    do {
        // 记录删除基本块前的数量
        size_t blockCountBefore = function->getBasicBlocks().size();

        localChanged = runonfunction(function);
        changed = changed || localChanged;
        rounds++;

        // 检查是否删除了基本块
        size_t blockCountAfter = function->getBasicBlocks().size();
        // bool blocksDeleted = (blockCountAfter < blockCountBefore); // 不再需要这个变量

        // 限制最大迭代次数以避免无限循环
        if (rounds >= 10) {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[SCCP] 达到最大迭代次数限制 (" + std::to_string(rounds) + " 轮)，停止SCCP");
            break;
        }

    } while (localChanged);

    return changed;
}

void SCCP::replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant) {
    if (!inst || !constant) return;
    
    // 替换所有使用
    inst->replaceAllUsesWith(constant);

    // 安全删除指令
    auto* parent = inst->getParent();
    if (parent) {
        parent->removeInstructionSafe(inst);
    }
}



} // namespace IRpass