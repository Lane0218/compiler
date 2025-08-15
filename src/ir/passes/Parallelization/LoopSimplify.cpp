#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/IRBuilder.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>
#include <set>

namespace IRpass {

bool LoopSimplifyPass::runOnTarget(sysy::Function* function) {
    std::cout << "\n========== [LoopSimplify] 开始处理函数 ==========\n";
    std::cout << "[LoopSimplify] 函数名: " << function->getName() << std::endl;
    std::cout << "[LoopSimplify] 基本块数量: " << function->getBasicBlocks().size() << std::endl;

    // 打印函数的基本块信息
    printFunctionInfo(function);

    std::cout << "\n[LoopSimplify] 步骤1: 初始化循环分析..." << std::endl;
    if (!initializeAnalysis(function)) {
        std::cout << "[LoopSimplify] ❌ 循环分析初始化失败" << std::endl;
        return false;
    }
    std::cout << "[LoopSimplify] ✅ 循环分析初始化成功" << std::endl;

    std::cout << "\n[LoopSimplify] 步骤2: 开始循环规范化..." << std::endl;
    bool result = simplifyAllLoops(function);

    std::cout << "\n========== [LoopSimplify] 处理完成 ==========\n";
    std::cout << "[LoopSimplify] 结果: " << (result ? "✅ 成功" : "❌ 无变化") << std::endl;
    return result;
}

bool LoopSimplifyPass::initializeAnalysis(sysy::Function* function) {
    // 使用PassInfo中的循环分析信息
    if (passInfo) {
        std::cout << "[LoopSimplify] 使用PassInfo获取循环分析信息..." << std::endl;
        passInfo->ensureFresh(function);
        loopInfo_ = passInfo->getLoopInfo(function);
        std::cout << "[LoopSimplify] LoopInfo获取结果: " << (loopInfo_ ? "成功" : "失败") << std::endl;
        return loopInfo_ != nullptr;
    } else {
        std::cout << "[LoopSimplify] PassInfo为空，尝试直接创建LoopAnalysis..." << std::endl;
        LoopAnalysis analyzer;
        loopInfo_ = analyzer.build(function);
        std::cout << "[LoopSimplify] 直接创建LoopAnalysis结果: " << (loopInfo_ ? "成功" : "失败") << std::endl;
        return loopInfo_ != nullptr;
    }
}

bool LoopSimplifyPass::simplifyAllLoops(sysy::Function* function) {
    auto loops = loopInfo_->getLoops();
    if (loops.empty()) {
        std::cout << "[LoopSimplify] ❌ 未发现任何循环" << std::endl;
        return false;
    }

    std::cout << "[LoopSimplify] ✅ 发现 " << loops.size() << " 个循环" << std::endl;

    // 打印所有循环的详细信息
    std::cout << "\n--- 循环详细信息 ---" << std::endl;
    for (size_t i = 0; i < loops.size(); i++) {
        std::cout << "\n循环 " << i << ":" << std::endl;
        printLoopInfo(loops[i]);
    }

    bool changed = false;

    // 从内层到外层处理循环 - 使用简单的深度计算
    std::cout << "\n[LoopSimplify] 步骤2.1: 按深度排序循环..." << std::endl;
    std::sort(loops.begin(), loops.end(), [this](Loop* a, Loop* b) {
        int depthA = getLoopDepth(a);
        int depthB = getLoopDepth(b);
        std::cout << "  比较循环深度: " << a->header->getName() << "(" << depthA << ") vs "
                  << b->header->getName() << "(" << depthB << ")" << std::endl;
        return depthA > depthB;
    });

    std::cout << "\n[LoopSimplify] 步骤2.2: 开始逐个规范化循环..." << std::endl;
    for (size_t i = 0; i < loops.size(); i++) {
        // 在处理每个循环之前清理无效指针
        cleanupInvalidPointers(function);

        auto* loop = loops[i];
        std::cout << "\n--- 处理循环 " << i << ": " << loop->header->getName() << " ---" << std::endl;

        std::cout << "[LoopSimplify] 步骤2.2." << (i+1) << ".1: 确保preheader..." << std::endl;
        if (ensurePreheader(loop, function)) {
            std::cout << "  ✅ preheader处理完成" << std::endl;
            changed = true;
        } else {
            std::cout << "  ⚪ preheader无需处理" << std::endl;
        }

        std::cout << "[LoopSimplify] 步骤2.2." << (i+1) << ".2: 确保单一latch..." << std::endl;
        if (ensureSingleLatch(loop, function)) {
            std::cout << "  ✅ latch处理完成" << std::endl;
            changed = true;
        } else {
            std::cout << "  ⚪ latch无需处理" << std::endl;
        }

        std::cout << "[LoopSimplify] 步骤2.2." << (i+1) << ".3: 确保专用出口..." << std::endl;
        if (ensureDedicatedExits(loop, function)) {
            std::cout << "  ✅ 出口处理完成" << std::endl;
            changed = true;
        } else {
            std::cout << "  ⚪ 出口无需处理" << std::endl;
        }
    }

    return changed;
}

// 辅助方法：计算循环深度
int LoopSimplifyPass::getLoopDepth(Loop* loop) {
    int depth = 0;
    Loop* current = loop;
    while (current) {
        depth++;
        current = current->getParent();
    }
    return depth;
}

// 辅助方法：检查基本块是否在循环中
bool LoopSimplifyPass::containsBlock(Loop* loop, sysy::BasicBlock* block) {
    if (!loop || !block) {
        return false;
    }
    return loop->blocks.find(block) != loop->blocks.end();
}

// 调试打印方法实现
void LoopSimplifyPass::printFunctionInfo(sysy::Function* function) {
    std::cout << "\n--- 函数基本信息 ---" << std::endl;
    std::cout << "基本块列表:" << std::endl;

    int bbIndex = 0;
    for (const auto& bb : function->getBasicBlocks()) {
        std::cout << "  [" << bbIndex++ << "] " << bb->getName()
                  << " (前驱: " << bb->getPredecessors().size()
                  << ", 后继: " << bb->getSuccessors().size()
                  << ", 指令: " << bb->getInstructions().size() << ")" << std::endl;
    }
}

void LoopSimplifyPass::printLoopInfo(Loop* loop, int depth) {
    std::string indent(depth * 2, ' ');
    std::cout << indent << "循环信息:" << std::endl;
    std::cout << indent << "  头部: " << (loop->header ? loop->header->getName() : "null") << std::endl;
    std::cout << indent << "  深度: " << getLoopDepth(loop) << std::endl;
    std::cout << indent << "  包含基本块数: " << loop->blocks.size() << std::endl;

    if (!loop->blocks.empty()) {
        std::cout << indent << "  包含的基本块: ";
        for (auto* bb : loop->blocks) {
            std::cout << bb->getName() << " ";
        }
        std::cout << std::endl;
    }

    if (!loop->getSubLoops().empty()) {
        std::cout << indent << "  子循环数: " << loop->getSubLoops().size() << std::endl;
        for (auto* child : loop->getSubLoops()) {
            printLoopInfo(child, depth + 1);
        }
    }
}

// 清理基本块的前驱/后继列表中的无效指针
void LoopSimplifyPass::cleanupInvalidPointers(sysy::Function* function) {
    std::cout << "  清理无效指针..." << std::endl;

    // 收集所有有效的基本块指针
    std::set<sysy::BasicBlock*> validBlocks;
    for (auto& block : function->getBasicBlockList()) {
        validBlocks.insert(block.get());
    }

    for (auto& block : function->getBasicBlockList()) {
        // 清理前驱列表
        auto& predecessors = block->getPredecessors();
        predecessors.erase(
            std::remove_if(predecessors.begin(), predecessors.end(),
                [&validBlocks](sysy::BasicBlock* pred) {
                    return pred == nullptr || validBlocks.find(pred) == validBlocks.end();
                }),
            predecessors.end()
        );

        // 清理后继列表
        auto& successors = block->getSuccessors();
        successors.erase(
            std::remove_if(successors.begin(), successors.end(),
                [&validBlocks](sysy::BasicBlock* succ) {
                    return succ == nullptr || validBlocks.find(succ) == validBlocks.end();
                }),
            successors.end()
        );
    }

    std::cout << "  ✅ 无效指针清理完成" << std::endl;
}

void LoopSimplifyPass::printBasicBlockInfo(sysy::BasicBlock* bb) {
    std::cout << "基本块 " << bb->getName() << ":" << std::endl;
    std::cout << "  前驱: ";
    for (auto* pred : bb->getPredecessors()) {
        std::cout << pred->getName() << " ";
    }
    std::cout << std::endl;

    std::cout << "  后继: ";
    for (auto* succ : bb->getSuccessors()) {
        std::cout << succ->getName() << " ";
    }
    std::cout << std::endl;

    std::cout << "  指令数: " << bb->getInstructions().size() << std::endl;
}

bool LoopSimplifyPass::ensurePreheader(Loop* loop, sysy::Function* function) {
    auto header = loop->header;
    std::vector<sysy::BasicBlock*> externalPreds;

    std::cout << "    检查循环头部: " << header->getName() << std::endl;
    std::cout << "    头部前驱数: " << header->getPredecessors().size() << std::endl;

    // 添加安全检查
    if (!header) {
        std::cout << "    ❌ header为空指针！" << std::endl;
        return false;
    }

    // 收集外部前驱
    std::cout << "    开始遍历前驱..." << std::endl;
    auto predecessors = header->getPredecessors();
    std::cout << "    前驱列表大小: " << predecessors.size() << std::endl;

    int predIndex = 0;
    for (auto pred : predecessors) {
        std::cout << "    处理前驱[" << predIndex << "]..." << std::endl;
        if (!pred) {
            std::cout << "      前驱[" << predIndex << "]: <nullptr> (跳过)" << std::endl;
            predIndex++;
            continue;
        }

        // 添加更强的安全检查
        try {
            std::string predName = pred->getName();
            std::cout << "      前驱[" << predIndex << "]: " << predName;
            if (!containsBlock(loop, pred)) {
                std::cout << " (外部)";
                externalPreds.push_back(pred);
            } else {
                std::cout << " (内部)";
            }
            std::cout << std::endl;
        } catch (...) {
            std::cout << "      前驱[" << predIndex << "]: <无效指针> (跳过)" << std::endl;
        }
        predIndex++;
    }
    std::cout << "    前驱遍历完成" << std::endl;

    std::cout << "    外部前驱数: " << externalPreds.size() << std::endl;

    if (externalPreds.size() <= 1) {
        std::cout << "    ✅ 已满足preheader条件" << std::endl;
        return false; // 已经满足条件
    }

    std::cout << "    ⚠️  需要创建preheader" << std::endl;

    // 创建preheader
    std::string name = header->getName() + ".preheader";
    auto preheader = createNewBasicBlock(name, function);
    std::cout << "    创建新基本块: " << name << std::endl;

    // 重定向外部前驱
    std::cout << "    重定向外部前驱..." << std::endl;
    for (auto pred : externalPreds) {
        std::cout << "      重定向: " << pred->getName() << " -> " << preheader->getName() << std::endl;
        redirectBranches(pred, header, preheader);
        updatePhiNodes(pred, preheader, header);
    }

    // preheader跳转到header - 使用IRBuilder创建无条件分支
    std::cout << "    创建preheader到header的分支" << std::endl;
    sysy::IRBuilder builder(preheader);
    builder.createUncondBrInst(header, {});

    std::cout << "    ✅ preheader创建完成: " << name << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureSingleLatch(Loop* loop, sysy::Function* function) {
    auto header = loop->header;
    std::vector<sysy::BasicBlock*> latches;

    std::cout << "    检查循环latch..." << std::endl;

    // 收集所有latch
    for (auto pred : header->getPredecessors()) {
        if (!pred) {
            std::cout << "      前驱: <nullptr> (跳过)" << std::endl;
            continue;
        }

        // 安全地获取前驱名称
        std::string predName;
        try {
            predName = pred->getName();
        } catch (...) {
            predName = "<无效指针>";
        }

        std::cout << "      前驱: " << predName;
        if (containsBlock(loop, pred)) {
            std::cout << " (latch)";
            latches.push_back(pred);
        } else {
            std::cout << " (外部)";
        }
        std::cout << std::endl;
    }

    std::cout << "    latch数量: " << latches.size() << std::endl;

    if (latches.size() <= 1) {
        std::cout << "    ✅ 已满足单一latch条件" << std::endl;
        return false; // 已经满足条件
    }

    std::cout << "    ⚠️  需要创建统一latch" << std::endl;

    // 创建统一latch - 尝试在exit块之前插入
    std::string name = header->getName() + ".latch";
    sysy::BasicBlock* exitBlock = nullptr;

    // 查找循环的出口块
    for (auto* bb : loop->getBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto* br = dynamic_cast<sysy::UncondBrInst*>(inst.get())) {
                if (!containsBlock(loop, br->getBlock())) {
                    exitBlock = br->getBlock();
                    break;
                }
            } else if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(inst.get())) {
                if (!containsBlock(loop, condBr->getThenBlock())) {
                    exitBlock = condBr->getThenBlock();
                    break;
                } else if (!containsBlock(loop, condBr->getElseBlock())) {
                    exitBlock = condBr->getElseBlock();
                    break;
                }
            }
        }
        if (exitBlock) break;
    }

    sysy::BasicBlock* unifiedLatch;
    if (exitBlock) {
        std::cout << "    创建新基本块: " << name << " (在 " << exitBlock->getName() << " 之前)" << std::endl;
        unifiedLatch = createNewBasicBlockBefore(name, function, exitBlock);
    } else {
        std::cout << "    创建新基本块: " << name << " (在函数末尾)" << std::endl;
        unifiedLatch = createNewBasicBlock(name, function);
    }

    // 第一步：收集header中PHI节点的信息
    std::cout << "    收集header PHI节点信息..." << std::endl;
    std::vector<sysy::PhiInst*> headerPhis;
    for (auto& inst : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            headerPhis.push_back(phi);
        }
    }

    // 第二步：在unifiedLatch中创建合并PHI节点
    std::cout << "    在unifiedLatch中创建合并PHI节点..." << std::endl;
    sysy::IRBuilder builder(unifiedLatch);
    std::vector<sysy::Value*> mergedValues;

    for (auto* headerPhi : headerPhis) {
        // 为每个header PHI创建对应的合并PHI
        auto* mergedPhi = builder.createPhiInst(headerPhi->getType(), "merged_" + headerPhi->getName());

        // 收集来自各个latch的值
        for (auto latch : latches) {
            for (int i = 0; i < headerPhi->getNumIncomings(); ++i) {
                if (headerPhi->getIncomingBlock(i) == latch) {
                    mergedPhi->addIncoming(headerPhi->getIncomingValue(i), latch);
                    std::cout << "      添加incoming: " << headerPhi->getIncomingValue(i)->getName()
                              << " from " << latch->getName() << std::endl;
                    break;
                }
            }
        }
        mergedValues.push_back(mergedPhi);
    }

    // 第三步：重定向所有latch到unifiedLatch
    std::cout << "    重定向所有latch..." << std::endl;
    for (auto latch : latches) {
        std::cout << "      重定向: " << latch->getName() << " -> " << unifiedLatch->getName() << std::endl;
        redirectBranches(latch, header, unifiedLatch);
    }

    // 第四步：更新header PHI节点，移除旧的latch incoming，添加新的unifiedLatch incoming
    std::cout << "    更新header PHI节点..." << std::endl;
    for (size_t i = 0; i < headerPhis.size(); ++i) {
        auto* headerPhi = headerPhis[i];
        auto* mergedValue = mergedValues[i];

        // 移除所有来自原始latch的incoming
        for (auto latch : latches) {
            for (int j = headerPhi->getNumIncomings() - 1; j >= 0; --j) {
                if (headerPhi->getIncomingBlock(j) == latch) {
                    headerPhi->removeIncoming(j);
                    std::cout << "      移除incoming from " << latch->getName() << std::endl;
                }
            }
        }

        // 添加来自unifiedLatch的新incoming
        headerPhi->addIncoming(mergedValue, unifiedLatch);
        std::cout << "      添加新incoming from " << unifiedLatch->getName() << std::endl;
    }

    // 第五步：统一latch跳转到header
    std::cout << "    创建统一latch到header的分支" << std::endl;
    builder.createUncondBrInst(header, {});

    std::cout << "    ✅ 统一latch创建完成: " << name << std::endl;
    return true;
}

bool LoopSimplifyPass::ensureDedicatedExits(Loop* loop, sysy::Function* function) {
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> exitMap;

    // 收集所有出口边
    for (auto* bb : loop->getBlocks()) {
        // 跳过新创建的latch块，避免为其创建专用出口
        if (bb->getName().find(".latch") != std::string::npos) {
            std::cout << "    跳过latch块: " << bb->getName() << std::endl;
            continue;
        }

        // 跳过没有指令的基本块
        if (bb->getInstructions().empty()) {
            std::cout << "    跳过空基本块: " << bb->getName() << std::endl;
            continue;
        }

        for (auto& inst : bb->getInstructions()) {
            std::vector<sysy::BasicBlock*> targets;

            if (auto* br = dynamic_cast<sysy::UncondBrInst*>(inst.get())) {
                targets.push_back(br->getBlock());
            } else if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(inst.get())) {
                targets.push_back(condBr->getThenBlock());
                targets.push_back(condBr->getElseBlock());
            }

            for (auto target : targets) {
                // 也跳过指向latch块的跳转，这些不是真正的出口
                if (target->getName().find(".latch") != std::string::npos) {
                    std::cout << "    跳过指向latch的跳转: " << bb->getName() << " -> " << target->getName() << std::endl;
                    continue;
                }

                if (!containsBlock(loop, target)) {
                    exitMap[target].push_back(bb);
                }
            }
        }
    }

    bool changed = false;

    // 为需要的出口创建专用块
    for (auto& [exitBlock, exitingBlocks] : exitMap) {
        if (exitingBlocks.size() > 1) {
            std::string name = exitBlock->getName() + ".loopexit";
            auto dedicatedExit = createNewBasicBlock(name, function);

            // 重定向exiting blocks
            for (auto exitingBlock : exitingBlocks) {
                redirectBranches(exitingBlock, exitBlock, dedicatedExit);
                updatePhiNodes(exitingBlock, dedicatedExit, exitBlock);
            }

            // 专用出口跳转到原出口 - 使用IRBuilder创建无条件分支
            sysy::IRBuilder builder(dedicatedExit);
            builder.createUncondBrInst(exitBlock, {});

            changed = true;
            std::cout << "[LoopSimplify] Created dedicated exit: " << name << std::endl;
        }
    }

    return changed;
}

sysy::BasicBlock* LoopSimplifyPass::createNewBasicBlock(const std::string& name, sysy::Function* function) {
    auto bb = new sysy::BasicBlock(name);
    return function->addBasicBlock(bb);
}

sysy::BasicBlock* LoopSimplifyPass::createNewBasicBlockBefore(const std::string& name, sysy::Function* function, sysy::BasicBlock* beforeBlock) {
    auto bb = new sysy::BasicBlock(name);
    auto newBlock = function->addBasicBlock(bb);

    // 如果指定了beforeBlock，重新排列基本块顺序
    if (beforeBlock) {
        std::vector<sysy::BasicBlock*> newOrder;

        // 收集所有基本块，将新块插入到beforeBlock之前
        for (auto& block : function->getBasicBlocks()) {
            if (block.get() == beforeBlock) {
                newOrder.push_back(newBlock);  // 先添加新块
            }
            if (block.get() != newBlock) {  // 跳过新块（已经添加过了）
                newOrder.push_back(block.get());
            }
        }

        // 重新排列基本块
        function->reorderBasicBlocks(newOrder);
        std::cout << "    ✅ 新基本块 " << name << " 已插入到 " << beforeBlock->getName() << " 之前" << std::endl;
    }

    return newBlock;
}

void LoopSimplifyPass::redirectBranches(sysy::BasicBlock* from, sysy::BasicBlock* oldTarget,
                                       sysy::BasicBlock* newTarget) {
    std::cout << "        重定向分支: " << from->getName() << " 从 " << oldTarget->getName()
              << " 到 " << newTarget->getName() << std::endl;

    // 找到需要替换的终结指令
    auto& instructions = from->getInstructions();

    // 检查基本块是否有指令
    if (instructions.empty()) {
        std::cout << "          ⚠️  基本块 " << from->getName() << " 没有指令，跳过重定向" << std::endl;
        return;
    }

    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        auto& inst = *it;

        // 添加空指针检查
        if (!inst || !inst.get()) {
            std::cout << "          ⚠️  发现空指令，跳过" << std::endl;
            continue;
        }

        if (auto* br = dynamic_cast<sysy::UncondBrInst*>(inst.get())) {
            if (br->getBlock() == oldTarget) {
                std::cout << "          找到无条件分支，重定向到 " << newTarget->getName() << std::endl;

                // 更新前驱/后继关系
                std::cout << "          更新无条件分支: " << oldTarget->getName()
                          << " -> " << newTarget->getName() << std::endl;
                oldTarget->removePredecessor(from);
                from->removeSuccessor(oldTarget);
                // 避免重复添加
                if (std::find(newTarget->getPredecessors().begin(),
                              newTarget->getPredecessors().end(), from) ==
                    newTarget->getPredecessors().end()) {
                    newTarget->addPredecessor(from);
                }
                if (std::find(from->getSuccessors().begin(),
                              from->getSuccessors().end(), newTarget) ==
                    from->getSuccessors().end()) {
                    from->addSuccessor(newTarget);
                }

                // 移除旧指令
                instructions.erase(it);
                // 创建新的无条件分支指令
                sysy::IRBuilder builder(from);
                builder.createUncondBrInst(newTarget, {});
                std::cout << "          ✅ 无条件分支重定向完成" << std::endl;
                return;
            }
        } else if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(inst.get())) {
            sysy::BasicBlock* trueTarget = condBr->getTrueBlock();
            sysy::BasicBlock* falseTarget = condBr->getFalseBlock();
            sysy::Value* condition = condBr->getCondition();

            bool needsUpdate = false;
            if (trueTarget == oldTarget) {
                trueTarget = newTarget;
                needsUpdate = true;
                std::cout << "          找到条件分支true目标，重定向到 " << newTarget->getName() << std::endl;
            }
            if (falseTarget == oldTarget) {
                falseTarget = newTarget;
                needsUpdate = true;
                std::cout << "          找到条件分支false目标，重定向到 " << newTarget->getName() << std::endl;
            }

            if (needsUpdate) {
                // 保存原始目标，用于更新前驱/后继关系
                sysy::BasicBlock* originalTrueTarget = condBr->getTrueBlock();
                sysy::BasicBlock* originalFalseTarget = condBr->getFalseBlock();

                // 更新前驱/后继关系
                if (trueTarget != originalTrueTarget) {
                    std::cout << "          更新true分支: " << originalTrueTarget->getName()
                              << " -> " << trueTarget->getName() << std::endl;
                    // 移除旧的前驱/后继关系
                    originalTrueTarget->removePredecessor(from);
                    from->removeSuccessor(originalTrueTarget);
                    // 添加新的前驱/后继关系（避免重复添加）
                    if (std::find(trueTarget->getPredecessors().begin(),
                                  trueTarget->getPredecessors().end(), from) ==
                        trueTarget->getPredecessors().end()) {
                        trueTarget->addPredecessor(from);
                    }
                    if (std::find(from->getSuccessors().begin(),
                                  from->getSuccessors().end(), trueTarget) ==
                        from->getSuccessors().end()) {
                        from->addSuccessor(trueTarget);
                    }
                }
                if (falseTarget != originalFalseTarget) {
                    std::cout << "          更新false分支: " << originalFalseTarget->getName()
                              << " -> " << falseTarget->getName() << std::endl;
                    // 移除旧的前驱/后继关系
                    originalFalseTarget->removePredecessor(from);
                    from->removeSuccessor(originalFalseTarget);
                    // 添加新的前驱/后继关系（避免重复添加）
                    if (std::find(falseTarget->getPredecessors().begin(),
                                  falseTarget->getPredecessors().end(), from) ==
                        falseTarget->getPredecessors().end()) {
                        falseTarget->addPredecessor(from);
                    }
                    if (std::find(from->getSuccessors().begin(),
                                  from->getSuccessors().end(), falseTarget) ==
                        from->getSuccessors().end()) {
                        from->addSuccessor(falseTarget);
                    }
                }

                // 移除旧指令
                instructions.erase(it);
                // 创建新的条件分支指令
                sysy::IRBuilder builder(from);
                builder.createCondBrInst(condition, trueTarget, falseTarget, {}, {});
                std::cout << "          ✅ 条件分支重定向完成" << std::endl;
                return;
            }
        }
    }

    std::cout << "          ⚠️  未找到需要重定向的分支指令" << std::endl;
}

void LoopSimplifyPass::updatePhiNodes(sysy::BasicBlock* oldPred, sysy::BasicBlock* newPred,
                                     sysy::BasicBlock* target) {
    for (auto& inst : target->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 找到对应的incoming value并更新
            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                if (phi->getIncomingBlock(i) == oldPred) {
                    sysy::Value* value = phi->getIncomingValue(i);
                    phi->removeIncoming(i);
                    phi->addIncoming(value, newPred);
                    break; // 只处理第一个匹配的
                }
            }
        }
    }
}

} // namespace IRpass