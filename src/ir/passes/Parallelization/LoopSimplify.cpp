#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/IRBuilder.h"
#include "utils/Debug.h"
#include <iostream>
#include <algorithm>
#include <set>
#include <set>

namespace IRpass {

bool LoopSimplifyPass::runOnTarget(sysy::Function* function) {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [LoopSimplify] 开始处理函数 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 函数名: " + function->getName());
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 基本块数量: " + std::to_string(function->getBasicBlocks().size()));
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [LoopSimplify] 开始处理函数 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 函数名: " + function->getName());
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 基本块数量: " + std::to_string(function->getBasicBlocks().size()));

    // 打印函数的基本块信息
    //printFunctionInfo(function);
    //printFunctionInfo(function);

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤1: 初始化循环分析...");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤1: 初始化循环分析...");
    if (!initializeAnalysis(function)) {
        Utils::Debug::error(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ❌ 循环分析初始化失败");
        Utils::Debug::error(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ❌ 循环分析初始化失败");
        return false;
    }
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ✅ 循环分析初始化成功");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ✅ 循环分析初始化成功");

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2: 开始循环规范化...");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2: 开始循环规范化...");
    bool result = simplifyAllLoops(function);

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [LoopSimplify] 处理完成 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 结果: " + std::string(result ? "✅ 成功" : "❌ 无变化"));
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n========== [LoopSimplify] 处理完成 ==========");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 结果: " + std::string(result ? "✅ 成功" : "❌ 无变化"));
    return result;
}

bool LoopSimplifyPass::initializeAnalysis(sysy::Function* function) {
    // 使用PassInfo中的循环分析信息
    if (passInfo) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 使用PassInfo获取循环分析信息...");
        passInfo->ensureFresh(function);
        loopInfo_ = passInfo->getLoopInfo(function);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] LoopInfo获取结果: " + std::string(loopInfo_ ? "成功" : "失败"));
        return loopInfo_ != nullptr;
    } else {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] PassInfo为空，尝试直接创建LoopAnalysis...");
        LoopAnalysis analyzer;
        loopInfo_ = analyzer.build(function);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 直接创建LoopAnalysis结果: " + std::string(loopInfo_ ? "成功" : "失败"));
        return loopInfo_ != nullptr;
    }
    // 使用PassInfo中的循环分析信息
    if (passInfo) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 使用PassInfo获取循环分析信息...");
        passInfo->ensureFresh(function);
        loopInfo_ = passInfo->getLoopInfo(function);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] LoopInfo获取结果: " + std::string(loopInfo_ ? "成功" : "失败"));
        return loopInfo_ != nullptr;
    } else {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] PassInfo为空，尝试直接创建LoopAnalysis...");
        LoopAnalysis analyzer;
        loopInfo_ = analyzer.build(function);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 直接创建LoopAnalysis结果: " + std::string(loopInfo_ ? "成功" : "失败"));
        return loopInfo_ != nullptr;
    }
}

bool LoopSimplifyPass::simplifyAllLoops(sysy::Function* function) {
    auto loops = loopInfo_->getLoops();
    if (loops.empty()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ❌ 未发现任何循环");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ❌ 未发现任何循环");
        return false;
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ✅ 发现 " + std::to_string(loops.size()) + " 个循环");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] ✅ 发现 " + std::to_string(loops.size()) + " 个循环");

    // 打印所有循环的详细信息
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 循环详细信息 ---");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 循环详细信息 ---");
    for (size_t i = 0; i < loops.size(); i++) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n循环 " + std::to_string(i) + ":");
        //printLoopInfo(loops[i]);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n循环 " + std::to_string(i) + ":");
        //printLoopInfo(loops[i]);
    }

    bool changed = false;

    // 从内层到外层处理循环 - 使用简单的深度计算
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2.1: 按深度排序循环...");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2.1: 按深度排序循环...");
    std::sort(loops.begin(), loops.end(), [this](Loop* a, Loop* b) {
        int depthA = getLoopDepth(a);
        int depthB = getLoopDepth(b);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  比较循环深度: " + a->header->getName() + "(" + std::to_string(depthA) + ") vs " + b->header->getName() + "(" + std::to_string(depthB) + ")");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  比较循环深度: " + a->header->getName() + "(" + std::to_string(depthA) + ") vs " + b->header->getName() + "(" + std::to_string(depthB) + ")");
        return depthA > depthB;
    });

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2.2: 开始逐个规范化循环...");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n[LoopSimplify] 步骤2.2: 开始逐个规范化循环...");
    for (size_t i = 0; i < loops.size(); i++) {
        // 在处理每个循环之前清理无效指针
        cleanupInvalidPointers(function);

        // 在处理每个循环之前清理无效指针
        cleanupInvalidPointers(function);

        auto* loop = loops[i];
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 处理循环 " + std::to_string(i) + ": " + loop->header->getName() + " ---");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 处理循环 " + std::to_string(i) + ": " + loop->header->getName() + " ---");

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".1: 确保preheader...");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".1: 确保preheader...");
        if (ensurePreheader(loop, function)) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ preheader处理完成");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ preheader处理完成");
            changed = true;
        } else {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ preheader无需处理");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ preheader无需处理");
        }

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".2: 确保单一latch...");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".2: 确保单一latch...");
        if (ensureSingleLatch(loop, function)) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ latch处理完成");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ latch处理完成");
            changed = true;
        } else {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ latch无需处理");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ latch无需处理");
        }

        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".3: 确保专用出口...");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] 步骤2.2." + std::to_string(i+1) + ".3: 确保专用出口...");
        if (ensureDedicatedExits(loop, function)) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ 出口处理完成");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ 出口处理完成");
            changed = true;
        } else {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ 出口无需处理");
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ⚪ 出口无需处理");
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
    if (!loop || !block) {
        return false;
    }
    return loop->blocks.find(block) != loop->blocks.end();
}

// 调试打印方法实现
void LoopSimplifyPass::printFunctionInfo(sysy::Function* function) {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 函数基本信息 ---");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "基本块列表:");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "\n--- 函数基本信息 ---");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "基本块列表:");

    int bbIndex = 0;
    for (const auto& bb : function->getBasicBlocks()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  [" + std::to_string(bbIndex++) + "] " + bb->getName()
                  + " (前驱: " + std::to_string(bb->getPredecessors().size())
                  + ", 后继: " + std::to_string(bb->getSuccessors().size())
                  + ", 指令: " + std::to_string(bb->getInstructions().size()) + ")");
    }
}

void LoopSimplifyPass::printLoopInfo(Loop* loop, int depth) {
    std::string indent(depth * 2, ' ');
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, indent + "循环信息:");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, indent + "  头部: " + (loop->header ? loop->header->getName() : "null"));
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, indent + "  深度: " + std::to_string(getLoopDepth(loop)));
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, indent + "  包含基本块数: " + std::to_string(loop->blocks.size()));

    if (!loop->blocks.empty()) {
        std::string blockList = indent + "  包含的基本块: ";
        for (auto* bb : loop->blocks) {
            blockList += bb->getName() + " ";
        }
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, blockList);
    }

    if (!loop->getSubLoops().empty()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, indent + "  子循环数: " + std::to_string(loop->getSubLoops().size()));
        for (auto* child : loop->getSubLoops()) {
            printLoopInfo(child, depth + 1);
        }
    }
}

// 清理基本块的前驱/后继列表中的无效指针
void LoopSimplifyPass::cleanupInvalidPointers(sysy::Function* function) {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  清理无效指针...");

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

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ 无效指针清理完成");
}

// 清理基本块的前驱/后继列表中的无效指针
void LoopSimplifyPass::cleanupInvalidPointers(sysy::Function* function) {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  清理无效指针...");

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

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  ✅ 无效指针清理完成");
}

void LoopSimplifyPass::printBasicBlockInfo(sysy::BasicBlock* bb) {
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "基本块 " + bb->getName() + ":");

    std::string predList = "  前驱: ";
    for (auto* pred : bb->getPredecessors()) {
        predList += pred->getName() + " ";
    }
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, predList);

    std::string succList = "  后继: ";
    for (auto* succ : bb->getSuccessors()) {
        succList += succ->getName() + " ";
    }
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, succList);

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "  指令数: " + std::to_string(bb->getInstructions().size()));
}

bool LoopSimplifyPass::ensurePreheader(Loop* loop, sysy::Function* function) {
    auto header = loop->header;
    std::vector<sysy::BasicBlock*> externalPreds;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    检查循环头部: " + header->getName());
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    头部前驱数: " + std::to_string(header->getPredecessors().size()));

    // 添加安全检查
    if (!header) {
        Utils::Debug::error(Utils::DebugCategory::IR_OPT, "    ❌ header为空指针！");
        return false;
    }

    // 收集外部前驱
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    开始遍历前驱...");
    auto predecessors = header->getPredecessors();
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    前驱列表大小: " + std::to_string(predecessors.size()));

    int predIndex = 0;
    for (auto pred : predecessors) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    处理前驱[" + std::to_string(predIndex) + "]...");
        if (!pred) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      前驱[" + std::to_string(predIndex) + "]: <nullptr> (跳过)");
            predIndex++;
            continue;
        }

        // 添加更强的安全检查
        try {
            std::string predName = pred->getName();
            std::string message = "      前驱[" + std::to_string(predIndex) + "]: " + predName;
            if (!containsBlock(loop, pred)) {
                message += " (外部)";
                externalPreds.push_back(pred);
            } else {
                message += " (内部)";
            }
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, message);
        } catch (...) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      前驱[" + std::to_string(predIndex) + "]: <无效指针> (跳过)");
        }
        predIndex++;
    }
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    前驱遍历完成");

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    外部前驱数: " + std::to_string(externalPreds.size()));

    if (externalPreds.size() <= 1) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ 已满足preheader条件");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ 已满足preheader条件");
        return false; // 已经满足条件
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ⚠️  需要创建preheader");

    // 创建preheader - 使用IR的insertBasicBlockBefore函数插入到header之前
    std::string name = header->getName() + ".preheader";
    auto preheader = new sysy::BasicBlock(name);
    function->insertBasicBlockBefore(preheader, header);
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    创建新基本块: " + name + " (在 " + header->getName() + " 之前)");

    // 重定向外部前驱
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    重定向外部前驱...");
    for (auto pred : externalPreds) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      重定向: " + pred->getName() + " -> " + preheader->getName());
        redirectBranches(pred, header, preheader);
        updatePhiNodes(pred, preheader, header);
    }

    // preheader跳转到header - 使用IRBuilder创建无条件分支
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    创建preheader到header的分支");
    sysy::IRBuilder builder(preheader);
    builder.createUncondBrInst(header, {});

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ preheader创建完成: " + name);
    return true;
}

bool LoopSimplifyPass::ensureSingleLatch(Loop* loop, sysy::Function* function) {
    auto header = loop->header;
    std::vector<sysy::BasicBlock*> latches;

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    检查循环latch...");
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    检查循环latch...");

    // 收集所有latch
    for (auto pred : header->getPredecessors()) {
        if (!pred) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      前驱: <nullptr> (跳过)");
            continue;
        }

        // 安全地获取前驱名称
        std::string predName;
        try {
            predName = pred->getName();
        } catch (...) {
            predName = "<无效指针>";
        }

        std::string message = "      前驱: " + predName;
        if (containsBlock(loop, pred)) {
            message += " (latch)";
            latches.push_back(pred);
        } else {
            message += " (外部)";
        }
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, message);
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    latch数量: " + std::to_string(latches.size()));

    if (latches.size() <= 1) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ 已满足单一latch条件");
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ 已满足单一latch条件");
        return false; // 已经满足条件
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ⚠️  需要创建统一latch");

    // 创建统一latch - 尝试在exit块之前插入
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
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    创建新基本块: " + name + " (在 " + exitBlock->getName() + " 之前)");
        // 创建新的基本块
        unifiedLatch = new sysy::BasicBlock(name);
        // 使用 IR.h 中的 insertBasicBlockBefore 函数
        function->insertBasicBlockBefore(unifiedLatch, exitBlock);
    } else {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    创建新基本块: " + name + " (在函数末尾)");
        unifiedLatch = createNewBasicBlock(name, function);
    }

    // 第一步：收集header中PHI节点的信息
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    收集header PHI节点信息...");
    std::vector<sysy::PhiInst*> headerPhis;
    for (auto& inst : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            headerPhis.push_back(phi);
        }
    }

    // 第二步：在unifiedLatch中创建合并PHI节点
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    在unifiedLatch中创建合并PHI节点...");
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
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      添加incoming: " + headerPhi->getIncomingValue(i)->getName()
                              + " from " + latch->getName());
                    break;
                }
            }
        }
        mergedValues.push_back(mergedPhi);
    }

    // 第三步：重定向所有latch到unifiedLatch
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    重定向所有latch...");
    for (auto latch : latches) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      重定向: " + latch->getName() + " -> " + unifiedLatch->getName());
        redirectBranches(latch, header, unifiedLatch);
    }

    // 第四步：更新header PHI节点，移除旧的latch incoming，添加新的unifiedLatch incoming
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    更新header PHI节点...");
    for (size_t i = 0; i < headerPhis.size(); ++i) {
        auto* headerPhi = headerPhis[i];
        auto* mergedValue = mergedValues[i];

        // 移除所有来自原始latch的incoming
        for (auto latch : latches) {
            for (int j = headerPhi->getNumIncomings() - 1; j >= 0; --j) {
                if (headerPhi->getIncomingBlock(j) == latch) {
                    headerPhi->removeIncoming(j);
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      移除incoming from " + latch->getName());
                }
            }
        }

        // 添加来自unifiedLatch的新incoming
        headerPhi->addIncoming(mergedValue, unifiedLatch);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "      添加新incoming from " + unifiedLatch->getName());
    }

    // 第五步：统一latch跳转到header
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    创建统一latch到header的分支");
    builder.createUncondBrInst(header, {});

    // 手动添加前驱/后继关系
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    添加前驱/后继关系: " + name + " -> " + header->getName());
    header->addPredecessor(unifiedLatch);
    unifiedLatch->addSuccessor(header);

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    ✅ 统一latch创建完成: " + name);
    return true;
}

bool LoopSimplifyPass::ensureDedicatedExits(Loop* loop, sysy::Function* function) {
    std::map<sysy::BasicBlock*, std::vector<sysy::BasicBlock*>> exitMap;

    // 收集所有出口边
    for (auto* bb : loop->getBlocks()) {
        // 跳过新创建的latch块，避免为其创建专用出口
        if (bb->getName().find(".latch") != std::string::npos) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    跳过latch块: " + bb->getName());
            continue;
        }

        // 跳过没有指令的基本块
        if (bb->getInstructions().empty()) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    跳过空基本块: " + bb->getName());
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
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    跳过指向latch的跳转: " + bb->getName() + " -> " + target->getName());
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
            // 检查是否已经是专用出口，避免重复创建
            std::string exitName = exitBlock->getName();
            if (exitName.find(".loopexit") != std::string::npos) {
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    跳过已存在的专用出口: " + exitName);
                continue;
            }

            std::string name = exitName + ".loopexit";

            // 检查是否已经存在同名的基本块
            bool nameExists = false;
            for (auto& bb : function->getBasicBlocks()) {
                if (bb->getName() == name) {
                    nameExists = true;
                    break;
                }
            }

            if (nameExists) {
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "    跳过重复的专用出口: " + name);
                continue;
            }

            auto dedicatedExit = createNewBasicBlock(name, function);

            // 重定向exiting blocks
            for (auto exitingBlock : exitingBlocks) {
                redirectBranches(exitingBlock, exitBlock, dedicatedExit);
            }

            // 更新PHI节点：移除所有exiting blocks，添加专用出口
            updatePhiNodesForDedicatedExit(exitingBlocks, dedicatedExit, exitBlock);

            // 更新PHI节点：移除所有exiting blocks，添加专用出口
            updatePhiNodesForDedicatedExit(exitingBlocks, dedicatedExit, exitBlock);

            // 专用出口跳转到原出口 - 使用IRBuilder创建无条件分支
            sysy::IRBuilder builder(dedicatedExit);
            builder.createUncondBrInst(exitBlock, {});

            // 手动添加前驱/后继关系
            exitBlock->addPredecessor(dedicatedExit);
            dedicatedExit->addSuccessor(exitBlock);

            // 手动添加前驱/后继关系
            exitBlock->addPredecessor(dedicatedExit);
            dedicatedExit->addSuccessor(exitBlock);

            changed = true;
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] Created dedicated exit: " + name);
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[LoopSimplify] Created dedicated exit: " + name);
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
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "        重定向分支: " + from->getName() + " 从 " + oldTarget->getName()
              + " 到 " + newTarget->getName());

    // 找到需要替换的终结指令
    auto& instructions = from->getInstructions();

    // 检查基本块是否有指令
    if (instructions.empty()) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          ⚠️  基本块 " + from->getName() + " 没有指令，跳过重定向");
        return;
    }

    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        auto& inst = *it;

        // 添加空指针检查
        if (!inst || !inst.get()) {
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          ⚠️  发现空指令，跳过");
            continue;
        }

        if (auto* br = dynamic_cast<sysy::UncondBrInst*>(inst.get())) {
            if (br->getBlock() == oldTarget) {
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          找到无条件分支，重定向到 " + newTarget->getName());

                // 更新前驱/后继关系
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          更新无条件分支: " + oldTarget->getName()
                          + " -> " + newTarget->getName());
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
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          ✅ 无条件分支重定向完成");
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
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          找到条件分支true目标，重定向到 " + newTarget->getName());
            }
            if (falseTarget == oldTarget) {
                falseTarget = newTarget;
                needsUpdate = true;
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          找到条件分支false目标，重定向到 " + newTarget->getName());
            }

            if (needsUpdate) {
                // 保存原始目标，用于更新前驱/后继关系
                sysy::BasicBlock* originalTrueTarget = condBr->getTrueBlock();
                sysy::BasicBlock* originalFalseTarget = condBr->getFalseBlock();

                // 更新前驱/后继关系
                if (trueTarget != originalTrueTarget) {
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          更新true分支: " + originalTrueTarget->getName()
                              + " -> " + trueTarget->getName());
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
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          更新false分支: " + originalFalseTarget->getName()
                              + " -> " + falseTarget->getName());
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
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          ✅ 条件分支重定向完成");
                return;
            }
        }
    }

    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "          ⚠️  未找到需要重定向的分支指令");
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

void LoopSimplifyPass::updatePhiNodesForDedicatedExit(const std::vector<sysy::BasicBlock*>& exitingBlocks,
                                                     sysy::BasicBlock* dedicatedExit, sysy::BasicBlock* exitBlock) {
    // 为专用出口创建PHI节点来合并来自多个exiting blocks的值
    std::map<sysy::PhiInst*, sysy::PhiInst*> exitPhiToDedicatedPhi;

    for (auto& inst : exitBlock->getInstructions()) {
        if (auto* exitPhi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 在专用出口中创建对应的PHI节点
            auto dedicatedPhi = new sysy::PhiInst(exitPhi->getType(), dedicatedExit, "");

            // 收集来自exiting blocks的值
            std::vector<std::pair<sysy::Value*, sysy::BasicBlock*>> incomingValues;
            for (auto exitingBlock : exitingBlocks) {
                for (int i = 0; i < exitPhi->getNumIncomings(); ++i) {
                    if (exitPhi->getIncomingBlock(i) == exitingBlock) {
                        incomingValues.push_back({exitPhi->getIncomingValue(i), exitingBlock});
                    }
                }
            }

            // 添加incoming values到专用出口的PHI节点
            for (auto& [value, block] : incomingValues) {
                dedicatedPhi->addIncoming(value, block);
            }

            // 将专用出口的PHI节点添加到基本块
            dedicatedExit->getInstructions().emplace_back(dedicatedPhi);
            exitPhiToDedicatedPhi[exitPhi] = dedicatedPhi;
        }
    }

    // 更新原出口的PHI节点：移除所有exiting blocks，添加专用出口
    for (auto& inst : exitBlock->getInstructions()) {
        if (auto* exitPhi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 移除所有来自exiting blocks的incoming
            for (auto exitingBlock : exitingBlocks) {
                for (int i = exitPhi->getNumIncomings() - 1; i >= 0; --i) {
                    if (exitPhi->getIncomingBlock(i) == exitingBlock) {
                        exitPhi->removeIncoming(i);
                    }
                }
            }

            // 添加来自专用出口的incoming
            if (exitPhiToDedicatedPhi.count(exitPhi)) {
                exitPhi->addIncoming(exitPhiToDedicatedPhi[exitPhi], dedicatedExit);
            }
        }
    }
}

void LoopSimplifyPass::updatePhiNodesForDedicatedExit(const std::vector<sysy::BasicBlock*>& exitingBlocks,
                                                     sysy::BasicBlock* dedicatedExit, sysy::BasicBlock* exitBlock) {
    // 为专用出口创建PHI节点来合并来自多个exiting blocks的值
    std::map<sysy::PhiInst*, sysy::PhiInst*> exitPhiToDedicatedPhi;

    for (auto& inst : exitBlock->getInstructions()) {
        if (auto* exitPhi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 在专用出口中创建对应的PHI节点
            auto dedicatedPhi = new sysy::PhiInst(exitPhi->getType(), dedicatedExit, "");

            // 收集来自exiting blocks的值
            std::vector<std::pair<sysy::Value*, sysy::BasicBlock*>> incomingValues;
            for (auto exitingBlock : exitingBlocks) {
                for (int i = 0; i < exitPhi->getNumIncomings(); ++i) {
                    if (exitPhi->getIncomingBlock(i) == exitingBlock) {
                        incomingValues.push_back({exitPhi->getIncomingValue(i), exitingBlock});
                    }
                }
            }

            // 添加incoming values到专用出口的PHI节点
            for (auto& [value, block] : incomingValues) {
                dedicatedPhi->addIncoming(value, block);
            }

            // 将专用出口的PHI节点添加到基本块
            dedicatedExit->getInstructions().emplace_back(dedicatedPhi);
            exitPhiToDedicatedPhi[exitPhi] = dedicatedPhi;
        }
    }

    // 更新原出口的PHI节点：移除所有exiting blocks，添加专用出口
    for (auto& inst : exitBlock->getInstructions()) {
        if (auto* exitPhi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 移除所有来自exiting blocks的incoming
            for (auto exitingBlock : exitingBlocks) {
                for (int i = exitPhi->getNumIncomings() - 1; i >= 0; --i) {
                    if (exitPhi->getIncomingBlock(i) == exitingBlock) {
                        exitPhi->removeIncoming(i);
                    }
                }
            }

            // 添加来自专用出口的incoming
            if (exitPhiToDedicatedPhi.count(exitPhi)) {
                exitPhi->addIncoming(exitPhiToDedicatedPhi[exitPhi], dedicatedExit);
            }
        }
    }
}

} // namespace IRpass