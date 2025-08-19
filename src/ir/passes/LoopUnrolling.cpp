#include "passes/LoopUnrolling.h"
#include "IR.h" // 假设包含IR相关定义
#include "analysis/LoopAnalysis.h"
#include "IRBuilder.h"
#include "passes/IRUtils.h"
#include "Debug.h"
#include <vector>
#include <unordered_map>
#include <iostream>
#include <cmath>
#include <climits>
#include <set> // Added for std::set

namespace IRpass {

void runLoopUnroll(sysy::Function* function, IRPassInfoManager* passInfo) {
    if (!function || !passInfo) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 函数或passInfo为空，跳过");
        return;
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始处理函数: " + function->getName());
    LoopUnrollContext ctx;
    ctx.run(function, passInfo);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 完成处理函数: " + function->getName());
}

void LoopUnrollContext::run(sysy::Function* func, IRPassInfoManager* tp) {
    // 假设LoopInfo已通过其他Pass计算
    LoopInfo* lpctx = tp ? tp->getLoopInfo(func) : nullptr;
    if (!lpctx) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 无法获取LoopInfo，跳过函数: " + func->getName());
        return;
    }
    auto loops = lpctx->getLoops();
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到 " + std::to_string(loops.size()) + " 个循环");

    // 只处理顶层循环（没有父循环的循环），子循环会在递归中处理
    std::vector<Loop*> topLevelLoops;
    for (auto* loop : loops) {
        if (loop->getParent() == nullptr) {
            topLevelLoops.push_back(loop);
        }
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到 " + std::to_string(topLevelLoops.size()) + " 个顶层循环");

    // 从内到外处理循环（内层优先）
    // 记录已展开的循环名称，避免重复展开
    std::set<std::string> unrolledLoopNames;
    bool anyLoopUnrolled = false;
    int maxIterations = 10; // 防止无限循环的安全措施
    int iteration = 0;

    do {
        anyLoopUnrolled = false;
        iteration++;

        if (iteration > maxIterations) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 达到最大迭代次数，停止展开");
            break;
        }

        for (auto* loop : topLevelLoops) {
            std::string loopName = loop->header->getName();

            // 检查是否已经展开过这个循环
            // 1. 检查确切名称匹配
            // 2. 检查是否包含.unrolled后缀（表示已经被展开过）
            bool alreadyUnrolled = false;
            if (unrolledLoopNames.find(loopName) != unrolledLoopNames.end()) {
                alreadyUnrolled = true;
            } else if (loopName.find(".unrolled") != std::string::npos) {
                alreadyUnrolled = true;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检测到已展开的循环（包含.unrolled后缀）: " + loopName);
            }

            if (alreadyUnrolled) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 跳过已展开的循环: " + loopName);
                continue;
            }

            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始处理顶层循环: " + loopName);
            if (runInnerToOuter(loop, func)) {
                anyLoopUnrolled = true;
                unrolledLoopNames.insert(loopName);
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环被展开，重新分析: " + loopName);
                break; // 退出当前循环，重新分析
            }
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 完成处理顶层循环: " + loopName);
        }

        if (anyLoopUnrolled) {
            // 重新获取循环信息
            tp->refresh(func);
            lpctx = tp->getLoopInfo(func);
            if (!lpctx) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 重新获取循环信息失败");
                break;
            }

            // 重新获取所有循环和顶层循环
            auto loops = lpctx->getLoops();
            topLevelLoops.clear();
            for (auto* loop : loops) {
                if (loop->getParent() == nullptr) {
                    topLevelLoops.push_back(loop);
                }
            }
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 重新分析后找到 " + std::to_string(topLevelLoops.size()) + " 个顶层循环");
        }
    } while (anyLoopUnrolled);
}

bool LoopUnrollContext::runInnerToOuter(Loop* loop, sysy::Function* func) {
    if (!loop || !loop->header) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环或循环头为空，跳过");
        return false;
    }

    // 在处理前保存循环头的名称，避免use-after-free
    std::string loopHeaderName = loop->header->getName();
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理循环头: " + loopHeaderName);

    // 输出子循环信息
    auto& subLoops = loop->getSubLoops();
    if (!subLoops.empty()) {
        std::string subLoopNames = "[LoopUnroll] 子循环: ";
        for (auto* subLoop : subLoops) {
            if (subLoop && subLoop->header) {
                subLoopNames += subLoop->header->getName() + " ";
            }
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, subLoopNames);
    }
    // 先递归处理所有子循环
    for (auto* subLoop : subLoops) {
        runInnerToOuter(subLoop, func);
    }
    // 再处理当前循环
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始展开循环: " + loopHeaderName);
    runOnLoop(loop, func);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 完成展开循环: " + loopHeaderName);
}

bool LoopUnrollContext::shouldUnroll(Loop* loop) {
    // 实际实现中考虑循环规模、嵌套深度等启发式规则
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检查是否应该展开循环");

    // 跳过调试输出以避免访问已删除的基本块
    // 在循环展开过程中，Loop对象中的基本块指针可能指向已删除的内存
    // std::string loopHeaderName = loop->header ? loop->header->getName() : "unknown";
    // std::string blockNames = "[LoopUnroll][Debug] 循环 " + loopHeaderName + " 包含的基本块: ";
    // for (sysy::BasicBlock* block : loop->getBlocks()) {
    //     // 检查基本块是否仍然有效（未被删除）
    //     if (block && block->getParent()) {
    //         blockNames += block->getName() + " ";
    //     }
    // }
    // DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, blockNames);


    // 首先检查迭代次数，对于迭代次数过大的循环直接跳过
    int tripCount = estimateTripCount(loop);
    const int MAX_TRIP_COUNT_FOR_UNROLL = 10000; // 设置合理的上限
    if (tripCount > MAX_TRIP_COUNT_FOR_UNROLL) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环迭代次数过大(" +
                       std::to_string(tripCount) + " > " + std::to_string(MAX_TRIP_COUNT_FOR_UNROLL) +
                       ")，跳过展开以避免内存消耗过大");
        return false;
    }

    // 只允许简单的单块循环体：header + 一个latch块
    if (loop->getBlocks().size() > 2) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环包含多个基本块(" +
                       std::to_string(loop->getBlocks().size()) + ")，跳过展开以避免复杂控制流");
        return false;
    }

    // 检查循环体内是否有复杂控制流（条件分支等）
    for (sysy::BasicBlock* block : loop->getBlocks()) {
        if (block == loop->header) continue; // 跳过header，header的条件分支是正常的

        auto* term = block->getTerminator();
        if (term && term->getKind() == sysy::Value::kCondBr) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检测到循环体内的条件分支在块: " + block->getName() + "，跳过展开");
            return false;
        }
    }

    return true;
}

bool LoopUnrollContext::isConstBound(Loop* loop) {
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    if (!header || !latch) return false;

    // 1. 检查条件分支的边界值
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) return false;
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();

    // 判断是否为比较指令
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) return false;

    // 2. 检查比较指令中是否有归纳变量PHI
    sysy::PhiInst* iv = nullptr;
    for (int i = 0; i < 2; ++i) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(cmp->getOperand(i))) {
            iv = phi;
            break;
        }
    }
    if (!iv) return false;

    // 3. 检查边界值是否为常量
    bool hasBoundConstant = false;
    for (int i = 0; i < 2; ++i) {
        sysy::Value* operand = cmp->getOperand(i);
        if (operand != iv && operand->getKind() == sysy::Value::kConstant) {
            hasBoundConstant = true;
            break;
        }
    }
    if (!hasBoundConstant) return false;

    // 4. 检查latch块中是否有常量步长的加法或减法
    for (auto& instPtr : latch->getInstructions()) {
        auto* binOp = dynamic_cast<sysy::BinaryInst*>(instPtr.get());
        if (binOp && (binOp->getKind() == sysy::Value::kAdd || binOp->getKind() == sysy::Value::kSub)) {
            if (binOp->getOperand(0)->getKind() == sysy::Value::kConstant ||
                binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                return true;
            }
        }
    }
    return false;
}

void LoopUnrollContext::runOnLoop(Loop* loop, sysy::Function* func) {
    if (!shouldUnroll(loop)) {
        return;
    }
    if (isConstBound(loop)) {
        constUnroll(loop, func);
    } /*else {
        dynamicUnroll(loop, func);
    }*/
}

void LoopUnrollContext::constUnroll(Loop* loop, sysy::Function* func) {
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始常量展开循环: " + loop->header->getName());

    // 1. 获取循环结构信息
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    sysy::BasicBlock* preheader = nullptr;
    for (auto* pred : header->getPredecessors()) {
        if (loop->blocks.count(pred) == 0) {
            preheader = pred;
            break;
        }
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] header: " + (header ? header->getName() : "null"));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] latch: " + (latch ? latch->getName() : "null"));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] preheader: " + (preheader ? preheader->getName() : "null"));

    sysy::BasicBlock* exit = loop->exits.empty() ? nullptr : *loop->exits.begin();
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] exit: " + (exit ? exit->getName() : "null"));

    // 检查循环体结构：只允许简单的单块循环体
    // 循环应该只包含header和一个latch块
    if (loop->getBlocks().size() > 2) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环包含多个基本块(" +
                       std::to_string(loop->getBlocks().size()) + ")，跳过展开以避免复杂性");
        return;
    }

    // 检查是否包含break语句（有从循环内部直接到exit的跳转）
    bool hasComplexControlFlow = false;
    for (auto* block : loop->getBlocks()) {
        if (block == header) continue; // 跳过header，它的exit跳转是正常的循环退出条件
        auto* term = block->getTerminator();
        if (term) {
            // 检查是否有条件分支（除了简单的跳回header）
            if (term->getKind() == sysy::Value::kCondBr) {
                hasComplexControlFlow = true;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检测到循环体内的条件分支在块: " + block->getName());
                break;
            }
            // 检查是否有跳转到exit（break语句）
            for (int i = 0; i < term->getNumOperands(); ++i) {
                if (term->getOperand(i) == exit) {
                    hasComplexControlFlow = true;
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检测到break语句在块: " + block->getName());
                    break;
                }
            }
        }
        if (hasComplexControlFlow) break;
    }

    if (hasComplexControlFlow) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环包含复杂控制流，跳过展开以避免复杂性");
        return;
    }

    if (!header || !latch || !preheader || !exit) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环结构不完整，跳过展开");
        return;
    }

    // 2. 获取归纳变量、初值、步长、终值、比较类型
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤2: 获取归纳变量");
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 终结指令不是条件分支，跳过");
        return;
    }
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件不是比较指令，跳过");
        return;
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到比较指令");

    // 找到真正的归纳变量（在比较指令中使用的那个）
    sysy::PhiInst* iv = nullptr;
    sysy::Value* cmpOperand0 = cmp->getOperand(0);
    sysy::Value* cmpOperand1 = cmp->getOperand(1);

    for (auto& instPtr : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            // 检查这个PHI是否在比较指令中使用
            if (phi == cmpOperand0 || phi == cmpOperand1) {
                iv = phi;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到归纳变量PHI，在比较中使用");
                break;
            }
        }
    }
    if (!iv) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 未找到在比较中使用的PHI归纳变量，跳过");
        return;
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到PHI归纳变量");

    // 找到来自preheader的初值，而不是简单使用索引0
    sysy::ConstantValue* init = nullptr;
    for (int i = 0; i < iv->getNumIncomings(); ++i) {
        if (iv->getIncomingBlock(i) == preheader) {
            init = dynamic_cast<sysy::ConstantValue*>(iv->getIncomingValue(i));
            break;
        }
    }
    int unrollFactor = getBestUnrollFactor(loop);
    if(unrollFactor == 1) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 循环体太小，跳过");
        return;
    }
    if (!init) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 初值不是常量，跳过");
        return;
    }
    // 检查初值类型，支持整数和浮点数循环
    bool isFloatLoop = false;
    if (init->isI32() || init->isInt()) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到整数初值: " + std::to_string(init->getInt()));
    } else if (init->isFloat()) {
        isFloatLoop = true;
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到浮点数初值: " + std::to_string(init->getFloat()));
    } else {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 初值类型不支持，跳过");
        return;
    }

    // 提前分析所有PHI变量
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 分析原循环中的所有PHI变量");
    std::map<sysy::PhiInst*, sysy::Value*> phiInitValues;
    std::map<sysy::PhiInst*, sysy::Value*> phiUpdateValues; // 记录每个PHI的更新值
    sysy::PhiInst* sumPhi = nullptr;  // 用于记录sum变量的PHI

    for (auto& instPtr : header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
            // 根据incoming block来确定初值和更新值
            sysy::Value* initValue = nullptr;
            sysy::Value* updateValue = nullptr;

            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                if (phi->getIncomingBlock(i) == preheader) {
                    initValue = phi->getIncomingValue(i);
                } else if (phi->getIncomingBlock(i) == latch) {
                    updateValue = phi->getIncomingValue(i);
                }
            }

            if (initValue && updateValue) {
                phiInitValues[phi] = initValue;
                phiUpdateValues[phi] = updateValue;

                if (phi != iv) {
                    sumPhi = phi;  // 非归纳变量的PHI，应该是sum
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 记录sum变量PHI");
                } else {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 记录归纳变量PHI初值");
                }
            } else {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 警告：PHI节点缺少初值或更新值");
            }
        }
    }

    // 从归纳变量PHI节点的incoming value分析步长
    sysy::ConstantValue* step = nullptr;

    // 找到来自latch的incoming value
    sysy::Value* latchIncoming = nullptr;
    for (int i = 0; i < iv->getNumIncomings(); ++i) {
        if (iv->getIncomingBlock(i) == latch) {
            latchIncoming = iv->getIncomingValue(i);
            break;
        }
    }

    if (!latchIncoming) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 未找到来自latch的incoming value，跳过");
        return;
    }

    // 分析latchIncoming是如何从iv计算出来的
    if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(latchIncoming)) {
        if (binOp->getKind() == sysy::Value::kAdd) {
            // 检查是否是 iv + constant 的形式
            if (binOp->getOperand(0) == iv && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                step = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
            } else if (binOp->getOperand(1) == iv && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                step = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(0));
            }
        } else if (binOp->getKind() == sysy::Value::kSub) {
            // 检查是否是 iv - constant 的形式（减法只能是这种形式）
            if (binOp->getOperand(0) == iv && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                auto* constVal = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
                if (constVal) {
                    // 对于减法，步长是负数
                    if (constVal->isI32() || constVal->isInt()) {
                        step = sysy::ConstantValue::get(-constVal->getInt());
                    } else if (constVal->isFloat()) {
                        step = sysy::ConstantValue::get(-constVal->getFloat());
                    }
                }
            }
        }
    }

    if (!step) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步长不是常量，跳过");
        return;
    }
    // 检查步长类型，需要与循环类型匹配
    if (isFloatLoop) {
        if (!step->isFloat()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 浮点数循环的步长不是浮点数类型，跳过");
            return;
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到浮点数步长: " + std::to_string(step->getFloat()));
    } else {
        if (!step->isI32() && !step->isInt()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 整数循环的步长不是整数类型，跳过");
            return;
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到整数步长: " + std::to_string(step->getInt()));
    }

    // 如果步长是浮点数，无论初值类型如何，都将循环标记为浮点数循环
    if (step->isFloat()) {
        isFloatLoop = true;
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检测到浮点数步长，将循环标记为浮点数循环");
    }

    // 对于浮点数循环，暂时跳过展开（需要更复杂的处理）
    if (isFloatLoop) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 浮点数循环展开暂未完全实现，跳过");
        return;
    }

    // 确保步长是整数类型再调用getInt()
    if (!step->isI32() && !step->isInt()) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步长不是整数类型，无法获取整数值，跳过");
        return;
    }

    int stride = step->getInt();
    
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 展开因子: " + std::to_string(unrollFactor));

    // 计算剩余迭代次数，用于后续的条件检查
    int tripCount = estimateTripCount(loop);
    int remain = tripCount % unrollFactor;
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 迭代次数: " + std::to_string(tripCount) + ", 剩余: " + std::to_string(remain));

    // 声明epilogueBlock变量，稍后在需要时创建
    sysy::BasicBlock* epilogueBlock = nullptr;

    // 保存exit块的原始终结指令类型，用于后续判断
    bool exitWasReturnInst = false;
    auto* originalExitTerm = exit->getTerminator();
    if (originalExitTerm && originalExitTerm->getKind() == sysy::Value::kReturn) {
        exitWasReturnInst = true;
    }


    // 3. 新建主循环头 - 在原header位置插入
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤3: 创建新循环头");
    std::string newHeaderName = header->getName() + ".unrolled";
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 新循环头名称: " + newHeaderName);

    // 使用独立构造函数创建基本块，在原header位置之前插入
    sysy::BasicBlock* newHeader = new sysy::BasicBlock(newHeaderName);
    func->insertBasicBlockBefore(newHeader, header);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 新循环头创建成功，插入在原header之前");

    // 4. 使用cloneInstructionsAt复制原循环头中的所有指令
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤4: 复制原循环头中的所有指令");
    std::map<sysy::Value*, sysy::Value*> headerValueMap;

    // 使用cloneInstructionsAt复制原循环头中的所有指令（不包括终结指令）
    auto insertPos = newHeader->getInstructions().end();
    IRpass::cloneInstructionsAt(header, newHeader, insertPos, headerValueMap);

    // 手动复制终结指令（cloneInstructionsAt不会复制终结指令）
    auto* originalTerminator = header->getTerminator();
    if (originalTerminator) {
        IRBuilder headerBuilder(newHeader);
        if (originalTerminator->getKind() == sysy::Value::kBr) {
            // 复制无条件分支
            auto* brInst = static_cast<sysy::UncondBrInst*>(originalTerminator);
            auto* targetBlock = brInst->getTargetBlock();
            headerBuilder.createUncondBrInst(targetBlock, {});
        } else if (originalTerminator->getKind() == sysy::Value::kCondBr) {
            // 复制条件分支
            auto* condBrInst = static_cast<sysy::CondBrInst*>(originalTerminator);
            auto* condition = condBrInst->getCondition();
            auto* trueBlock = condBrInst->getTrueBlock();
            auto* falseBlock = condBrInst->getFalseBlock();

            // 如果条件是映射过的值，使用新值
            if (headerValueMap.count(condition)) {
                condition = headerValueMap[condition];
            }

            headerBuilder.createCondBrInst(condition, trueBlock, falseBlock, {}, {});
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 手动复制终结指令完成");
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 原循环头指令复制完成");

    // 从复制的指令中找到新的归纳变量PHI、其他PHI变量和比较指令
    sysy::PhiInst* newIV = nullptr;
    sysy::PhiInst* newSumPhi = nullptr;
    sysy::Instruction* newCmp = nullptr;

    for (auto& pair : headerValueMap) {
        if (pair.first == iv) {
            newIV = dynamic_cast<sysy::PhiInst*>(pair.second);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到新归纳变量PHI");
        } else if (sumPhi && pair.first == sumPhi) {
            newSumPhi = dynamic_cast<sysy::PhiInst*>(pair.second);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到新sum变量PHI");
        } else if (pair.first == cmp) {
            newCmp = dynamic_cast<sysy::Instruction*>(pair.second);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到新比较指令");
        }
    }

    // 手动设置复制的PHI节点的incoming关系（只设置来自preheader的incoming）
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 手动设置PHI节点的incoming关系（只设置来自preheader的）");
    for (auto& pair : headerValueMap) {
        if (auto* newPhi = dynamic_cast<sysy::PhiInst*>(pair.second)) {
            auto* origPhi = dynamic_cast<sysy::PhiInst*>(pair.first);
            if (origPhi) {
                // 只复制来自preheader的incoming关系，来自latch的incoming关系稍后处理
                for (int i = 0; i < origPhi->getNumIncomings(); ++i) {
                    sysy::Value* incomingValue = origPhi->getIncomingValue(i);
                    sysy::BasicBlock* incomingBlock = origPhi->getIncomingBlock(i);

                    // 只处理来自preheader的incoming
                    if (incomingBlock == preheader) {
                        // 如果incoming值在映射表中，使用映射后的值
                        if (headerValueMap.count(incomingValue)) {
                            incomingValue = headerValueMap[incomingValue];
                        }

                        // 添加incoming关系
                        newPhi->addIncoming(incomingValue, incomingBlock);
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 为PHI节点添加preheader incoming: 来自块 " + incomingBlock->getName());
                    }
                    // 来自latch的incoming关系将在后面的步骤中处理
                }
            }
        }
    }

    if (!newIV) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 错误：未找到新归纳变量PHI");
        return;
    }

    if (!newCmp) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 错误：未找到新比较指令");
        return;
    }

    // 5. 步长增量
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤5: 计算步长增量");
    sysy::ConstantValue* strideIncrement = sysy::ConstantValue::get(stride * unrollFactor);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步长增量: " + std::to_string(stride * unrollFactor));
    // sysy::Value* nextIV = builder.createBinaryInst(
    //     sysy::Instruction::kAdd, newIV->getType(), newIV, strideIncrement
    // );

    // 6. 新循环条件 - 暂时不创建，等unrolledBody创建后再处理
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤6: 获取终值");
    sysy::ConstantValue* endConst = nullptr;
    if (cmp->getOperand(0) == iv && cmp->getOperand(1)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(1));
    } else if (cmp->getOperand(1) == iv && cmp->getOperand(0)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(0));
    }
    if (!endConst) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 终值不是常量，跳过");
        return;
    }
    // 检查终值类型，需要与循环类型匹配
    if (isFloatLoop) {
        if (!endConst->isFloat()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 浮点数循环的终值不是浮点数类型，跳过");
            return;
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到浮点数终值: " + std::to_string(endConst->getFloat()));
    } else {
        if (!endConst->isI32() && !endConst->isInt()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 整数循环的终值不是整数类型，跳过");
            return;
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到整数终值: " + std::to_string(endConst->getInt()));
    }

    // 6.5. 修改复制的比较指令中的常量值，避免创建额外的展开条件检查
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤6.5: 修改比较指令中的常量值");
    if (remain > 0) {
        // 有epilogue的情况：需要修改比较指令中的终值
        int mainLoopIterations = (tripCount / unrollFactor) * unrollFactor;
        int newEndConstValue = calculateNewEndValue(cmp->getKind(), init->getInt(), mainLoopIterations);

        // 检查是否支持该比较类型
        if (newEndConstValue == init->getInt() && mainLoopIterations != 0) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 不支持的比较类型，跳过修改");
            goto skip_condition_modification;
        }

        sysy::ConstantValue* newEndValue = sysy::ConstantValue::get(newEndConstValue);
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 计算新终值: 主循环迭代次数=" + std::to_string(mainLoopIterations) +
                      ", 新终值=" + std::to_string(newEndConstValue));

        // 找到比较指令中的常量操作数并替换
        for (int i = 0; i < newCmp->getNumOperands(); ++i) {
            sysy::Value* operand = newCmp->getOperand(i);
            if (operand && operand->getKind() == sysy::Value::kConstant) {
                sysy::ConstantValue* constOperand = dynamic_cast<sysy::ConstantValue*>(operand);
                if (constOperand && constOperand->isI32() && constOperand->getInt() == endConst->getInt()) {
                    newCmp->setOperand(i, newEndValue);
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 修改比较指令操作数 " + std::to_string(i) +
                                  " 从 " + std::to_string(endConst->getInt()) + " 到 " + std::to_string(newEndValue->getInt()));
                    break;
                }
            }
        }
    }

skip_condition_modification:

    // 8. 重定向preheader到新循环 - 在创建完整结构后再处理
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤8: 准备重定向preheader");
    auto* preTerm = preheader->getTerminator();
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] preheader终结指令获取成功");
    // 暂时不重定向，等到完整结构创建后再处理

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤9: 分析循环块");
    // 跳过调试输出以避免访问已删除的基本块
    // std::string blockNames = "[LoopUnroll][Debug] loop->getBlocks() 内容: ";
    // for (auto* bb : loop->getBlocks()) {
    //     // 检查基本块是否仍然有效（未被删除）
    //     if (bb && bb->getParent()) {
    //         blockNames += bb->getName() + " ";
    //     }
    // }
    // DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, blockNames);

    // 9. 创建展开后的循环体 - 在原latch位置插入
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤9: 创建展开后的循环体");
    std::string unrolledBodyName = latch->getName() + ".unrolled";
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 展开体名称: " + unrolledBodyName);
    sysy::BasicBlock* unrolledBody = new sysy::BasicBlock(unrolledBodyName);
    func->insertBasicBlockBefore(unrolledBody, latch);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 展开体创建成功，插入在原latch之前");

    // 10. 在newHeader中创建条件检查和分支（暂时不设置跳转目标）
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤10: 在newHeader中创建条件检查");

    // 先不创建跳转，等到所有指令生成完毕后再创建条件分支
    // 这里只建立基本的前驱/后继关系
    newHeader->addSuccessor(unrolledBody);
    unrolledBody->addPredecessor(newHeader);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] newHeader->unrolledBody关系建立成功");

    IRBuilder bodyBuilder(unrolledBody);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] bodyBuilder创建成功");

    // 不在unrolledBody中创建PHI变量，而是直接使用值映射
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 准备值映射，不创建额外PHI变量");

    // PHI变量已在前面分析过了
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 使用已分析的PHI变量信息");

    // 在每个展开体中创建多个迭代
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 分析循环体基本块");
    std::vector<sysy::BasicBlock*> bodyBlocks;
    for (sysy::BasicBlock* bb : loop->getBlocks()) {
        if (bb != header) {
            bodyBlocks.push_back(bb);
        }
    }
    std::string bodyBlockNames = "[LoopUnroll][Debug] 循环体基本块列表: ";
    for (auto* bb : bodyBlocks) {
        // 检查基本块是否仍然有效（未被删除）
        if (bb && bb->getParent()) {
            bodyBlockNames += bb->getName() + " ";
        }
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, bodyBlockNames);

    // 为展开创建指令 - 使用累积的值映射
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始创建展开迭代，展开因子: " + std::to_string(unrollFactor));

    // 使用单一的值映射，累积所有迭代的映射
    std::map<sysy::Value*, sysy::Value*> valueMap;
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 值映射表创建成功");

    // 当前的归纳变量值，从newIV开始
    sysy::Value* currentIV = newIV;
    sysy::Value* currentSum = newSumPhi;  // 当前的sum值

    // 当前的其他PHI变量值
    std::map<sysy::PhiInst*, sysy::Value*> currentPhiValues;
    for (auto& [origPhi, initValue] : phiInitValues) {
        if (origPhi == iv) {
            currentPhiValues[origPhi] = currentIV;
        } else if (origPhi == sumPhi) {
            currentPhiValues[origPhi] = currentSum;
        } else {
            currentPhiValues[origPhi] = initValue;
        }
    }

    for (int i = 0; i < unrollFactor; i++) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理迭代 " + std::to_string(i));

        // 为当前迭代设置所有PHI变量值
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 设置迭代 " + std::to_string(i) + " 的变量值");
        valueMap[iv] = currentIV;
        for (auto& [origPhi, currentValue] : currentPhiValues) {
            valueMap[origPhi] = currentValue;
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 迭代 " + std::to_string(i) + " 值映射设置成功");

        // 克隆循环体中的每个基本块
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始克隆迭代 " + std::to_string(i) + " 的循环体");
        for (sysy::BasicBlock* origBB : bodyBlocks) {
            if (!origBB || !origBB->getParent()) continue; // 跳过已删除的基本块
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 克隆基本块: " + origBB->getName());

            // 使用cloneInstructionsAt函数在末尾插入指令
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 使用cloneInstructionsAt函数克隆指令");
            auto insertPos = unrolledBody->getInstructions().end();
            IRpass::cloneInstructionsAt(origBB, unrolledBody, insertPos, valueMap);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 完成基本块克隆");
        }

        // 更新当前变量值（包括最后一次迭代）
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新迭代 " + std::to_string(i) + " 的变量值");

        // 使用PHI节点的更新值信息来找到正确的更新指令
        // 对于每个PHI节点，我们知道它在原循环中的更新值（来自latch的incoming值）
        // 我们需要在valueMap中找到这些更新值的克隆版本

        for (auto& [origPhi, _] : phiInitValues) {
            // 获取该PHI在原循环中的更新值
            sysy::Value* origUpdateValue = phiUpdateValues[origPhi];

            std::string phiType = (origPhi == iv) ? "归纳变量" : "sum变量";
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理" + phiType + "的更新值");

            // 在valueMap中查找这个更新值的克隆版本
            if (valueMap.count(origUpdateValue)) {
                sysy::Value* clonedUpdateValue = valueMap[origUpdateValue];

                // 更新当前变量值
                currentPhiValues[origPhi] = clonedUpdateValue;

                if (origPhi == iv) {
                    currentIV = clonedUpdateValue;
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新归纳变量值");
                } else if (origPhi == sumPhi) {
                    currentSum = clonedUpdateValue;
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新sum变量值");
                }
            } else {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 未找到" + phiType + "更新值的克隆版本");
            }
        }

        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 迭代 " + std::to_string(i) + " 变量值更新成功");
    }

    // 输出unrolledBody中的所有指令
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 统计unrolledBody中的指令数量");
    int instIndex = 0;
    for (auto& instPtr : unrolledBody->getInstructions()) {
        instIndex++;
        (void)instPtr; // 避免未使用变量警告
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] unrolledBody中共有 " + std::to_string(instIndex) + " 条指令");

    // 11. 更新所有PHI变量 - 使用最后一次迭代的结果
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤11: 更新所有PHI变量");

    // 为所有复制的PHI变量添加来自unrolledBody的incoming
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始处理所有PHI变量，headerValueMap大小: " + std::to_string(headerValueMap.size()));

    for (auto& pair : headerValueMap) {
        if (auto* newPhi = dynamic_cast<sysy::PhiInst*>(pair.second)) {
            auto* origPhi = dynamic_cast<sysy::PhiInst*>(pair.first);
            if (origPhi) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理PHI变量，原PHI有 " + std::to_string(origPhi->getNumIncomings()) + " 个incoming");

                // 直接从原PHI节点获取来自latch的incoming值
                sysy::Value* updateValue = nullptr;
                for (int i = 0; i < origPhi->getNumIncomings(); ++i) {
                    sysy::BasicBlock* incomingBlock = origPhi->getIncomingBlock(i);
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] PHI incoming " + std::to_string(i) + " 来自块: " + (incomingBlock ? incomingBlock->getName() : "null"));
                    if (incomingBlock == latch) {
                        updateValue = origPhi->getIncomingValue(i);
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 找到来自latch的incoming值");
                        break;
                    }
                }

                if (updateValue) {
                    sysy::Value* finalValue = nullptr;

                    if (origPhi == iv) {
                        finalValue = currentIV;
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 添加归纳变量incoming");
                    } else if (origPhi == sumPhi) {
                        finalValue = currentSum;
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 添加sum变量incoming");
                    } else {
                        // 对于其他PHI变量，在valueMap中查找最终值
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 处理其他PHI变量，在valueMap中查找更新值");
                        if (valueMap.count(updateValue)) {
                            finalValue = valueMap[updateValue];
                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 添加其他PHI变量incoming，使用映射值");
                        } else {
                            // 如果在valueMap中找不到，使用原始的更新值
                            finalValue = updateValue;
                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 添加其他PHI变量incoming，使用原始值");
                        }
                    }

                    if (finalValue) {
                        newPhi->addIncoming(finalValue, unrolledBody);
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 成功添加PHI incoming");
                    } else {
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 警告：未找到PHI的最终值");
                    }
                } else {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 警告：PHI节点没有来自latch的incoming");
                }
            } else {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 警告：无法转换为原PHI节点");
            }
        }
    }

    // 12. 在unrolledBody中创建无条件跳转回newHeader
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤12: 在unrolledBody中创建跳转回newHeader");
    bodyBuilder.createUncondBrInst(newHeader, {});
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] unrolledBody跳转创建成功");

    // 13. 在newHeader中创建条件检查和分支
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤13: 在newHeader中创建条件分支");

    // 删除newHeader中原来的终结指令（从原循环头复制过来的）
    auto* oldTerminator = newHeader->getTerminator();
    if (oldTerminator) {
        // 使用安全的方法删除指令，避免use-after-free
        newHeader->removeInstructionSafe(oldTerminator);
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 删除newHeader中的原终结指令");
    }

    // 重新获取builder来操作newHeader
    IRBuilder headerBuilder(newHeader);

    // 对于部分展开，直接使用修改后的比较指令作为条件
    // 原条件：i < 10，修改后条件：i < 8 (当unrollFactor=8时)
    sysy::Value* condition = newCmp;
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 使用修改后的比较指令作为条件");
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件检查创建成功");

    // 调试：检查关键变量的状态 - 分步检查避免段错误
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始检查变量状态");

    bool conditionValid = (condition != nullptr);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] condition指针检查完成");

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 调试：condition=" + std::string(conditionValid ? "有效" : "空"));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 调试：unrolledBody=" + std::string(unrolledBody ? "有效" : "空"));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 调试：exit=" + std::string(exit ? "有效" : "空"));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 调试：remain=" + std::to_string(remain));

    // 如果需要epilogue，先创建epilogue块
    if (remain > 0) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始创建epilogue块");
        // 使用唯一的命名避免重名问题
        std::string epilogueName = header->getName() + ".epilogue";
        epilogueBlock = new sysy::BasicBlock(epilogueName);

        // 找到unrolledBody的下一个块，然后在其之前插入epilogue
        // 这样epilogue就会在unrolledBody之后
        sysy::BasicBlock* nextBlock = nullptr;
        auto blocks = func->getBasicBlocks();
        for (auto it = blocks.begin(); it != blocks.end(); ++it) {
            if (it->get() == unrolledBody) {
                auto nextIt = std::next(it);
                if (nextIt != blocks.end()) {
                    nextBlock = nextIt->get();
                }
                break;
            }
        }

        if (nextBlock) {
            func->insertBasicBlockBefore(epilogueBlock, nextBlock);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue块创建结果：成功，插入在" + nextBlock->getName() + "之前");
        } else {
            // 如果unrolledBody是最后一个块，直接添加到末尾
            func->addBasicBlock(epilogueBlock);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue块创建结果：成功，添加到函数末尾");
        }

        if (!epilogueBlock) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 创建epilogue块失败，使用原条件分支");
            // 如果创建失败，使用原条件分支
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 准备创建条件分支：condition->unrolledBody,exit");
            headerBuilder.createCondBrInst(
                condition,
                unrolledBody,
                exit,
                {},
                {}
            );
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件分支创建完成（无epilogue）");
        } else {
            // 有epilogue：false分支跳转到epilogue
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 准备创建条件分支：condition->unrolledBody,epilogue");
            headerBuilder.createCondBrInst(
                condition,
                unrolledBody,     // 继续主循环
                epilogueBlock,    // 跳转到epilogue
                {},
                {}
            );
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件分支创建完成（有epilogue）");
        }
    } else {
        // 没有epilogue：false分支跳转到exit
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 准备创建条件分支：condition->unrolledBody,exit（无剩余）");
        headerBuilder.createCondBrInst(
            condition,
            unrolledBody,  // 继续循环，跳到unrolledBody
            exit,          // 退出循环
            {},
            {}
        );
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件分支创建完成（无剩余）");
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 条件分支创建成功");

    // 14. 修复exit块的返回值 - 延迟到epilogue处理完成后
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤14: 延迟修复exit块返回值到epilogue处理完成后");

    // 手动建立前驱/后继关系
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 建立前驱/后继关系");
    newHeader->addPredecessor(unrolledBody);
    unrolledBody->addSuccessor(newHeader);
    exit->addPredecessor(newHeader);  // exit的前驱是newHeader，不是unrolledBody
    newHeader->addSuccessor(exit);    // newHeader的后继包括exit
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 前驱/后继关系建立成功");

    // 14. 现在重定向preheader到新循环
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤14: 重定向preheader到新循环");
    for (int i = 0; i < preTerm->getNumOperands(); ++i) {
        if (preTerm->getOperand(i) == header) {
            preTerm->setOperand(i, newHeader);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 重定向操作数 " + std::to_string(i));
        }
    }
    // 更新前驱/后继关系
    preheader->removeSuccessor(header);
    preheader->addSuccessor(newHeader);
    header->removePredecessor(preheader);
    newHeader->addPredecessor(preheader);
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] preheader重定向完成");

    // 步骤14.5: 更新其他可能指向原header的epilogue块
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤14.5: 更新其他epilogue块的跳转目标");
    for (auto& blockPtr : func->getBasicBlocks()) {
        auto* block = blockPtr.get();
        if (block->getName().find(".epilogue") != std::string::npos) {
            auto* term = block->getTerminator();
            if (term && term->getKind() == sysy::Value::kBr) {
                auto* uncondBr = static_cast<sysy::UncondBrInst*>(term);
                if (uncondBr->getOperand(0) == header) {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新epilogue块 " + block->getName() + " 的跳转目标");
                    uncondBr->setOperand(0, newHeader);
                    // 更新前驱/后继关系
                    block->removeSuccessor(header);
                    block->addSuccessor(newHeader);
                    header->removePredecessor(block);
                    newHeader->addPredecessor(block);
                }
            }
        }
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue块跳转目标更新完成");



    // 15. 不需要单独的latch块，直接在body中处理跳转
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤15: 跳转处理完成");

    // 16. epilogue loop - 在删除原始循环块之前创建
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤16: 处理epilogue循环");
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 估算的迭代次数: " + std::to_string(tripCount));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 剩余迭代次数: " + std::to_string(remain));

    // 不需要保存原始循环体块的指令，因为我们直接使用cloneInstructionsAt
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 跳过保存原始指令，直接使用cloneInstructionsAt");

    if (remain > 0 && epilogueBlock) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 填充epilogue展开，剩余迭代: " + std::to_string(remain));

        // 条件分支的重定向已在主循环条件创建时处理

        IRBuilder epiBuilder(epilogueBlock);

        // 计算epilogue的起始IV值
        // 注意：此时init已经通过类型检查，确保是整数类型
        // 但需要再次确认，因为isFloatLoop可能在步长检查后被修改
        if (!init->isI32() && !init->isInt()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 初值不是整数类型，无法创建epilogue，跳过");
            goto skip_epilogue;
        }
        int start = init->getInt();
        int startVal = start + unrollFactor * (tripCount / unrollFactor) * stride;
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue起始IV值: " + std::to_string(startVal));

        // 获取循环体基本块（参考unrolled_body的做法）
        std::vector<sysy::BasicBlock*> bodyBlocks;
        for (sysy::BasicBlock* bb : loop->getBlocks()) {
            if (bb != header) {
                bodyBlocks.push_back(bb);
            }
        }

        // 直接在epilogueBlock中展开剩余的迭代
        std::map<sysy::Value*, sysy::Value*> epiValueMap;

        // 初始化epilogue的起始值
        sysy::Value* currentEpiIV = newIV;  // 使用主循环的最终IV值
        sysy::Value* currentEpiSum = newSumPhi;  // 使用主循环的最终sum值

        for (int i = 0; i < remain; ++i) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue迭代 " + std::to_string(i));

            // 为当前迭代设置变量值
            epiValueMap[iv] = currentEpiIV;
            if (sumPhi) {
                epiValueMap[sumPhi] = currentEpiSum;
            }

            // 克隆循环体中的每个基本块（使用与unrolled_body相同的方法）
            for (sysy::BasicBlock* origBB : bodyBlocks) {
                if (!origBB || !origBB->getParent()) continue; // 跳过已删除的基本块
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue克隆基本块: " + origBB->getName());

                // 使用cloneInstructionsAt函数在末尾插入指令
                auto insertPos = epilogueBlock->getInstructions().end();
                IRpass::cloneInstructionsAt(origBB, epilogueBlock, insertPos, epiValueMap);
            }

            // 更新当前变量值为下一次迭代做准备
            for (auto& [origPhi, _] : phiInitValues) {
                sysy::Value* origUpdateValue = phiUpdateValues[origPhi];
                if (epiValueMap.count(origUpdateValue)) {
                    sysy::Value* clonedUpdateValue = epiValueMap[origUpdateValue];
                    if (origPhi == iv) {
                        currentEpiIV = clonedUpdateValue;
                    } else if (origPhi == sumPhi) {
                        currentEpiSum = clonedUpdateValue;
                    }
                }
            }
        }
        // epilogue展开完成，创建跳转到exit
        epiBuilder.createUncondBrInst(exit, {});

        // 更新前驱/后继关系
        epilogueBlock->addSuccessor(exit);
        exit->addPredecessor(epilogueBlock);


        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue展开完成，共展开 " + std::to_string(remain) + " 次迭代");

        // 现在修复exit块，通过值映射更新引用的值，保持原有的控制流结构
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 修复exit块，更新值映射");

        // 创建exit块的值映射，将原循环中的值映射到epilogue的最终计算值
        // exit块从epilogue跳转过来，应该使用epilogue中的最终计算值
        std::map<sysy::Value*, sysy::Value*> exitValueMap = epiValueMap;

        // 确保PHI变量映射到epilogue的最终值（覆盖epiValueMap中可能的旧值）
        for (auto& [origPhi, _] : phiInitValues) {
            if (origPhi == iv) {
                exitValueMap[origPhi] = currentEpiIV;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 映射归纳变量到epilogue最终值");
            } else if (origPhi == sumPhi) {
                exitValueMap[origPhi] = currentEpiSum;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 映射累积变量到epilogue最终值");
            }
        }

        // 更新exit块中所有指令的操作数
        for (auto& instPtr : exit->getInstructions()) {
            auto* inst = instPtr.get();
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                sysy::Value* operand = inst->getOperand(i);
                if (exitValueMap.count(operand)) {
                    inst->setOperand(i, exitValueMap[operand]);
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新exit块指令操作数");
                }
            }
        }

        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] exit块值映射更新完成");

        // 手动排列基本块顺序，确保epilogue在exit之前
        // 不使用自动重排，而是手动控制插入位置
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 手动调整epilogue块位置");

        // 修复后续块的phi节点，将来自原header的incoming改为来自epilogue
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 修复后续块的phi节点");

        // 直接检查epilogue的后继块中的phi指令
        for (auto* successorBlock : epilogueBlock->getSuccessors()) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 检查epilogue后继块: " + successorBlock->getName());

            // 检查该块中的phi节点
            for (auto& instPtr : successorBlock->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                    // 检查phi节点是否有来自原header的incoming
                    for (int i = 0; i < phi->getNumIncomings(); ++i) {
                        if (phi->getIncomingBlock(i) == header) {
                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 修复phi节点：将incoming从 " + header->getName() + " 改为 " + epilogueBlock->getName());

                            // 获取incoming值
                            sysy::Value* incomingValue = phi->getIncomingValue(i);

                            // 移除原来的incoming
                            phi->removeIncoming(i);

                            // 添加新的incoming，来自epilogue
                            phi->addIncoming(incomingValue, epilogueBlock);

                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] phi节点修复完成");
                            break; // 每个phi节点只会有一个来自header的incoming
                        }
                    }
                }
            }
        }
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 后续块phi节点修复完成");
    }

skip_epilogue:

    // 如果没有epilogue，通过值映射修复exit块
    if (remain == 0) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 没有epilogue，修复exit块");

        // 创建exit块的值映射，将原循环中的PHI节点映射到新循环头中的PHI节点
        // exit块从新循环头跳转过来，应该使用新循环头中的PHI节点
        std::map<sysy::Value*, sysy::Value*> exitValueMap;

        // 映射原循环PHI变量到新循环头中的对应PHI节点
        for (auto& [origPhi, _] : phiInitValues) {
            if (origPhi == iv && newIV) {
                exitValueMap[origPhi] = newIV;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 映射归纳变量到新循环头PHI节点（无epilogue）");
            } else if (origPhi == sumPhi && newSumPhi) {
                exitValueMap[origPhi] = newSumPhi;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 映射累积变量到新循环头PHI节点（无epilogue）");
            }
        }

        // 更新exit块中所有指令的操作数
        for (auto& instPtr : exit->getInstructions()) {
            auto* inst = instPtr.get();
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                sysy::Value* operand = inst->getOperand(i);
                if (exitValueMap.count(operand)) {
                    inst->setOperand(i, exitValueMap[operand]);
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新exit块指令操作数（无epilogue）");
                }
            }
        }

        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] exit块值映射更新完成（无epilogue）");
    }

    // 检查epilogue执行后unrolledBody是否被影响
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] epilogue处理完成");

    // 17. 删除原循环块
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤17: 删除原循环块");

    // 确认preheader已经正确重定向
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 确认preheader跳转目标");
    if (preTerm && preTerm->getKind() == sysy::Value::kBr) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] preheader跳转目标: " +
            (preTerm->getOperand(0) ? static_cast<sysy::BasicBlock*>(preTerm->getOperand(0))->getName() : "null"));
    }

    std::vector<sysy::BasicBlock*> toDelete;
    // 按正确的顺序删除：先删除header，再删除latch
    // 这样可以避免latch中的跳转指令引用已删除的header
    if (header != preheader && header != exit) {
        toDelete.push_back(header);
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 标记删除基本块(header): " + header->getName());
    }
    for (sysy::BasicBlock* bb : loop->getBlocks()) {
        if (bb != preheader && bb != exit && bb != header) {
            toDelete.push_back(bb);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 标记删除基本块: " + bb->getName());
        }
    }

    // 批量删除循环基本块的安全方法
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始批量删除循环基本块");

    // 0. 更新所有引用了要删除块中值的指令
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新所有引用了要删除块中值的指令");

    // 创建值映射表：从原值到新值的映射
    std::map<sysy::Value*, sysy::Value*> valueMapping;

    // 使用之前创建的headerValueMap来建立完整的值映射
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 使用headerValueMap建立完整的值映射");
    for (auto& [origValue, newValue] : headerValueMap) {
        valueMapping[origValue] = newValue;
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 映射值：原值 -> 新值");
    }

    // 额外映射header中的PHI节点到newHeader中的对应PHI节点（如果headerValueMap中没有）
    if (header && newHeader) {
        auto& headerInsts = header->getInstructions();
        auto& newHeaderInsts = newHeader->getInstructions();

        // 假设PHI节点在开头，按顺序映射
        auto newHeaderIt = newHeaderInsts.begin();
        for (auto& inst : headerInsts) {
            if (inst->getKind() == sysy::Value::kPhi) {
                // 如果还没有映射，则添加映射
                if (valueMapping.count(inst.get()) == 0) {
                    // 找到newHeader中对应的PHI节点
                    while (newHeaderIt != newHeaderInsts.end()) {
                        if ((*newHeaderIt)->getKind() == sysy::Value::kPhi) {
                            valueMapping[inst.get()] = (*newHeaderIt).get();
                            ++newHeaderIt;
                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 额外映射PHI节点：原 -> 新");
                            break;
                        }
                        ++newHeaderIt;
                    }
                }
            }
        }
    }

    // 先清理要删除基本块中的指令，避免use-def链损坏
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 清理要删除基本块中的指令");
    for (auto* block : toDelete) {
        if (!block) continue;

        // 清理该基本块中所有指令的use-def关系
        for (auto& inst : block->getInstructions()) {
            if (!inst) continue;

            // 如果这个指令有映射的新值，使用replaceAllUsesWith
            if (valueMapping.count(inst.get())) {
                sysy::Value* newValue = valueMapping[inst.get()];
                if (newValue && newValue != inst.get()) {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 替换指令的所有使用");
                    inst->replaceAllUsesWith(newValue);
                }
            }

            // 清理该指令的所有操作数引用（使用方清理）
            // 使用clearAllOperands来正确断开use-def关系
            if (auto* user = dynamic_cast<sysy::User*>(inst.get())) {
                user->clearAllOperands();
            }
        }
    }

    // 遍历所有基本块，更新引用了要删除块中值的指令
    for (auto& block : func->getBasicBlocks()) {
        if (!block) continue;

        // 跳过要删除的基本块
        if (std::find(toDelete.begin(), toDelete.end(), block.get()) != toDelete.end()) {
            continue;
        }

        for (auto& inst : block->getInstructions()) {
            // 特别处理PHI节点
            if (inst->getKind() == sysy::Value::kPhi) {
                auto* phi = static_cast<sysy::PhiInst*>(inst.get());

                // 检查是否有来自header的incoming
                for (int i = 0; i < phi->getNumIncomings(); ++i) {
                    if (phi->getIncomingBlock(i) == header) {
                        // 将来自header的incoming更新为来自newHeader
                        sysy::Value* incomingValue = phi->getIncomingValue(i);
                        if (valueMapping.count(incomingValue)) {
                            incomingValue = valueMapping[incomingValue];
                        }
                        phi->removeIncoming(i);
                        phi->addIncoming(incomingValue, newHeader);
                        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 更新PHI节点：header -> newHeader");
                        break;
                    }
                }
            }
        }
    }
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 完成所有基本块的引用更新");

    // 1. 先清理所有PHI节点中对要删除基本块的引用
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 清理PHI节点中的引用");
    std::set<sysy::PhiInst*> phisToCheck;
    for (auto* blockToDelete : toDelete) {
        if (!blockToDelete) continue;

        // 遍历所有基本块，查找引用了要删除基本块的phi节点
        for (auto& block : func->getBasicBlocks()) {
            if (!block) continue;
            // 跳过要删除的基本块
            if (std::find(toDelete.begin(), toDelete.end(), block.get()) != toDelete.end()) {
                continue;
            }

            for (auto& instPtr : block->getInstructions()) {
                if (auto* phi = dynamic_cast<sysy::PhiInst*>(instPtr.get())) {
                    // 检查phi节点是否引用了要删除的基本块
                    for (int i = phi->getNumIncomings() - 1; i >= 0; i--) {
                        if (phi->getIncomingBlock(i) == blockToDelete) {
                            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 从PHI节点中移除对要删除基本块的引用");
                            phi->removeIncoming(i);
                            phisToCheck.insert(phi);
                        }
                    }
                }
            }
        }
    }

    // 2. 断开要删除基本块之间的内部引用
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 断开要删除基本块的内部引用");
    for (auto* blockToDelete : toDelete) {
        if (!blockToDelete) continue;

        // 清理该基本块的终结指令，避免引用其他要删除的基本块
        auto* termInst = blockToDelete->getTerminator();
        if (termInst) {
            // 检查终结指令是否跳转到其他要删除的基本块
            bool hasInternalRef = false;
            for (int i = 0; i < termInst->getNumOperands(); ++i) {
                auto* operand = termInst->getOperand(i);
                if (std::find(toDelete.begin(), toDelete.end(), operand) != toDelete.end()) {
                    hasInternalRef = true;
                    break;
                }
            }

            if (hasInternalRef) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 替换内部引用的终结指令为unreachable: " + blockToDelete->getName());
                // 安全删除原终结指令
                auto* oldTerminator = blockToDelete->getTerminator();
                if (oldTerminator) {
                    blockToDelete->removeInstructionSafe(oldTerminator);
                }
                // 创建unreachable指令
                IRBuilder builder(blockToDelete);
                builder.createUnreachableInst();
            }
        }
    }

    // 3. 断开与外部基本块的前驱/后继关系
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 断开与外部基本块的关系");
    for (auto* blockToDelete : toDelete) {
        if (!blockToDelete) continue;

        // 断开与外部前驱的关系
        auto predecessors = blockToDelete->getPredecessors();
        for (auto* pred : predecessors) {
            if (std::find(toDelete.begin(), toDelete.end(), pred) == toDelete.end()) {
                // 外部前驱，需要断开关系
                pred->removeSuccessor(blockToDelete);
                blockToDelete->removePredecessor(pred);
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 断开外部前驱关系: " + pred->getName() + " -> " + blockToDelete->getName());
            }
        }

        // 断开与外部后继的关系
        auto successors = blockToDelete->getSuccessors();
        for (auto* succ : successors) {
            if (std::find(toDelete.begin(), toDelete.end(), succ) == toDelete.end()) {
                // 外部后继，需要断开关系
                succ->removePredecessor(blockToDelete);
                blockToDelete->removeSuccessor(succ);
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 断开外部后继关系: " + blockToDelete->getName() + " -> " + succ->getName());
            }
        }
    }

    // 4. 现在可以安全地删除基本块了
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 开始删除基本块");
    for (sysy::BasicBlock* bb : toDelete) {
        if (!bb) continue;
        std::string bbName = bb->getName(); // 在删除前保存名称
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 删除基本块: " + bbName);

        // 使用Function的removeBasicBlock方法
        auto* parent = bb->getParent();
        if (parent) {
            // 确保前驱和后继都已清空（removeBasicBlock的要求）
            bb->clearPredecessors();
            // 手动清理后继关系
            auto successors = bb->getSuccessors(); // 复制一份
            for (auto* succ : successors) {
                bb->removeSuccessor(succ);
            }
            parent->removeBasicBlock(bb);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 基本块已从函数中移除: " + bbName);
        }
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 原循环块删除完成");

    // 18. 基本块顺序已通过正确插入位置控制
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤18: 基本块顺序已通过插入位置控制");
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 新块已在正确位置插入，无需额外重排");

    // 19. 验证生成的IR
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 步骤19: 验证生成的IR");

    // 验证newHeader
    if (newHeader) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 验证newHeader: " + newHeader->getName());
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] newHeader指令数: " + std::to_string(newHeader->getInstructions().size()));
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] newHeader前驱数: " + std::to_string(newHeader->getPredecessors().size()));
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] newHeader后继数: " + std::to_string(newHeader->getSuccessors().size()));
    }

    // 验证unrolledBody
    if (unrolledBody) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] 验证unrolledBody: " + unrolledBody->getName());
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] unrolledBody指令数: " + std::to_string(unrolledBody->getInstructions().size()));
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] unrolledBody前驱数: " + std::to_string(unrolledBody->getPredecessors().size()));
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] unrolledBody后继数: " + std::to_string(unrolledBody->getSuccessors().size()));
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT, "[LoopUnroll] IR验证完成");
}

void LoopUnrollContext::dynamicUnroll(Loop* loop, sysy::Function* func) {
    // 简化版：部分展开（例如4次）
    BasicBlock* header = loop->header;
    BasicBlock* preheader = nullptr;
    for (auto* pred : header->getPredecessors()) {
        if (loop->blocks.count(pred) == 0) {
            preheader = pred;
            break;
        }
    }
    BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    BasicBlock* exit = loop->exits.empty() ? nullptr : *loop->exits.begin();
    (void)exit; // 避免未使用变量警告
    // 创建展开后的控制流
    BasicBlock* unrolledBody = new BasicBlock();
    func->addBasicBlock(unrolledBody);
    // 克隆循环体到新基本块
    std::map<sysy::Value*, sysy::Value*> valueMap;
    // 使用cloneInstructionsAt替代单条指令克隆
    auto insertPos = unrolledBody->getInstructions().end();
    IRpass::cloneInstructionsAt(header, unrolledBody, insertPos, valueMap);
    // 重写控制流
    auto* preTerm = preheader->getTerminator();
    if (preTerm->getKind() == sysy::Value::kBr) {
        preTerm->setOperand(0, unrolledBody);
    } else if (preTerm->getKind() == sysy::Value::kCondBr) {
        if (preTerm->getOperand(1) == header) preTerm->setOperand(1, unrolledBody);
        if (preTerm->getOperand(2) == header) preTerm->setOperand(2, unrolledBody);
    }
    // 更新latch分支
    auto* latchTerm = latch->getTerminator();
    if (latchTerm->getKind() == sysy::Value::kBr) {
        latchTerm->setOperand(0, header);
    } else if (latchTerm->getKind() == sysy::Value::kCondBr) {
        if (latchTerm->getOperand(1) == unrolledBody) latchTerm->setOperand(1, header);
        if (latchTerm->getOperand(2) == unrolledBody) latchTerm->setOperand(2, header);
    }
    // 添加条件检查
    auto* unrolledTerm = unrolledBody->getTerminator();
    if (unrolledTerm->getKind() == sysy::Value::kBr) {
        unrolledTerm->setOperand(0, header);
    } else if (unrolledTerm->getKind() == sysy::Value::kCondBr) {
        if (unrolledTerm->getOperand(1) == unrolledBody) unrolledTerm->setOperand(1, header);
        if (unrolledTerm->getOperand(2) == unrolledBody) unrolledTerm->setOperand(2, header);
    }
}

bool LoopUnrollContext::isLoadStoreIntensiveLoop(Loop* loop) {
    if (!loop) return false;

    int totalInstructions = 0;
    int loadStoreInstructions = 0;

    // 统计循环体中的指令
    for (auto* bb : loop->getBlocks()) {
        for (auto& instPtr : bb->getInstructions()) {
            auto* inst = instPtr.get();
            totalInstructions++;

            // 检查是否为load或store指令
            if (inst->getKind() == sysy::Value::kLoad ||
                inst->getKind() == sysy::Value::kStore) {
                loadStoreInstructions++;
            }
        }
    }

    

    // 计算load-store指令的比例
    double loadStoreRatio = static_cast<double>(loadStoreInstructions) / totalInstructions;

    // 如果load-store指令占比超过40%，认为是load-store密集型循环
    // 这个阈值可以根据实际情况调整
    return loadStoreRatio >= 0.4;
}

int LoopUnrollContext::getBestUnrollFactor(Loop* loop) {
    // 1. 计算循环体指令数量
    int loopSize = 0;
    for (auto* bb : loop->getBlocks()) {
        loopSize += bb->getInstructions().size();
    }

    // 2. 估算循环迭代次数（静态或启发式）
    int tripCount = estimateTripCount(loop);

    // 3. 检测是否为load-store密集型循环
    bool isLoadStoreIntensive = isLoadStoreIntensiveLoop(loop);

    // 4. 基于ARM优化的启发式规则
    int factor = 1;

    // 小循环体且迭代次数少：部分展开 (ARM友好)
    if (loopSize <= 6) {  // 降低阈值
            factor = tripCount > 0 ? std::min(8, tripCount) : 4; // 最大8次展开
    }
    // 中等循环体：部分展开 (降低寄存器压力)
    else if (loopSize <= 15) {  // 显著降低阈值
    
            factor = tripCount > 0 ? std::min(4, tripCount) : 2; // 最大4次
        
    }
    // 大循环体：极保守展开 (避免缓存污染)
    else if (loopSize <= 25) {
       
            factor = 1; // 最大2次
        
    }

    // 对于部分展开，保证返回值为2的幂（1,2,4,8,16...）
    if (factor < 1) return 1;
    int pow2 = 1;
    while (pow2 * 2 <= factor) pow2 *= 2;
    return pow2;
}

// Minimal stub for trip count estimation
int LoopUnrollContext::estimateTripCount(Loop* loop) {
    // 只处理简单归纳变量循环：i = init; i < end; i += step
    if (!loop || !loop->header) return -1;
    sysy::BasicBlock* header = loop->header;
    sysy::BasicBlock* latch = loop->latches.empty() ? nullptr : *loop->latches.begin();
    if (!header || !latch) return -1;
    // 1. 找到条件分支
    auto* term = header->getTerminator();
    if (!term || term->getKind() != sysy::Value::kCondBr) return -1;
    auto* condBr = static_cast<sysy::CondBrInst*>(term);
    sysy::Value* cond = condBr->getCondition();
    // 2. 判断是否为比较指令
    auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond);
    if (!cmp || cmp->getKind() < sysy::Value::kICmpEQ || cmp->getKind() > sysy::Value::kICmpGE) return -1;
    // 3. 找到PHI归纳变量 - 应该是在比较指令中使用的PHI
    sysy::PhiInst* iv = nullptr;

    // 检查比较指令的操作数，找到对应的PHI节点
    for (int i = 0; i < 2; ++i) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(cmp->getOperand(i))) {
            iv = phi;
            break;
        }
    }

    if (!iv) return -1;
    // 4. 获取初值 - 根据incoming block来确定
    sysy::ConstantValue* init = nullptr;
    sysy::BasicBlock* preheader = nullptr;
    for (auto* pred : header->getPredecessors()) {
        if (loop->blocks.count(pred) == 0) {
            preheader = pred;
            break;
        }
    }
    if (!preheader) return -1;

    for (int i = 0; i < iv->getNumIncomings(); ++i) {
        if (iv->getIncomingBlock(i) == preheader) {
            init = dynamic_cast<sysy::ConstantValue*>(iv->getIncomingValue(i));
            break;
        }
    }
    if (!init) return -1;

    // 检查初值类型，支持整数和浮点数循环
    bool isFloatLoop = false;
    double start = 0.0;
    if (init->isI32() || init->isInt()) {
        start = static_cast<double>(init->getInt());
    } else if (init->isFloat()) {
        isFloatLoop = true;
        start = static_cast<double>(init->getFloat());
    } else {
        return -1; // 不支持的类型
    }
    // 5. 获取终值
    sysy::ConstantValue* endConst = nullptr;
    if (cmp->getOperand(0) == iv && cmp->getOperand(1)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(1));
    } else if (cmp->getOperand(1) == iv && cmp->getOperand(0)->getKind() == sysy::Value::kConstant) {
        endConst = dynamic_cast<sysy::ConstantValue*>(cmp->getOperand(0));
    }
    if (!endConst) return -1;

    // 检查终值类型，需要与循环类型匹配
    double end = 0.0;
    if (isFloatLoop) {
        if (!endConst->isFloat()) return -1;
        end = static_cast<double>(endConst->getFloat());
    } else {
        if (!endConst->isI32() && !endConst->isInt()) return -1;
        end = static_cast<double>(endConst->getInt());
    }
    // 6. 从归纳变量PHI节点的incoming value分析步长
    sysy::ConstantValue* stepConst = nullptr;

    // 找到来自latch的incoming value
    sysy::Value* latchIncoming = nullptr;
    for (int i = 0; i < iv->getNumIncomings(); ++i) {
        if (iv->getIncomingBlock(i) == latch) {
            latchIncoming = iv->getIncomingValue(i);
            break;
        }
    }

    if (!latchIncoming) return -1;

    // 分析latchIncoming是如何从iv计算出来的
    if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(latchIncoming)) {
        if (binOp->getKind() == sysy::Value::kAdd) {
            // 检查是否是 iv + constant 的形式
            if (binOp->getOperand(0) == iv && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                stepConst = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
            } else if (binOp->getOperand(1) == iv && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                stepConst = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(0));
            }
        } else if (binOp->getKind() == sysy::Value::kSub) {
            // 检查是否是 iv - constant 的形式（减法只能是这种形式）
            if (binOp->getOperand(0) == iv && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                auto* constVal = dynamic_cast<sysy::ConstantValue*>(binOp->getOperand(1));
                if (constVal) {
                    // 对于减法，步长是负数
                    if (constVal->isI32() || constVal->isInt()) {
                        stepConst = sysy::ConstantValue::get(-constVal->getInt());
                    } else if (constVal->isFloat()) {
                        stepConst = sysy::ConstantValue::get(-constVal->getFloat());
                    }
                }
            }
        }
    }

    if (!stepConst) return -1;

    // 检查步长类型，需要与循环类型匹配
    double step = 0.0;
    if (isFloatLoop) {
        if (!stepConst->isFloat()) return -1;
        step = static_cast<double>(stepConst->getFloat());
    } else {
        if (!stepConst->isI32() && !stepConst->isInt()) return -1;
        step = static_cast<double>(stepConst->getInt());
    }
    if (step == 0.0) return -1;

    // 7. 根据比较类型计算trip count
    double tripCount = -1.0;
    switch (cmp->getKind()) {
        case sysy::Value::kICmpLT:
        case sysy::Value::kFCmpLT:
            tripCount = (end - start) / step;
            break;
        case sysy::Value::kICmpLE:
        case sysy::Value::kFCmpLE:
            tripCount = (end - start + step) / step;
            break;
        case sysy::Value::kICmpGT:
        case sysy::Value::kFCmpGT:
            tripCount = (start - end) / step;
            break;
        case sysy::Value::kICmpGE:
        case sysy::Value::kFCmpGE:
            tripCount = (start - end + step) / step;
            break;
        case sysy::Value::kICmpNE:
        case sysy::Value::kFCmpNE:
            // 对于 != 比较，通常是 while(c) 形式，即 c != 0
            // 如果步长为负数且终值为0，计算从start到0的迭代次数
            if (end == 0.0 && step < 0.0) {
                tripCount = start / (-step);
            } else if (end == 0.0 && step > 0.0) {
                // 如果是正步长，从start递增到0（不常见）
                tripCount = (end - start) / step;
            } else {
                // 其他情况暂不支持
                return -1;
            }
            break;
        case sysy::Value::kICmpEQ:
        case sysy::Value::kFCmpEQ:
            // 对于 == 比较，通常不是标准的循环形式，暂不支持
            return -1;
        default:
            return -1;
    }

    if (tripCount <= 0.0) return -1;

    // 对于浮点数循环，由于精度问题，我们保守估计
    if (isFloatLoop) {
        // 浮点数循环的迭代次数估计可能不准确，限制最大值
        return static_cast<int>(std::min(tripCount, 100.0));
    }

    return static_cast<int>(tripCount);
}
// 辅助函数：计算部分展开的新终值
int LoopUnrollContext::calculateNewEndValue(sysy::Value::Kind cmpKind, int startValue, int mainLoopIterations) {
    switch (cmpKind) {
        case sysy::Value::kICmpLT:
            // 原条件：i < end，新条件：i < (start + mainLoopIterations)
            return startValue + mainLoopIterations;
        case sysy::Value::kICmpLE:
            // 原条件：i <= end，新条件：i <= (start + mainLoopIterations - 1)
            return startValue + mainLoopIterations - 1;
        case sysy::Value::kICmpGT:
            // 原条件：i > end，新条件：i > (start - mainLoopIterations)
            return startValue - mainLoopIterations;
        case sysy::Value::kICmpGE:
            // 原条件：i >= end，新条件：i >= (start - mainLoopIterations + 1)
            return startValue - mainLoopIterations + 1;
        case sysy::Value::kICmpNE:
            // 原条件：i != 0，新条件：i != (剩余迭代次数)
            // 对于递减循环（如 c = 10; while(c) { c--; }），
            // 主循环执行8次后，c变为2，剩余2次迭代在epilogue中处理
            // 所以新条件应该是 c != 2
            return startValue - mainLoopIterations;
        default:
            return startValue; // 不支持的比较类型，返回原值
    }
}




} // namespace IRpass

