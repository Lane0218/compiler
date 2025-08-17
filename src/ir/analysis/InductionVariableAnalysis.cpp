#include "ir/analysis/InductionVariableAnalysis.h"
#include "utils/Debug.h"

namespace IRpass {

// 辅助函数
bool InductionVariableAnalyzer::isPhiInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kPhi;
}

bool InductionVariableAnalyzer::isInductionVar(const sysy::Value* v, const Loop* loop) {
    if (!isPhiInst(dynamic_cast<const sysy::Instruction*>(v))) return false;

    // 利用Loop结构：检查PHI是否在循环头中
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    return inst && inst->getParent() == loop->header;
}

//==================== 归纳变量分析函数实现 ====================
// 归纳变量分析函数--------这里只分析了加减模式
InductionVariableInfo InductionVariableAnalyzer::analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi) {
    InductionVariableInfo info;

    if (!loop || !phi || !loop->header) {
        return info;
    }
    info.phi = phi;
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 分析PHI节点: " + phi->getName());
    
    // 步骤1：检查这个PHI是否在循环头的比较指令中使用
    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                // 检查PHI是否在比较指令中使用
                if (cmp->getOperand(0) == phi || cmp->getOperand(1) == phi) {
                    info.cmpInst = cmp;
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   PHI在比较指令中使用");

                    // 找到边界值（比较指令的另一个操作数）
                    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   比较指令操作数数量: " + std::to_string(cmp->getNumOperands()));
                    for (int i = 0; i < cmp->getNumOperands(); ++i) {
                        auto* operand = cmp->getOperand(i);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   操作数 " + std::to_string(i) + ": " + operand->getName() +
                                          " (是否为PHI: " + (operand == phi ? "是" : "否") + ")");
                        if (operand != phi) {
                            info.boundValue = operand;
                            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   找到边界值: " + info.boundValue->getName());
                            break;
                        }
                    }
                }
            }
        }
    }
    
    // 步骤2：分析PHI节点的incoming值，寻找初值和步长模式
    for (int i = 0; i < phi->getNumIncomings(); ++i) {
        sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
        sysy::Value* incomingValue = phi->getIncomingValue(i);
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   incoming " + std::to_string(i) + " 来自块: " + incomingBlock->getName());
        
        // 检查是否来自循环外（preheader）
        if (loop->blocks.find(incomingBlock) == loop->blocks.end()) {
            // 来自循环外的是初值
            info.initValue = incomingValue;
            Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   找到初值来自循环外: " + incomingBlock->getName());
        } else {
            // 来自循环内的，分析是否是步长模式
            if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(incomingValue)) {
                info.stepInst = binOp;
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   分析步长指令: " + binOp->getName());
                if (binOp->getKind() == sysy::Value::kAdd) {
                    // 检查是否是 phi + constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   找到步长常数（phi + const）");
                    } else if (binOp->getOperand(1) == phi && binOp->getOperand(0)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(0);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   找到步长常数（const + phi）");
                    }
                } else if (binOp->getKind() == sysy::Value::kSub) {
                    // 检查是否是 phi - constant 的形式
                    if (binOp->getOperand(0) == phi && binOp->getOperand(1)->getKind() == sysy::Value::kConstant) {
                        info.stepValue = binOp->getOperand(1);
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis]   找到步长常数（phi - const）");
                    }
                }
            }
        }
    }
    
    // 验证归纳变量的有效性
    info.isValid = (info.phi != nullptr &&
                   info.initValue != nullptr &&
                   info.stepValue != nullptr &&
                   info.cmpInst != nullptr &&
                   info.boundValue != nullptr);
    
    // 添加调试信息
    if (info.isValid) {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 归纳变量分析成功，详细信息:");
    } else {
        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 归纳变量分析失败，详细信息:");
    }
    info.print(std::cout);
    return info;
}

LoopInstructionInfo InductionVariableAnalyzer::analyzeLoopInstructions(Loop* loop) {
    LoopInstructionInfo info;
    if (!loop || !loop->header) {
        return info;
    }
    
    // 直接分析比较指令中的PHI操作数
    Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 开始分析循环条件中的PHI节点...");

    auto* term = loop->header->getTerminator();
    if (term && term->getKind() == sysy::Value::kCondBr) {
        auto* condBr = static_cast<sysy::CondBrInst*>(term);
        sysy::Value* cond = condBr->getCondition();
        if (auto* cmp = dynamic_cast<sysy::BinaryInst*>(cond)) {
            if (cmp->isCmp()) {
                // 直接分析比较指令中的PHI操作数
                for (int i = 0; i < cmp->getNumOperands(); ++i) {
                    if (auto* phi = dynamic_cast<sysy::PhiInst*>(cmp->getOperand(i))) {
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 发现比较指令中的PHI操作数: " + phi->getName());
                        Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 开始分析归纳变量PHI: " + phi->getName());

                        InductionVariableInfo ivInfo = analyzeInductionVariable(loop, phi);
                        if (ivInfo.isValid) {
                            info.inductionVars.push_back(ivInfo);
                        }
                    }
                }
            }
        }
    }

    // 收集所有其他PHI节点（不在比较指令中使用的）
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 检查这个PHI是否已经被分析过（是否在归纳变量列表中）
            bool isAnalyzed = false;
            for (const auto& ivInfo : info.inductionVars) {
                if (ivInfo.phi == phi) {
                    isAnalyzed = true;
                    break;
                }
            }

            if (!isAnalyzed) {
                info.otherPhis.push_back(phi);
                Utils::Debug::debug(Utils::DebugCategory::IR_OPT, "[InductionVariableAnalysis] 收集其他PHI节点: " + phi->getName());
            }
        }
    }
    
    // 收集循环体中的所有指令
    for (auto* block : loop->blocks) {
        if (block != loop->header) {  // 排除循环头
            for (auto& inst : block->getInstructions()) {
                info.bodyInsts.push_back(inst.get());
            }
        }
    }
    
    info.isValid = !info.inductionVars.empty();
    return info;
}

} // namespace IRpass
