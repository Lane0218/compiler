//InductionVariableAnalysis.h
#pragma once
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include <vector>
#include <iostream>

using namespace sysy;

namespace IRpass {

// 归纳变量信息结构
struct InductionVariableInfo {
    sysy::PhiInst* phi = nullptr;           // 归纳变量的PHI节点
    sysy::Value* initValue = nullptr;       // 初始值
    sysy::Value* stepValue = nullptr;       // 步长值
    sysy::Instruction* stepInst = nullptr;  // 步长计算指令
    sysy::Value* boundValue = nullptr;      // 边界值 - 结束值
    sysy::Instruction* cmpInst = nullptr;   // 比较指令
    bool isValid = false;                   // 是否有效

    void print(std::ostream& os) const {
        os << "InductionVariableInfo:\n";
        // PHI节点信息
        if (phi) {
            std::string phiName = phi->getName();
            if (phiName.empty()) {
                phiName = "unnamed_phi";
            }
            os << "  phi: " << phiName << " (PHI节点)\n";
        } else {
            os << "  phi: null\n";
        }
        // 初值信息
        if (initValue) {
            os << "  initValue: " << initValue->getName();
            if (initValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(initValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else {
                os << " (类型: " << static_cast<int>(initValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  initValue: null\n";
        }
        // 步长值信息
        if (stepValue) {
            os << "  stepValue: " << stepValue->getName();
            if (stepValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(stepValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else {
                os << " (类型: " << static_cast<int>(stepValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  stepValue: null\n";
        }
        // 步长指令信息
        if (stepInst) {
            std::string stepName = stepInst->getName();
            if (stepName.empty()) {
                stepName = "unnamed_inst";
            }
            os << "  stepInst: " << stepName << " (" << stepInst->getOpcodeName() << ")\n";
        } else {
            os << "  stepInst: null\n";
        }
        // 边界值信息
        if (boundValue) {
            os << "  boundValue: " << boundValue->getName();
            if (boundValue->getKind() == sysy::Value::kConstant) {
                if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(boundValue)) {
                    if (constVal->isI32() || constVal->isInt()) {
                        os << " (常数: " << constVal->getInt() << ")";
                    } else if (constVal->isFloat()) {
                        os << " (常数: " << constVal->getFloat() << ")";
                    } else {
                        os << " (常数)";
                    }
                } else {
                    os << " (常数)";
                }
            } else if (boundValue->getKind() == sysy::Value::kLoad) {
                os << " (Load指令)";
            } else {
                os << " (类型: " << static_cast<int>(boundValue->getKind()) << ")";
            }
            os << "\n";
        } else {
            os << "  boundValue: null\n";
        }
        // 比较指令信息
        if (cmpInst) {
            os << "  cmpInst: " << cmpInst->getName() << " (类型: " << static_cast<int>(cmpInst->getKind()) << ")\n";
        } else {
            os << "  cmpInst: null\n";
        }
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 循环相关指令信息结构
struct LoopInstructionInfo {
    std::vector<InductionVariableInfo> inductionVars;  // 归纳变量列表
    std::vector<sysy::PhiInst*> otherPhis;            // 其他PHI节点
    std::vector<sysy::Instruction*> bodyInsts;        // 循环体指令
    bool isValid = false;                             // 是否有效

    void print(std::ostream& os) const {
        os << "LoopInstructionInfo:\n";
        os << "  inductionVars: " << inductionVars.size() << " variables\n";
        for (size_t i = 0; i < inductionVars.size(); ++i) {
            os << "  [" << i << "] ";
            inductionVars[i].print(os);
        }
        os << "  otherPhis: " << otherPhis.size() << " phi nodes\n";
        os << "  bodyInsts: " << bodyInsts.size() << " instructions\n";
        os << "  isValid: " << (isValid ? "true" : "false") << "\n";
    }
};

// 归纳变量分析器类
class InductionVariableAnalyzer {
public:
    /// 分析循环中的所有指令信息
    LoopInstructionInfo analyzeLoopInstructions(Loop* loop);
    
    /// 分析单个归纳变量
    InductionVariableInfo analyzeInductionVariable(Loop* loop, sysy::PhiInst* phi);
    
    /// 检查是否为归纳变量
    bool isInductionVar(const sysy::Value* v, const Loop* loop);

private:
    // 辅助函数
    bool isPhiInst(const sysy::Instruction* inst);
};

} // namespace IRpass
