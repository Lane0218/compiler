#include "passes/ConstantPropagation.h"
#include "IRBuilder.h"
#include "Debug.h"

using namespace sysy;

namespace IRpass {

ConstantPropagationValueInfo ConstantPropagationAnalysis::getValueInfo(Value* value) {
    if (!value) return ConstantPropagationValueInfo();
    
    // 常量值直接返回
    if (value->getKind() == Value::kConstant) {
        return ConstantPropagationValueInfo(value);
    }
    
    // 全局常量
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        if (global->isConstant()) {
            return ConstantPropagationValueInfo(value);
        }
    }
    
    // 查找分析结果
    auto it = valueState.find(value);
    if (it != valueState.end()) {
        return it->second;
    }
    
    return ConstantPropagationValueInfo(); // TOP 状态
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::meetValues(const ConstantPropagationValueInfo& a, const ConstantPropagationValueInfo& b) {
    if (a.isTop()) return b;
    if (b.isTop()) return a;
    if (a.isBottom() || b.isBottom()) {
        ConstantPropagationValueInfo result;
        result.markBottom();
        return result;
    }
    
    // 两个都是常量，检查是否相等
    if (a.isConstant() && b.isConstant()) {
        if (a.constantValue == b.constantValue) {
            return a;
        }
        
        // 比较常量值
        if (a.constantValue->getKind() == Value::kConstant && 
            b.constantValue->getKind() == Value::kConstant) {
            auto c1 = static_cast<ConstantValue*>(a.constantValue);
            auto c2 = static_cast<ConstantValue*>(b.constantValue);
            
            if (c1->getType()->isI32() && c2->getType()->isI32()) {
                if (c1->getInt() == c2->getInt()) return a;
            } else if (c1->getType()->isFloat() && c2->getType()->isFloat()) {
                if (c1->getFloat() == c2->getFloat()) return a;
            }
        }
    }
    
    ConstantPropagationValueInfo result;
    result.markBottom();
    return result;
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::foldBinaryInst(BinaryInst* inst) {
    ConstantPropagationValueInfo newInfo;
    ConstantPropagationValueInfo lhsInfo = getValueInfo(inst->getLhs());
    ConstantPropagationValueInfo rhsInfo = getValueInfo(inst->getRhs());

    // 首先尝试算术表达式简化（不需要两个操作数都是常量）
    Value* simplifiedResult = simplifyArithmeticExpression(inst);
    if (simplifiedResult && simplifiedResult != inst) {
        if (simplifiedResult->isConstant()) {
            newInfo.setConstant(simplifiedResult);
        } else {
            // 如果简化结果不是常量，我们需要递归分析
            newInfo.markBottom(); // 保守处理，标记为非常量
        }
        return newInfo;
    }

    // 如果算术简化没有结果，继续进行常量折叠
    if (lhsInfo.isConstant() && rhsInfo.isConstant()) {
        auto lhs = static_cast<ConstantValue*>(lhsInfo.constantValue);
        auto rhs = static_cast<ConstantValue*>(rhsInfo.constantValue);

        if (inst->getType()->isI32()) {
            int result_val = 0;
            switch (inst->getKind()) {
                case Value::kAdd: result_val = lhs->getInt() + rhs->getInt(); break;
                case Value::kSub: result_val = lhs->getInt() - rhs->getInt(); break;
                case Value::kMul: result_val = lhs->getInt() * rhs->getInt(); break;
                case Value::kDiv:
                    if (rhs->getInt() == 0) { newInfo.markBottom(); return newInfo; }
                    result_val = lhs->getInt() / rhs->getInt(); break;
                case Value::kRem:
                    if (rhs->getInt() == 0) { newInfo.markBottom(); return newInfo; }
                    result_val = lhs->getInt() % rhs->getInt(); break;
                case Value::kShl:
                    result_val = lhs->getInt() << rhs->getInt(); break;
                case Value::kLShr:
                    result_val = (unsigned int)lhs->getInt() >> rhs->getInt(); break;
                case Value::kAShr:
                    result_val = lhs->getInt() >> rhs->getInt(); break;
                default: newInfo.markBottom(); return newInfo;
            }
            Value* result = ConstantValue::get(result_val);
            newInfo.setConstant(result);
        } else if (inst->getType()->isFloat()) {
            float result_val = 0.0f;
            switch (inst->getKind()) {
                case Value::kFAdd: result_val = lhs->getFloat() + rhs->getFloat(); break;
                case Value::kFSub: result_val = lhs->getFloat() - rhs->getFloat(); break;
                case Value::kFMul: result_val = lhs->getFloat() * rhs->getFloat(); break;
                case Value::kFDiv:
                    if (std::fabs(rhs->getFloat()) < 1e-8f) { newInfo.markBottom(); return newInfo; }
                    result_val = lhs->getFloat() / rhs->getFloat(); break;
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result_val));
        }
    } else if (lhsInfo.isBottom() || rhsInfo.isBottom()) {
        newInfo.markBottom();
    }
    return newInfo;
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::foldUnaryInst(UnaryInst* inst) {
    ConstantPropagationValueInfo newInfo;
    ConstantPropagationValueInfo operandInfo = getValueInfo(inst->getOperand());

    if (operandInfo.isConstant()) {
        auto operand = static_cast<ConstantValue*>(operandInfo.constantValue);
        if (inst->getType()->isI32() || inst->getType()->isI1()) {
            int result_val = 0;
            switch (inst->getKind()) {
                case Value::kNeg: result_val = -operand->getInt(); break;
                case Value::kNot: result_val = !operand->getInt(); break;
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result_val));
        } else if (inst->getType()->isFloat()) {
            float result_val = 0.0f;
            switch (inst->getKind()) {
                case Value::kFNeg: result_val = -operand->getFloat(); break;
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result_val));
        }
    } else if (operandInfo.isBottom()) {
        newInfo.markBottom();
    }
    return newInfo;
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::foldCmpInst(Instruction* inst) {
    ConstantPropagationValueInfo newInfo;
    ConstantPropagationValueInfo lhsInfo = getValueInfo(inst->getOperand(0));
    ConstantPropagationValueInfo rhsInfo = getValueInfo(inst->getOperand(1));

    if (lhsInfo.isConstant() && rhsInfo.isConstant()) {
        auto lhs = static_cast<ConstantValue*>(lhsInfo.constantValue);
        auto rhs = static_cast<ConstantValue*>(rhsInfo.constantValue);
        bool result = false;
        if (lhs->getType()->isI32() && rhs->getType()->isI32()) {
            switch (inst->getKind()) {
                case Value::kICmpEQ: result = (lhs->getInt() == rhs->getInt()); break;
                case Value::kICmpNE: result = (lhs->getInt() != rhs->getInt()); break;
                case Value::kICmpLT: result = (lhs->getInt() < rhs->getInt()); break;
                case Value::kICmpLE: result = (lhs->getInt() <= rhs->getInt()); break;
                case Value::kICmpGT: result = (lhs->getInt() > rhs->getInt()); break;
                case Value::kICmpGE: result = (lhs->getInt() >= rhs->getInt()); break;
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result));
        } else if (lhs->getType()->isFloat() && rhs->getType()->isFloat()) {
            switch (inst->getKind()) {
                case Value::kFCmpEQ: result = (lhs->getFloat() == rhs->getFloat()); break;
                case Value::kFCmpNE: result = (lhs->getFloat() != rhs->getFloat()); break;
                case Value::kFCmpLT: result = (lhs->getFloat() < rhs->getFloat()); break;
                case Value::kFCmpLE: result = (lhs->getFloat() <= rhs->getFloat()); break;
                case Value::kFCmpGT: result = (lhs->getFloat() > rhs->getFloat()); break;
                case Value::kFCmpGE: result = (lhs->getFloat() >= rhs->getFloat()); break;
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result));
        }
    } else if (lhsInfo.isBottom() || rhsInfo.isBottom()) {
        newInfo.markBottom();
    }
    return newInfo;
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::foldCastInst(Instruction* inst) {
    ConstantPropagationValueInfo newInfo;
    ConstantPropagationValueInfo operandInfo = getValueInfo(inst->getOperand(0));
    if (operandInfo.isConstant()) {
        auto operand = static_cast<ConstantValue*>(operandInfo.constantValue);
        if (inst->getKind() == Value::kFtoI && operand->getType()->isFloat()) {
            newInfo.setConstant(ConstantValue::get(static_cast<int>(operand->getFloat())));
        } else if (inst->getKind() == Value::kIToF && operand->getType()->isI32()) {
            newInfo.setConstant(ConstantValue::get(static_cast<float>(operand->getInt())));
        }
    } else if (operandInfo.isBottom()) {
        newInfo.markBottom();
    }
    return newInfo;
}

ConstantPropagationValueInfo ConstantPropagationAnalysis::foldLoadInst(LoadInst* inst) {
    ConstantPropagationValueInfo newInfo;

    // 获取加载的指针
    Value* ptr = inst->getPointer();
    if (!ptr) {
        newInfo.markBottom();
        return newInfo;
    }

    // 检查是否是从全局常量数组加载
    if (auto gep = dynamic_cast<GetElementPtrInst*>(ptr)) {
        // GEP指令：检查基址是否是全局常量数组
        Value* base = gep->getArrPointer();
        if (auto globalVar = dynamic_cast<GlobalValue*>(base)) {
            if (globalVar->isConstant() && globalVar->init()) {
                // 尝试计算常量索引
                if (gep->getNumIndices() == 2) {
                    Value* index1 = gep->getIndex(0);  // 通常是0
                    Value* index2 = gep->getIndex(1);  // 数组索引

                    // 检查索引是否都是常量
                    if (auto idx1 = dynamic_cast<ConstantValue*>(index1)) {
                        if (auto idx2 = dynamic_cast<ConstantValue*>(index2)) {
                            if (idx1->getType()->isI32() && idx2->getType()->isI32() &&
                                idx1->getInt() == 0) {

                                // 获取数组初始值
                                if (auto arrayInit = dynamic_cast<ConstantArrayValue*>(globalVar->init())) {
                                    int arrayIndex = idx2->getInt();
                                    if (arrayIndex >= 0 && arrayIndex < static_cast<int>(arrayInit->getElements().size())) {
                                        // 从常量数组中获取元素
                                        Value* element = arrayInit->getElements()[arrayIndex];
                                        if (element && element->isConstant()) {
                                            newInfo.setConstant(element);
                                            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                                                "[ConstantPropagation] 常量数组访问: " + globalVar->getName() +
                                                "[" + std::to_string(arrayIndex) + "] -> " + element->getName());
                                            return newInfo;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    // 检查是否直接从全局常量加载
    else if (auto globalVar = dynamic_cast<GlobalValue*>(ptr)) {
        if (globalVar->isConstant() && globalVar->init()) {
            Value* initValue = globalVar->init();
            if (initValue && initValue->isConstant()) {
                newInfo.setConstant(initValue);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ConstantPropagation] 全局常量加载: " + globalVar->getName() + " -> " + initValue->getName());
                return newInfo;
            }
        }
    }

    // 其他情况保守处理
    newInfo.markBottom();
    return newInfo;
}

bool ConstantPropagationAnalysis::isConstant(Value* value) const {
    // 优先使用 Value 类自带的判断，处理天生就是常量的值
    if (value->isConstant()) {
        return true;
    }
    
    // 如果不是，再查询常量传播的分析结果
    auto it = valueState.find(value);
    if (it != valueState.end()) {
        return it->second.isConstant();
    }
    
    return false;
}

Value* ConstantPropagationAnalysis::getConstantValue(Value* value) const {
    // 优先使用 Value 类自带的判断
    if (value->isConstant()) {
        // 对于 GlobalValue，需要获取其初始值，而不是地址
        if (auto gv = dyncast<GlobalValue>(value)) {
            return gv->init();
        }
        // 对于普通 ConstantValue，直接返回值
        return value;
    }
    
    // 如果不是，再查询常量传播的分析结果
    auto it = valueState.find(value);
    if (it != valueState.end() && it->second.isConstant()) {
        return it->second.constantValue;
    }
    
    return nullptr;
}

void ConstantPropagationAnalysis::setValueState(Value* value, const ConstantPropagationValueInfo& info) {
    valueState[value] = info;
}

void ConstantPropagationAnalysis::clearState() {
    valueState.clear();
}

void ConstantPropagationAnalysis::cleanupDeletedInstructions(const std::vector<Instruction*>& deletedInstructions) {
    if (deletedInstructions.empty()) return;

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ConstantPropagation] 清理已删除指令的状态");

    // 创建已删除指令的集合，用于快速查找
    std::unordered_set<Instruction*> deletedInstSet(deletedInstructions.begin(), deletedInstructions.end());

    // 收集需要删除的值
    std::vector<Value*> toRemove;

    for (auto& pair : valueState) {
        Value* value = pair.first;
        if (!value) continue;

        // 检查值是否在已删除的指令列表中
        if (deletedInstSet.find(static_cast<Instruction*>(value)) != deletedInstSet.end()) {
            toRemove.push_back(value);
        }
    }

    // 删除已收集的值状态
    for (auto* value : toRemove) {
        valueState.erase(value);
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ConstantPropagation] 清理了 " + std::to_string(toRemove.size()) + " 个已删除指令的状态");
}

// ConstantPropagation Pass 实现
bool ConstantPropagation::runOnTarget(sysy::Function* function) {
    if (!function) return false;

    bool changed = false;
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ConstantPropagation] 开始常量传播: " + function->getName());

    // 创建分析实例
    analysis = std::make_unique<ConstantPropagationAnalysis>(function);

    // 清理状态
    toReplace.clear();

    // 遍历所有基本块和指令，进行常量传播分析
    for (auto& block : function->getBasicBlocks()) {
        if (!block) continue;

        for (auto& instPtr : block->getInstructions()) {
            sysy::Instruction* inst = instPtr.get();
            if (!inst || inst->isTerminator()) continue;

            try {
                ConstantPropagationValueInfo newInfo;

                // 根据指令类型进行常量折叠
                if (auto binary = dynamic_cast<BinaryInst*>(inst)) {
                    if (inst->getKind() >= Value::kICmpEQ && inst->getKind() <= Value::kFCmpGE) {
                        newInfo = analysis->foldCmpInst(binary);
                    } else {
                        newInfo = analysis->foldBinaryInst(binary);
                    }
                } else if (auto unary = dynamic_cast<UnaryInst*>(inst)) {
                    if (inst->getKind() == Value::kFtoI || inst->getKind() == Value::kIToF) {
                        newInfo = analysis->foldCastInst(inst);
                    } else {
                        newInfo = analysis->foldUnaryInst(unary);
                    }
                } else if (auto load = dynamic_cast<LoadInst*>(inst)) {
                    // 尝试处理从全局常量数组的加载
                    newInfo = analysis->foldLoadInst(load);
                } else {
                    // 其他指令保守处理
                    newInfo.markBottom();
                }

                // 如果得到常量结果，记录替换
                if (newInfo.isConstant() && newInfo.constantValue && newInfo.constantValue != inst) {
                    toReplace.push_back({inst, newInfo.constantValue});
                    analysis->setValueState(inst, newInfo);

                    std::string op1 = getNameOrPtr(inst->getOperand(0));
                    std::string op2 = inst->getNumOperands() > 1 ? getNameOrPtr(inst->getOperand(1)) : "";
                    std::string constname = getNameOrPtr(newInfo.constantValue);
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, inst->getOpcodeName() + " " + op1 + " " + op2 + " is replace to " + constname);
                    changed = true;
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

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT, "[ConstantPropagation] 完成: " + function->getName() +
                    " 替换了 " + std::to_string(toReplace.size()) + " 个常量" +
                    (changed ? " (有变化)" : " (无变化)"));

    return changed;
}

void ConstantPropagation::replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant) {
    if (!inst || !constant) return;

    // 替换所有使用
    inst->replaceAllUsesWith(constant);

    // 安全删除指令
    auto* parent = inst->getParent();
    if (parent) {
        parent->removeInstructionSafe(inst);
    }
}

std::string ConstantPropagation::getNameOrPtr(sysy::Value* v) {
    if (!v) return "null";
    std::string name = v->getName();
    if (!name.empty()) return name;
    // 指针地址转为字符串，取后5位
    std::ostringstream oss;
    oss << v;
    std::string addr = oss.str();
    if (addr.size() > 5) {
        return addr.substr(addr.size() - 5);
    } else {
        return addr;
    }
}

// 检查一个数是否是2的幂
static bool isPowerOfTwo(int value) {
    return value > 0 && (value & (value - 1)) == 0;
}

// 计算2的幂的指数（log2）
static int log2OfPowerOfTwo(int value) {
    if (!isPowerOfTwo(value)) return -1;
    int log = 0;
    while (value > 1) {
        value >>= 1;
        log++;
    }
    return log;
}

Value* ConstantPropagationAnalysis::simplifyArithmeticExpression(BinaryInst* inst) {
    if (!inst || !inst->getType()->isI32()) {
        return nullptr; // 只处理32位整数运算
    }

    Value* lhs = inst->getLhs();
    Value* rhs = inst->getRhs();

    // 获取右操作数的常量值（如果是常量）
    auto* rhsConst = dynamic_cast<ConstantValue*>(rhs);
    auto* lhsConst = dynamic_cast<ConstantValue*>(lhs);

    switch (inst->getKind()) {
        case Value::kAdd:
            // add(x, 0) = x
            if (rhsConst && rhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] add(x, 0) -> x");
                return lhs;
            }
            if (lhsConst && lhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] add(0, x) -> x");
                return rhs;
            }
            break;

        case Value::kSub:
            // sub(x, 0) = x
            if (rhsConst && rhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] sub(x, 0) -> x");
                return lhs;
            }
            // sub(x, x) = 0 (如果x是同一个值)
            if (lhs == rhs) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] sub(x, x) -> 0");
                return ConstantValue::get(0);
            }
            break;

        case Value::kMul:
            // mul(x, 0) = 0
            if (rhsConst && rhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] mul(x, 0) -> 0");
                return ConstantValue::get(0);
            }
            if (lhsConst && lhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] mul(0, x) -> 0");
                return ConstantValue::get(0);
            }
            // mul(x, 1) = x
            if (rhsConst && rhsConst->getInt() == 1) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] mul(x, 1) -> x");
                return lhs;
            }
            if (lhsConst && lhsConst->getInt() == 1) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] mul(1, x) -> x");
                return rhs;
            }
            break;

        case Value::kDiv:
            // div(0, x) = 0 (x != 0)
            if (lhsConst && lhsConst->getInt() == 0) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] div(0, x) -> 0");
                return ConstantValue::get(0);
            }
            // div(x, 1) = x
            if (rhsConst && rhsConst->getInt() == 1) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] div(x, 1) -> x");
                return lhs;
            }
            // div(x, x) = 1 (如果x是同一个值且x != 0)
            if (lhs == rhs) {
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] div(x, x) -> 1");
                return ConstantValue::get(1);
            }
            // div(x, 2^k) -> x >> k (右移优化) - 这是关键优化！
            if (rhsConst && isPowerOfTwo(rhsConst->getInt())) {
                int shiftAmount = log2OfPowerOfTwo(rhsConst->getInt());
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] div(x, " + std::to_string(rhsConst->getInt()) +
                    ") -> x >> " + std::to_string(shiftAmount) + " (除法转右移)");

                // 暂时禁用优化，避免崩溃
                // TODO: 修复IRBuilder的使用
                return nullptr;
            }
            break;

        case Value::kRem:
            // rem(x, 2^k) -> x & (2^k - 1) (按位与优化)
            if (rhsConst && isPowerOfTwo(rhsConst->getInt())) {
                int mask = rhsConst->getInt() - 1;
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_OPT,
                    "[ArithmeticSimplify] rem(x, " + std::to_string(rhsConst->getInt()) +
                    ") -> x & " + std::to_string(mask) + " (取模转按位与)");

                // 我们需要按位与指令，但IR中可能没有，先返回nullptr
                // TODO: 添加按位与指令支持
                return nullptr;
            }
            break;

        default:
            break;
    }

    return nullptr; // 没有找到可以简化的模式
}

} // namespace IRpass
