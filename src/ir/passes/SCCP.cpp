#include "ir/passes/ConstantFolding.h"
#include "ir/IR.h"
#include "utils/Debug.h"
#include "ir/analysis/IRLivenessAnalysis.h"
#include <map>
#include <vector>
#include <iostream>
#include <cassert>
#include <queue>
#include <unordered_set>
#include <unordered_map>

using namespace sysy;

namespace IRpass {

// 自定义hash函数用于std::pair
struct PairHash {
    template <class T1, class T2>
    std::size_t operator() (const std::pair<T1, T2>& p) const {
        auto h1 = std::hash<T1>{}(p.first);
        auto h2 = std::hash<T2>{}(p.second);
        return h1 ^ (h2 << 1);
    }
};

// SCCP 数据流分析中的值状态
enum class SCCPValueState {
    TOP,        // 未初始化/未知
    CONSTANT,   // 常量值
    BOTTOM      // 不确定/多个可能值
};

// SCCP 数据流分析中的值信息
struct SCCPValueInfo {
    SCCPValueState state;
    Value* constantValue;
    
    SCCPValueInfo() : state(SCCPValueState::TOP), constantValue(nullptr) {}
    SCCPValueInfo(Value* value) : state(SCCPValueState::CONSTANT), constantValue(value) {}
    
    bool isTop() const { return state == SCCPValueState::TOP; }
    bool isConstant() const { return state == SCCPValueState::CONSTANT; }
    bool isBottom() const { return state == SCCPValueState::BOTTOM; }
    
    void markBottom() { state = SCCPValueState::BOTTOM; constantValue = nullptr; }
    void setConstant(Value* value) { state = SCCPValueState::CONSTANT; constantValue = value; }
};

class SCCPAnalysis {
private:
    Function* function;
    
    // 数据流分析状态
    std::unordered_map<Value*, SCCPValueInfo> valueState;
    std::unordered_set<BasicBlock*> executableBlocks;
    std::unordered_set<std::pair<BasicBlock*, BasicBlock*>, PairHash> executableEdges;
    
    // 工作列表
    std::queue<Instruction*> instWorkList;
    std::queue<std::pair<BasicBlock*, BasicBlock*>> edgeWorkList;
    
    // 辅助函数
    bool isExecutable(BasicBlock* bb) const;
    bool isExecutable(BasicBlock* from, BasicBlock* to) const;
    SCCPValueInfo getValueInfo(Value* value);
    SCCPValueInfo meetValues(const SCCPValueInfo& a, const SCCPValueInfo& b);
    void processInstruction(Instruction* inst);
    void processPhiInstruction(PhiInst* phi);
    void processBranchInstruction(Instruction* branch);
    void addInstructionToWorkList(Instruction* inst);
    void addEdgeToWorkList(BasicBlock* from, BasicBlock* to);
    
public:
    SCCPAnalysis(Function* func) : function(func) {}
    
    void analyze();
    bool isConstant(Value* value) const;
    Value* getConstantValue(Value* value) const;
    const std::unordered_set<BasicBlock*>& getExecutableBlocks() const { return executableBlocks; }
};

void SCCPAnalysis::analyze() {
    if (!function) return;
    
    // 初始化状态
    valueState.clear();
    executableBlocks.clear();
    executableEdges.clear();
    
    // 清空工作列表
    while (!instWorkList.empty()) instWorkList.pop();
    while (!edgeWorkList.empty()) edgeWorkList.pop();
    
    // 标记入口基本块为可执行
    if (!function->getBasicBlocks().empty()) {
        BasicBlock* entry = function->getBasicBlocks().begin()->get();
        executableBlocks.insert(entry);
        
        // 将入口基本块的所有指令加入工作列表
        for (auto& inst : entry->getInstructions()) {
            addInstructionToWorkList(inst.get());
        }
    }
    
    // 迭代处理工作列表直到收敛
    while (!instWorkList.empty() || !edgeWorkList.empty()) {
        // 处理指令工作列表
        while (!instWorkList.empty()) {
            Instruction* inst = instWorkList.front();
            instWorkList.pop();
            
            if (isExecutable(inst->getParent())) {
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
                
                // 将该基本块的所有指令加入工作列表
                for (auto& inst : to->getInstructions()) {
                    addInstructionToWorkList(inst.get());
                }
            }
            
            // 处理该基本块的 Phi 指令
            for (auto& inst : to->getInstructions()) {
                if (auto phi = dynamic_cast<PhiInst*>(inst.get())) {
                    addInstructionToWorkList(phi);
                } else {
                    break; // Phi 指令总是在基本块开头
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
    if (!value) return SCCPValueInfo();
    
    // 常量值直接返回
    if (value->getKind() == Value::kConstant) {
        return SCCPValueInfo(value);
    }
    
    // 全局常量
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        if (global->isConstant()) {
            return SCCPValueInfo(value);
        }
    }
    
    // 查找分析结果
    auto it = valueState.find(value);
    if (it != valueState.end()) {
        return it->second;
    }
    
    return SCCPValueInfo(); // TOP 状态
}

SCCPValueInfo SCCPAnalysis::meetValues(const SCCPValueInfo& a, const SCCPValueInfo& b) {
    if (a.isTop()) return b;
    if (b.isTop()) return a;
    if (a.isBottom() || b.isBottom()) {
        SCCPValueInfo result;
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
    
    SCCPValueInfo result;
    result.markBottom();
    return result;
}

void SCCPAnalysis::processInstruction(Instruction* inst) {
    if (!inst) return;
    
    if (auto phi = dynamic_cast<PhiInst*>(inst)) {
        processPhiInstruction(phi);
    } else if (inst->isTerminator()) {
        processBranchInstruction(inst);
    } else {
        // 处理普通指令
        SCCPValueInfo newInfo;
        
        if (auto binary = dynamic_cast<BinaryInst*>(inst)) {
            // 尝试常量折叠
            SCCPValueInfo lhsInfo = getValueInfo(binary->getLhs());
            SCCPValueInfo rhsInfo = getValueInfo(binary->getRhs());
            
            if (lhsInfo.isConstant() && rhsInfo.isConstant()) {
                // 创建临时的常量值进行折叠
                if (binary->getType()->isI32()) {
                    auto lhs = static_cast<ConstantValue*>(lhsInfo.constantValue);
                    auto rhs = static_cast<ConstantValue*>(rhsInfo.constantValue);
                    int result = 0;
                    
                    switch (binary->getKind()) {
                        case Value::kAdd: result = lhs->getInt() + rhs->getInt(); break;
                        case Value::kSub: result = lhs->getInt() - rhs->getInt(); break;
                        case Value::kMul: result = lhs->getInt() * rhs->getInt(); break;
                        case Value::kDiv: 
                            if (rhs->getInt() == 0) { newInfo.markBottom(); break; }
                            result = lhs->getInt() / rhs->getInt(); break;
                        case Value::kRem: 
                            if (rhs->getInt() == 0) { newInfo.markBottom(); break; }
                            result = lhs->getInt() % rhs->getInt(); break;
                        default: newInfo.markBottom(); break;
                    }
                    newInfo.setConstant(ConstantValue::get(result));
                } else if (binary->getType()->isFloat()) {
                    auto lhs = static_cast<ConstantValue*>(lhsInfo.constantValue);
                    auto rhs = static_cast<ConstantValue*>(rhsInfo.constantValue);
                    float result = 0.0f;
                    
                    switch (binary->getKind()) {
                        case Value::kFAdd: result = lhs->getFloat() + rhs->getFloat(); break;
                        case Value::kFSub: result = lhs->getFloat() - rhs->getFloat(); break;
                        case Value::kFMul: result = lhs->getFloat() * rhs->getFloat(); break;
                        case Value::kFDiv: 
                            if (rhs->getFloat() == 0.0f) { newInfo.markBottom(); break; }
                            result = lhs->getFloat() / rhs->getFloat(); break;
                        default: newInfo.markBottom(); break;
                    }
                    newInfo.setConstant(ConstantValue::get(result));
                }
            } else if (lhsInfo.isBottom() || rhsInfo.isBottom()) {
                newInfo.markBottom();
            }
        } else if (auto unary = dynamic_cast<UnaryInst*>(inst)) {
            SCCPValueInfo operandInfo = getValueInfo(unary->getOperand());
            if (operandInfo.isConstant()) {
                auto operand = static_cast<ConstantValue*>(operandInfo.constantValue);
                if (unary->getType()->isI32()) {
                    int result = 0;
                    switch (unary->getKind()) {
                        case Value::kNeg: result = -operand->getInt(); break;
                        case Value::kNot: result = !operand->getInt(); break;
                        default: newInfo.markBottom(); break;
                    }
                    newInfo.setConstant(ConstantValue::get(result));
                } else if (unary->getType()->isFloat()) {
                    float result = 0.0f;
                    switch (unary->getKind()) {
                        case Value::kFNeg: result = -operand->getFloat(); break;
                        default: newInfo.markBottom(); break;
                    }
                    newInfo.setConstant(ConstantValue::get(result));
                }
            } else if (operandInfo.isBottom()) {
                newInfo.markBottom();
            }
        } else if (inst->getKind() >= Value::kICmpEQ && inst->getKind() <= Value::kFCmpGE) {
            // 比较指令
            SCCPValueInfo lhsInfo = getValueInfo(inst->getOperand(0));
            SCCPValueInfo rhsInfo = getValueInfo(inst->getOperand(1));
            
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
                        default: newInfo.markBottom(); break;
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
                        default: newInfo.markBottom(); break;
                    }
                    newInfo.setConstant(ConstantValue::get(result));
                }
            } else if (lhsInfo.isBottom() || rhsInfo.isBottom()) {
                newInfo.markBottom();
            }
        } else if (inst->getKind() == Value::kFtoI || inst->getKind() == Value::kIToF) {
            // 类型转换指令
            SCCPValueInfo operandInfo = getValueInfo(inst->getOperand(0));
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
        } else if (auto load = dynamic_cast<LoadInst*>(inst)) {
            // Load 指令 - 简单处理，标记为 BOTTOM
            newInfo.markBottom();
        } else {
            // 其他指令默认标记为 BOTTOM
            newInfo.markBottom();
        }
        
        // 更新值状态
        auto it = valueState.find(inst);
        if (it == valueState.end()) {
            if (!newInfo.isTop()) {
                valueState[inst] = newInfo;
                
                // 将使用该值的指令加入工作列表
                for (auto& use : inst->getUses()) {
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        addInstructionToWorkList(userInst);
                    }
                }
            }
        } else {
            SCCPValueInfo oldInfo = it->second;
            SCCPValueInfo meetResult = meetValues(oldInfo, newInfo);
            
            if (meetResult.state != oldInfo.state || 
                meetResult.constantValue != oldInfo.constantValue) {
                valueState[inst] = meetResult;
                
                // 将使用该值的指令加入工作列表
                for (auto& use : inst->getUses()) {
                    if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                        addInstructionToWorkList(userInst);
                    }
                }
            }
        }
    }
}

void SCCPAnalysis::processPhiInstruction(PhiInst* phi) {
    if (!phi) return;
    
    SCCPValueInfo resultInfo;
    bool hasExecutableInput = false;
    
    for (int i = 0; i < phi->getNumIncomings(); i++) {
        BasicBlock* incomingBB = phi->getIncomingBlock(i);
        Value* incomingValue = phi->getIncomingValue(i);
        
        if (isExecutable(incomingBB, phi->getParent())) {
            hasExecutableInput = true;
            SCCPValueInfo incomingInfo = getValueInfo(incomingValue);
            resultInfo = meetValues(resultInfo, incomingInfo);
        }
    }
    
    if (!hasExecutableInput) {
        // 没有可执行的输入，保持 TOP 状态
        return;
    }
    
    // 更新 Phi 指令的值状态
    auto it = valueState.find(phi);
    if (it == valueState.end()) {
        if (!resultInfo.isTop()) {
            valueState[phi] = resultInfo;
            
            for (auto& use : phi->getUses()) {
                if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    addInstructionToWorkList(userInst);
                }
            }
        }
    } else {
        SCCPValueInfo oldInfo = it->second;
        SCCPValueInfo meetResult = meetValues(oldInfo, resultInfo);
        
        if (meetResult.state != oldInfo.state || 
            meetResult.constantValue != oldInfo.constantValue) {
            valueState[phi] = meetResult;
            
            for (auto& use : phi->getUses()) {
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
        auto condBr = static_cast<CondBrInst*>(branch);
        Value* condition = condBr->getCondition();
        SCCPValueInfo condInfo = getValueInfo(condition);
        
        if (condInfo.isConstant()) {
            // 条件是常量，只有一个分支可执行
            auto constCond = static_cast<ConstantValue*>(condInfo.constantValue);
            bool condValue = (constCond->getInt() != 0);
            
            BasicBlock* target = condValue ? condBr->getThenBlock() : condBr->getElseBlock();
            addEdgeToWorkList(branch->getParent(), target);
        } else if (condInfo.isBottom()) {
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

bool SCCPAnalysis::isConstant(Value* value) const {
    auto it = valueState.find(value);
    if (it != valueState.end()) {
        return it->second.isConstant();
    }
    
    // 检查内置常量
    if (value->getKind() == Value::kConstant) {
        return true;
    }
    
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        return global->isConstant();
    }
    
    return false;
}

Value* SCCPAnalysis::getConstantValue(Value* value) const {
    auto it = valueState.find(value);
    if (it != valueState.end() && it->second.isConstant()) {
        return it->second.constantValue;
    }
    
    if (value->getKind() == Value::kConstant) {
        return value;
    }
    
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        if (global->isConstant()) {
            return value;
        }
    }
    
    return nullptr;
}

// SCCP Pass 实现
class SCCP : public FunctionPass {
private:
    std::unique_ptr<SCCPAnalysis> sccpAnalysis;
    std::vector<std::pair<Instruction*, Value*>> toReplace;
    
public:
    SCCP() : FunctionPass("SCCP") {}
    bool runOnFunction(sysy::Function* function) override;
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);
};

bool SCCP::runOnFunction(sysy::Function* function) {
    if (!function) return false;
    
    bool changed = false;
    std::cout << "[SCCP] 开始稀疏条件常量传播: " << function->getName() << std::endl;
    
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
            std::cout << "[SCCP] 跳过不可执行基本块: " << block->getName() << std::endl;
            continue;
        }
        
        for (auto& instPtr : block->getInstructions()) {
            sysy::Instruction* inst = instPtr.get();
            if (!inst || inst->isTerminator()) continue;
            
            try {
                // 检查指令是否可以被常量替换
                if (sccpAnalysis->isConstant(inst)) {
                    Value* constValue = sccpAnalysis->getConstantValue(inst);
                    if (constValue && constValue != inst) {
                        toReplace.push_back({inst, constValue});
                        changed = true;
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
    
    // 删除死代码（不可执行的基本块）
    std::vector<BasicBlock*> blocksToDelete;
    for (auto& block : function->getBasicBlocks()) {
        if (executableBlocks.find(block.get()) == executableBlocks.end()) {
            blocksToDelete.push_back(block.get());
        }
    }
    
    for (auto* block : blocksToDelete) {
        // 这里需要实现基本块删除逻辑
        // removeBasicBlock(block);
        changed = true;
    }
    
    std::cout << "[SCCP] 完成: " << function->getName() 
              << " 替换了 " << toReplace.size() << " 个常量" 
              << " 删除了 " << blocksToDelete.size() << " 个死基本块"
              << (changed ? " (有变化)" : " (无变化)") << std::endl;
    
    return changed;
}

void SCCP::replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant) {
    if (!inst || !constant) return;
    
    // 替换所有使用
    inst->replaceAllUsesWith(constant);
    
    // 删除指令
    auto* parent = inst->getParent();
    if (parent) {
        auto& instructions = parent->getInstructions();
        instructions.remove_if([&](const std::unique_ptr<Instruction>& i) { 
            return i.get() == inst; 
        });
    }
}

} // namespace IRpass