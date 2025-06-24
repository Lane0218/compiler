#include "ir/passes/SCCP.h"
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
        BasicBlock* entry = function->getEntryBlock();
        std::cout << "插入 entry block: " << entry << " name=" << entry->getName() << std::endl;
        executableBlocks.insert(entry);

        
        // 将入口基本块的所有指令加入工作列表
        for (auto& inst : entry->getInstructions()) {
            std::cout << "  加入指令: " << inst.get() << " parent=" << inst->getParent() << " parentname=" << inst->getParent()->getName() <<  std::endl;
            addInstructionToWorkList(inst.get());
        }
    }
    
    // 迭代处理工作列表直到收敛
    while (!instWorkList.empty() || !edgeWorkList.empty()) {
        // 处理指令工作列表
        while (!instWorkList.empty()) {
            Instruction* inst = instWorkList.front();
            instWorkList.pop();
            bool isExe = isExecutable(inst->getParent());
            std::cout << "判断指令: " << inst->getKind() << " parent=" << inst->getParent()->getName()
            << " isExe=" << isExe << std::endl;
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

SCCPValueInfo SCCPAnalysis::instCombine(BinaryInst* inst) {
    // 移植自 ConstantFolding::InstCombine
    // 注意：这里的返回值是 SCCPValueInfo，但我们暂时只利用它返回一个 Value*
    // 一个更高级的实现可能会返回一个带有 TOP/BOTTOM 状态的 Info
    if (!inst) return {};
    
    Value* lhs = inst->getLhs();
    Value* rhs = inst->getRhs();
    Value* result = nullptr;
    
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        if (inst->getKind() == Value::kMul) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getInt() == 1) result = lhs;
                else if (constRhs->getInt() == 0) result = ConstantValue::get(0);
            } else if (auto constLhs = dyncast<ConstantValue>(lhs)) {
                if (constLhs->getInt() == 1) result = rhs;
                else if (constLhs->getInt() == 0) result = ConstantValue::get(0);
            }
        } else if (inst->getKind() == Value::kAdd) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getInt() == 0) result = lhs;
            } else if (auto constLhs = dyncast<ConstantValue>(lhs)) {
                if (constLhs->getInt() == 0) result = rhs;
            }
        } else if (inst->getKind() == Value::kSub) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getInt() == 0) result = lhs;
            }
        } else if (inst->getKind() == Value::kDiv) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getInt() == 1) result = lhs;
            }
        }
    } else if (inst->getType()->isFloat()) {
        if (inst->getKind() == Value::kFAdd) {
             if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getFloat() == 0.0f) result = lhs;
            } else if (auto constLhs = dyncast<ConstantValue>(lhs)) {
                if (constLhs->getFloat() == 0.0f) result = rhs;
            }
        } else if (inst->getKind() == Value::kFSub) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getFloat() == 0.0f) result = lhs;
            }
        } else if (inst->getKind() == Value::kFMul) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getFloat() == 1.0f) result = lhs;
                else if (constRhs->getFloat() == 0.0f) result = ConstantValue::get(0.0f);
            } else if (auto constLhs = dyncast<ConstantValue>(lhs)) {
                if (constLhs->getFloat() == 1.0f) result = rhs;
                else if (constLhs->getFloat() == 0.0f) result = ConstantValue::get(0.0f);
            }
        } else if (inst->getKind() == Value::kFDiv) {
            if (auto constRhs = dyncast<ConstantValue>(rhs)) {
                if (constRhs->getFloat() == 1.0f) result = lhs;
            }
        }
    }

    if (result) {
        // 如果简化成功，返回一个常量Info
        return SCCPValueInfo(result);
    }
    return {}; // 返回 TOP
}

SCCPValueInfo SCCPAnalysis::foldBinaryInst(BinaryInst* inst) {
    SCCPValueInfo newInfo;
    SCCPValueInfo lhsInfo = getValueInfo(inst->getLhs());
    SCCPValueInfo rhsInfo = getValueInfo(inst->getRhs());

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
                default: newInfo.markBottom(); return newInfo;
            }
            newInfo.setConstant(ConstantValue::get(result_val));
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

SCCPValueInfo SCCPAnalysis::foldUnaryInst(UnaryInst* inst) {
    SCCPValueInfo newInfo;
    SCCPValueInfo operandInfo = getValueInfo(inst->getOperand());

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

SCCPValueInfo SCCPAnalysis::foldCmpInst(Instruction* inst) {
    SCCPValueInfo newInfo;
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

SCCPValueInfo SCCPAnalysis::foldCastInst(Instruction* inst) {
    SCCPValueInfo newInfo;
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
    return newInfo;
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
    
    // 使用新的派发逻辑处理普通指令
    SCCPValueInfo newInfo;

    if (auto binary = dynamic_cast<BinaryInst*>(inst)) {
        if (inst->getKind() >= Value::kICmpEQ && inst->getKind() <= Value::kFCmpGE) {
            newInfo = foldCmpInst(binary);
        } else {
            newInfo = instCombine(binary);
            if (newInfo.isTop()) { // instCombine 未简化
                newInfo = foldBinaryInst(binary);
            }
        }
    } else if (auto unary = dynamic_cast<UnaryInst*>(inst)) {
        if (inst->getKind() == Value::kFtoI || inst->getKind() == Value::kIToF) {
            newInfo = foldCastInst(inst);
        } else {
            newInfo = foldUnaryInst(unary);
        }
    } else if (auto load = dynamic_cast<LoadInst*>(inst)) {
        // Load 指令目前保守处理，未来可以结合别名分析
        newInfo.markBottom();
    } else {
        // 其他指令（如 Call, Store, GEP等）保守处理
        newInfo.markBottom();
    }
    
    // 更新值状态
    auto it = valueState.find(inst);
    if (it == valueState.end()) {
        if (!newInfo.isTop()) {
            valueState[inst] = newInfo;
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
            for (auto& use : inst->getUses()) {
                if (auto userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    addInstructionToWorkList(userInst);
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
        std::cout << "[SCCP] 处理条件分支: " << branch->getParent()->getName() << std::endl;
        if(branch->getParent()->getName()=="if.cond.1"){
            std::cout<<1;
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
            BranchToConvert.insert(std::make_pair(condBr,target));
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
    // 优先使用 Value 类自带的判断，处理天生就是常量的值
    if (value->isConstant()) {
        return true;
    }
    
    // 如果不是，再查询 SCCP 的分析结果
    auto it = valueState.find(value);
    if (it != valueState.end()) {
        return it->second.isConstant();
    }
    
    return false;
}

Value* SCCPAnalysis::getConstantValue(Value* value) const {
    // 优先使用 Value 类自带的判断
    if (value->isConstant()) {
        // 对于 GlobalValue，需要获取其初始值，而不是地址
        if (auto gv = dyncast<GlobalValue>(value)) {
            return gv->init();
        }
        // 对于普通 ConstantValue，直接返回值
        return value;
    }
    
    // 如果不是，再查询 SCCP 的分析结果
    auto it = valueState.find(value);
    if (it != valueState.end() && it->second.isConstant()) {
        return it->second.constantValue;
    }
    
    return nullptr;
}

// SCCP Pass 实现
bool SCCP::runonfunction(sysy::Function* function) {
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
    const auto& condBrsToConvert = sccpAnalysis->getBranchToConvert();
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
    /*
    // 把条件跳转变成无条件跳转
    struct CondBrReplaceInfo {
        CondBrInst* condBr;
        BasicBlock* block;      // condBr 的 parent
        BasicBlock* target;     // 跳转目标
        BasicBlock* removeBlock;// 需要断开的后继
    };
    std::vector<CondBrReplaceInfo> Convert;
    for (auto& pair : condBrsToConvert) {
        CondBrInst* condBr = pair.first;
        BasicBlock* target = pair.second;
        BasicBlock* block = condBr->getParent();
        BasicBlock* removeBlock = condBr->getThenBlock() == target ? condBr->getElseBlock() : condBr->getThenBlock();
        Convert.push_back({condBr, block, target, removeBlock});
    }
    for (auto& info : Convert) {
        info.block->removeInstructionSafe(info.condBr);
        IRBuilder builder(info.block);
        builder.createUncondBrInst(info.target, {});
        info.removeBlock->removePredecessor(info.block);
        info.block->removeSuccessor(info.removeBlock);
        // 用工具函数移除 phi incoming
        removePhiIncomingFrom(info.removeBlock, info.block);
    }

    */
    
    // 删除死代码（不可执行的基本块）
    std::vector<BasicBlock*> blocksToDelete;
    for (auto& block : function->getBasicBlocks()) {
        if (executableBlocks.find(block.get()) == executableBlocks.end()) {
            blocksToDelete.push_back(block.get());
        }
    }
    
    for (auto* block : blocksToDelete) {
        if (block && block->getParent()) {
            std::cout << "[SCCP] 删除死代码基本块: " << block->getName() << std::endl;
            removeBasicBlockSafe(block);
            changed = true;
        }
    }
    std::ofstream fout("myfunc_cfg.dot");
    IRpass::printCFG(function, fout);
    fout.close();
    // 然后用 dot -Tpng myfunc_cfg.dot -o myfunc_cfg.png 可视化
    std::cout << "[SCCP] 完成: " << function->getName() 
              << " 替换了 " << toReplace.size() << " 个常量" 
              << " 删除了 " << blocksToDelete.size() << " 个死基本块"
              << (changed ? " (有变化)" : " (无变化)") << std::endl;
    
    return changed;
}


void SCCP::removeBasicBlockSafe(BasicBlock *block) {
    if (!block) return;
    
    std::cout << "[DCE] 删除不可达基本块: " << block->getName() << std::endl;
    
    // 1. 处理前驱块的终结指令
    // 不可达基本块的前驱可能通过条件跳转指向它，但这个分支永远不会执行
    std::vector<BasicBlock*> predecessors = block->getPredecessors(); // 复制一份，避免迭代时修改
    
    for (auto* pred : predecessors) {
        if (!pred) continue;
        
        Instruction* terminator = pred->getTerminator();
        if (!terminator) continue;
        
        if (auto* condBr = dynamic_cast<CondBrInst*>(terminator)) {
            // 条件跳转指令
            BasicBlock* thenBlock = condBr->getThenBlock();
            BasicBlock* elseBlock = condBr->getElseBlock();
            
            if (thenBlock == block && elseBlock == block) {
                // 两个分支都指向不可达块，这种情况很少见
                // 可能是 br i1 undef, label %dead, label %dead
                std::cout << "[DCE] 条件跳转的两个分支都指向不可达块，转换为无条件跳转到第一个后继" << std::endl;
                
                if (!block->getSuccessors().empty()) {
                    pred->removeInstructionSafe(terminator);
                    IRBuilder builder(pred);
                    BasicBlock* target = block->getSuccessors()[0];
                    builder.createUncondBrInst(target,{});
                    
                    // 更新 CFG
                    pred->removeSuccessor(block);
                    pred->addSuccessor(target);
                    target->addPredecessor(pred);
                }
                
            } else if (thenBlock == block) {
                // then 分支指向不可达块，转换为无条件跳转到 else 分支
                std::cout << "[DCE] 条件跳转的 then 分支指向不可达块，转换为无条件跳转到 else 分支" << std::endl;
                
                pred->removeInstructionSafe(terminator);
                IRBuilder builder(pred);
                builder.createUncondBrInst(elseBlock,{});
                
                // 更新 CFG：pred 现在只跳转到 elseBlock
                pred->removeSuccessor(block); // 移除到 block 的连接
                
            } else if (elseBlock == block) {
                // else 分支指向不可达块，转换为无条件跳转到 then 分支
                std::cout << "[DCE] 条件跳转的 else 分支指向不可达块，转换为无条件跳转到 then 分支" << std::endl;
                
                pred->removeInstructionSafe(terminator);
                IRBuilder builder(pred);
                builder.createUncondBrInst(thenBlock,{});
                
                // 更新 CFG：pred 现在只跳转到 thenBlock
                pred->removeSuccessor(block); // 移除到 block 的连接
            }
            
        } else if (auto* br = dynamic_cast<UncondBrInst*>(terminator)) {
            // 无条件跳转指向不可达块
            // 这种情况理论上不应该发生，因为如果有无条件跳转到某个块，那个块就是可达的
            std::cout << "[WARNING] 发现无条件跳转指向不可达块: " 
                      << pred->getName() << " -> " << block->getName() << std::endl;
            
            // 如果不可达块有后继，重定向到第一个后继
            if (!block->getSuccessors().empty()) {
                BasicBlock* target = block->getSuccessors()[0];
                br->setOperand(0, target);
                
                // 更新 CFG
                pred->removeSuccessor(block);
                pred->addSuccessor(target);
                target->addPredecessor(pred);
            }
        }
    }
    
    // 2. 处理后继块中的 phi 节点
    std::vector<BasicBlock*> successors = block->getSuccessors(); // 复制一份
    
    for (auto* succ : successors) {
        if (!succ) continue;
        removePhiIncomingFrom(succ, block);
        // 更新后继块的前驱列表
        succ->removePredecessor(block);
    }
    
    // 3. 清理当前块的前驱后继关系和指令
    block->getSuccessors().clear();
    block->getPredecessors().clear();
    block->getInstructions().clear();
    // 4. 从函数中移除基本块
    block->getParent()->removeBasicBlock(block);
    
    std::cout << "[DCE] 成功删除不可达基本块: " << block->getName() << std::endl;
}


bool SCCP::runOnTarget(sysy::Function* function) {
    bool changed = false;
    bool localChanged;
    do {
        localChanged = runonfunction(function);
        changed = changed || localChanged;
    } while (localChanged);
    //renameSSA(function);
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

// 工具函数：移除块中所有phi节点来自某前驱的incoming
void SCCP::removePhiIncomingFrom(BasicBlock* block, BasicBlock* pred) {
    std::vector<PhiInst*> phisToRemove;
    for (auto& instPtr : block->getInstructions()) {
        if (auto* phi = dynamic_cast<PhiInst*>(instPtr.get())) {
            // 移除来自不可达基本块的 phi 操作数
            phi->removeIncomingValue(pred);
            std::cout << "[SCCP] 从 phi 节点移除不可达分支: " 
                        << block->getName() << " -> " << pred->getName() << std::endl;
            
            // 检查 phi 节点是否还有操作数
            if (phi->getNumIncomings() == 0) {
                std::cout << "[SCCP] phi 节点没有操作数了，标记删除: " 
                            << phi->getName() << std::endl;
                phisToRemove.push_back(phi);
            } else if (phi->getNumIncomings() == 1) {
                // 如果 phi 节点只有一个操作数，可以用该操作数替换整个 phi 节点
                Value* singleValue = phi->getIncomingValue(0);
                std::cout << "[SCCP] phi 节点只有一个操作数，用 " 
                            << singleValue->getName() << " 替换 " 
                            << phi->getName() << std::endl;
                
                // 替换所有使用
                phi->replaceAllUsesWith(singleValue);
                phisToRemove.push_back(phi);
            }
        }
    }
    
    // 删除无用的 phi 节点
    for (auto* phi : phisToRemove) {
        block->removeInstructionSafe(phi);
    }
}

} // namespace IRpass