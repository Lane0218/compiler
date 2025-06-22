#include "ir/passes/ConstantFolding.h"
#include "ir/passes/SCCP.h"
#include "ir/IR.h"
#include "utils/Debug.h"
#include <map>
#include <vector>
#include <iostream>
#include <cassert>
#include <queue>



using namespace sysy;

namespace IRpass {

bool ConstantFolding::isConstantValue(Value* value) {
    if (!value) {
        return false;
    }
    // 如果是常量值
    if (value->getKind() == Value::kConstant) {
        return true;
    }
    // 如果是全局常量
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        return global->isConstant();
    }
    // 检查是否在常量映射中
    if (value->getKind() == Value::kArgument || 
        (value->getKind() >= Value::kFirstInst && value->getKind() <= Value::kLastInst)) {
        return constantMap.find(value) != constantMap.end();
    }
    return false;
}

sysy::Value* ConstantFolding::getConstantValue(sysy::Value* value) {
    if (!value) return nullptr;
    
    // 如果本身就是常量，直接返回
    if (value->getKind() == Value::kConstant) {
        return value;
    }
    
    // 如果是全局常量
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        if (global->isConstant()) {
            return value; // 返回全局常量本身
        }
    }
    
    // 查找映射表
    auto it = constantMap.find(value);
    if (it != constantMap.end()) {
        return it->second;
    }
    
    return nullptr;
}

sysy::Value* ConstantFolding::InstCombine(sysy::BinaryInst* inst) {
    if (!inst) return nullptr;
    
    sysy::Value* lhs = inst->getLhs();
    sysy::Value* rhs = inst->getRhs();
    
    // InstCombine: x * 1 -> x, x + 0 -> x (整数)
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        // x * 1 -> x , x * 0 -> 0
        if (inst->getKind() == sysy::Value::kMul) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getInt() == 1) return lhs;
                else if (constRhs->getInt() == 0) return static_cast<Value*>(ConstantValue::get(0));
            }
            if (lhs && lhs->getKind() == Value::kConstant) {
                auto constLhs = static_cast<ConstantValue*>(lhs);
                if (constLhs->getInt() == 1) return rhs;
                else if (constLhs->getInt() == 0) return static_cast<Value*>(ConstantValue::get(0));
            }
        }
        // x + 0 -> x
        else if (inst->getKind() == sysy::Value::kAdd) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getInt() == 0) return lhs;
            }
            if (lhs && lhs->getKind() == Value::kConstant) {
                auto constLhs = static_cast<ConstantValue*>(lhs);
                if (constLhs->getInt() == 0) return rhs;
            }
        }
        // x - 0 -> x
        // 注意：0 - x 不进行优化，因为减法指令通常比取负指令更通用
        else if (inst->getKind() == sysy::Value::kSub) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getInt() == 0) return lhs;
            }
        }
        // x / 1 -> x
        else if (inst->getKind() == sysy::Value::kDiv) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getInt() == 1) return lhs;
            }
        }
    }
    // 浮点数代数恒等式
    else if (inst->getType()->isFloat()) {
        // x + 0.0 -> x
        if (inst->getKind() == sysy::Value::kFAdd) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getFloat() == 0.0f) return lhs;
            }
            if (lhs && lhs->getKind() == Value::kConstant) {
                auto constLhs = static_cast<ConstantValue*>(lhs);
                if (constLhs->getFloat() == 0.0f) return rhs;
            }
        }
        // x - 0.0 -> x
        // 注意：0.0 - x 不进行优化，保持减法指令
        else if (inst->getKind() == sysy::Value::kFSub) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getFloat() == 0.0f) return lhs;
            }
            // 不优化 0.0 - x -> -x，保持减法指令
        }
        // x * 1.0 -> x, x * 0.0 -> 0.0
        else if (inst->getKind() == sysy::Value::kFMul) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getFloat() == 1.0f) return lhs;
                else if (constRhs->getFloat() == 0.0f) return static_cast<Value*>(ConstantValue::get(0.0f));
            }
            if (lhs && lhs->getKind() == Value::kConstant) {
                auto constLhs = static_cast<ConstantValue*>(lhs);
                if (constLhs->getFloat() == 1.0f) return rhs;
                else if (constLhs->getFloat() == 0.0f) return static_cast<Value*>(ConstantValue::get(0.0f));
            }
        }
        // x / 1.0 -> x
        else if (inst->getKind() == sysy::Value::kFDiv) {
            if (rhs && rhs->getKind() == Value::kConstant) {
                auto constRhs = static_cast<ConstantValue*>(rhs);
                if (constRhs->getFloat() == 1.0f) return lhs;
            }
        }
    }
    return nullptr;
}

sysy::Value* ConstantFolding::foldBinaryInst(sysy::BinaryInst* inst) {
    if (!inst) return nullptr;
    
    sysy::Value* lhs = getConstantValue(inst->getLhs());
    sysy::Value* rhs = getConstantValue(inst->getRhs());
    
    if (!lhs || !rhs) return nullptr;
    
    // 整数运算
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        if (lhs->getKind() != Value::kConstant || rhs->getKind() != Value::kConstant) 
            return nullptr;
            
        auto constLhs = static_cast<ConstantValue*>(lhs);
        auto constRhs = static_cast<ConstantValue*>(rhs);
        
        int lhsVal = constLhs->getInt();
        int rhsVal = constRhs->getInt();
        int result = 0;
        
        switch (inst->getKind()) {
            case sysy::Value::kAdd: result = lhsVal + rhsVal; break;
            case sysy::Value::kSub: result = lhsVal - rhsVal; break;
            case sysy::Value::kMul: result = lhsVal * rhsVal; break;
            case sysy::Value::kDiv: 
                if (rhsVal == 0) return nullptr; 
                result = lhsVal / rhsVal; 
                break;
            case sysy::Value::kRem: 
                if (rhsVal == 0) return nullptr; 
                result = lhsVal % rhsVal; 
                break;
            default: return nullptr;
        }
        return sysy::ConstantValue::get(result);
    }
    // 浮点数运算
    else if (inst->getType()->isFloat()) {
        if (lhs->getKind() != Value::kConstant || rhs->getKind() != Value::kConstant) 
            return nullptr;
            
        auto constLhs = static_cast<ConstantValue*>(lhs);
        auto constRhs = static_cast<ConstantValue*>(rhs);
        
        float lhsVal = constLhs->getFloat();
        float rhsVal = constRhs->getFloat();
        float result = 0.0f;
        
        switch (inst->getKind()) {
            case sysy::Value::kFAdd: result = lhsVal + rhsVal; break;
            case sysy::Value::kFSub: result = lhsVal - rhsVal; break;
            case sysy::Value::kFMul: result = lhsVal * rhsVal; break;
            case sysy::Value::kFDiv: 
                if (rhsVal == 0.0f) return nullptr; 
                result = lhsVal / rhsVal; 
                break;
            default: return nullptr;
        }
        return sysy::ConstantValue::get(result);
    }
    
    return nullptr;
}

sysy::Value* ConstantFolding::foldUnaryInst(sysy::UnaryInst* inst) {
    if (!inst) return nullptr;
    
    sysy::Value* operand = getConstantValue(inst->getOperand());
    if (!operand || operand->getKind() != Value::kConstant) return nullptr;
    
    auto constOperand = static_cast<sysy::ConstantValue*>(operand);
    
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        int val = constOperand->getInt();
        switch (inst->getKind()) {
            case sysy::Value::kNeg: return sysy::ConstantValue::get(-val);
            case sysy::Value::kNot: return sysy::ConstantValue::get(!val);
            default: return nullptr;
        }
    } 
    else if (inst->getType()->isFloat()) {
        float val = constOperand->getFloat();
        switch (inst->getKind()) {
            case sysy::Value::kFNeg: return sysy::ConstantValue::get(-val);
            default: return nullptr;
        }
    }
    
    return nullptr;
}

sysy::Value* ConstantFolding::foldCmpInst(sysy::Instruction* inst) {
    if (!inst) return nullptr;
    
    sysy::Value* lhs = getConstantValue(inst->getOperand(0));
    sysy::Value* rhs = getConstantValue(inst->getOperand(1));
    
    if (!lhs || !rhs || lhs->getKind() != Value::kConstant || rhs->getKind() != Value::kConstant) {
        return nullptr;
    }
    
    auto constLhs = static_cast<sysy::ConstantValue*>(lhs);
    auto constRhs = static_cast<sysy::ConstantValue*>(rhs);
    
    bool result = false;
    
    // 尝试整数比较
    if (constLhs->getType()->isI32() && constRhs->getType()->isI32()) {
        int lhsVal = constLhs->getInt();
        int rhsVal = constRhs->getInt();
        
        switch (inst->getKind()) {
            case sysy::Value::kICmpEQ: result = (lhsVal == rhsVal); break;
            case sysy::Value::kICmpNE: result = (lhsVal != rhsVal); break;
            case sysy::Value::kICmpLT: result = (lhsVal < rhsVal); break;
            case sysy::Value::kICmpLE: result = (lhsVal <= rhsVal); break;
            case sysy::Value::kICmpGT: result = (lhsVal > rhsVal); break;
            case sysy::Value::kICmpGE: result = (lhsVal >= rhsVal); break;
            default: return nullptr;
        }
    }
    // 浮点数比较
    else if (constLhs->getType()->isFloat() && constRhs->getType()->isFloat()) {
        float lhsVal = constLhs->getFloat();
        float rhsVal = constRhs->getFloat();
        
        switch (inst->getKind()) {
            case sysy::Value::kFCmpEQ: result = (lhsVal == rhsVal); break;
            case sysy::Value::kFCmpNE: result = (lhsVal != rhsVal); break;
            case sysy::Value::kFCmpLT: result = (lhsVal < rhsVal); break;
            case sysy::Value::kFCmpLE: result = (lhsVal <= rhsVal); break;
            case sysy::Value::kFCmpGT: result = (lhsVal > rhsVal); break;
            case sysy::Value::kFCmpGE: result = (lhsVal >= rhsVal); break;
            default: return nullptr;
        }
    }
    else {
        return nullptr;
    }
    
    return sysy::ConstantValue::get(result);
}

sysy::Value* ConstantFolding::foldCastInst(sysy::Instruction* inst) {
    if (!inst) return nullptr;
    
    sysy::Value* operand = getConstantValue(inst->getOperand(0));
    if (!operand || operand->getKind() != Value::kConstant) return nullptr;
    
    auto constOperand = static_cast<sysy::ConstantValue*>(operand);
    
    if (inst->getKind() == sysy::Value::kFtoI && constOperand->getType()->isFloat()) {
        return sysy::ConstantValue::get(static_cast<int>(constOperand->getFloat()));
    }
    else if (inst->getKind() == sysy::Value::kIToF && constOperand->getType()->isI32()) {
        return sysy::ConstantValue::get(static_cast<float>(constOperand->getInt()));
    }
    
    return nullptr;
}

sysy::Value* ConstantFolding::foldPhiInst(sysy::PhiInst* phi) {
    if (!phi) return nullptr;
    
    // 检查所有输入值是否都是相同的常量
    sysy::Value* commonValue = nullptr;
    
    for (int i = 0; i < phi->getNumIncomings(); i++) {
        sysy::Value* incoming = phi->getIncomingValue(i);
        sysy::Value* constValue = getConstantValue(incoming);
        
        if (!constValue) {
            return nullptr; // 有非常量输入
        }
        
        if (!commonValue) {
            commonValue = constValue;
        } else if (commonValue != constValue) {
            // 比较常量值是否相等
            if (commonValue->getKind() == Value::kConstant && constValue->getKind() == Value::kConstant) {
                auto c1 = static_cast<ConstantValue*>(commonValue);
                auto c2 = static_cast<ConstantValue*>(constValue);
                if (c1->getType()->isI32() && c2->getType()->isI32()) {
                    if (c1->getInt() != c2->getInt()) return nullptr;
                } else if (c1->getType()->isFloat() && c2->getType()->isFloat()) {
                    if (c1->getFloat() != c2->getFloat()) return nullptr;
                } else {
                    return nullptr;
                }
            } else {
                return nullptr;
            }
        }
    }
    
    return commonValue;
}

bool ConstantFolding::processStore(sysy::StoreInst* store) {
    if (!store) return false;
    
    sysy::Value* value = store->getValue();
    sysy::Value* ptr = store->getPointer();
    
    // 禁止对全局变量进行常量传播
    if (ptr->getKind() == Value::kGlobal) {
        return false;
    }
    
    // 获取存储的常量值
    sysy::Value* constValue = getConstantValue(value);
    if (constValue) {
        // 记录对该地址的常量存储
        constantMap[ptr] = constValue;
        return true;
    }
    
    return false;
}

bool ConstantFolding::processLoad(sysy::LoadInst* load) {
    if (!load) return false;
    
    sysy::Value* ptr = load->getPointer();
    
    // 禁止对全局变量进行常量传播
    if (ptr->getKind() == Value::kGlobal) {
        return false;
    }
    
    // 检查是否有对该地址的常量存储
    auto it = constantMap.find(ptr);
    if (it != constantMap.end()) {
        // 将load指令映射到常量值
        constantMap[load] = it->second;
        toReplace.push_back({load, it->second});
        return true;
    }
    
    return false;
}

bool ConstantFolding::processInstruction(sysy::Instruction* inst) {
    if (!inst) return false;
    
    sysy::Value* foldedValue = nullptr;
    
    // 根据指令类型进行折叠
    if (auto binary = dynamic_cast<sysy::BinaryInst*>(inst)) {
        // 先尝试InstCombine代数简化
        foldedValue = InstCombine(binary);
        // 如果InstCombine没有简化，再尝试常量折叠
        if (!foldedValue) {
            foldedValue = foldBinaryInst(binary);
        }
    }
    else if (auto unary = dynamic_cast<sysy::UnaryInst*>(inst)) {
        foldedValue = foldUnaryInst(unary);
    }
    else if (auto phi = dynamic_cast<sysy::PhiInst*>(inst)) {
        foldedValue = foldPhiInst(phi);
    }
    else if (inst->getKind() >= sysy::Value::kICmpEQ && inst->getKind() <= sysy::Value::kFCmpGE) {
        foldedValue = foldCmpInst(inst);
    }
    else if (inst->getKind() == sysy::Value::kFtoI || inst->getKind() == sysy::Value::kIToF) {
        foldedValue = foldCastInst(inst);
    }
    else if (auto store = dynamic_cast<sysy::StoreInst*>(inst)) {
        return processStore(store);
    }
    else if (auto load = dynamic_cast<sysy::LoadInst*>(inst)) {
        return processLoad(load);
    }
    
    if (foldedValue) {
        // 记录常量映射
        constantMap[inst] = foldedValue;
        // 添加到替换列表
        toReplace.push_back({inst, foldedValue});
        return true;
    }
    
    return false;
}

void ConstantFolding::replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant) {
    if (!inst || !constant) return;
    
    // 替换所有使用
    inst->replaceAllUsesWith(constant);
    
    // 使用IRUtils中的removeInstruction函数删除指令
    IRpass::removeInstruction(inst);
}

bool ConstantFolding::runOnFunction(sysy::Function* function) {
    if (!function) return false;
    
    bool changed = false;
    std::cout << "[ConstantFolding] 开始集成法优化: " << function->getName() << std::endl;
    
    // 清理状态
    constantMap.clear();
    toReplace.clear();
    
    // 多轮迭代直到收敛
    bool localChanged;
    int iteration = 0;
    do {
        localChanged = false;
        iteration++;
        
        // 遍历所有基本块和指令
        for (auto& block : function->getBasicBlocks()) {
            if (!block) continue;
            
            for (auto& instPtr : block->getInstructions()) {
                sysy::Instruction* inst = instPtr.get();
                if (!inst || inst->isTerminator()) continue;
                          
                try {
                    bool instChanged = processInstruction(inst);
                    if (instChanged) {
                        localChanged = true;
                        changed = true;
                    }
                } catch (...) {
                    // 忽略处理异常，继续下一个指令
                    continue;
                }
            }
        }
        
        // 执行延迟的替换操作
        for (auto& pair : toReplace) {
            try {
                replaceInstructionWithConstant(pair.first, pair.second);
            } catch (...) {
                // 忽略替换异常，继续下一个
                continue;
            }
        }
        toReplace.clear();
        
        std::cout << "[ConstantFolding] 第 " << iteration << " 轮迭代完成" 
                  << (localChanged ? " (有变化)" : " (无变化)") << std::endl;
                  
    } while (localChanged && iteration < 10); // 最多10轮迭代防止无限循环
    
    std::cout << "[ConstantFolding] 完成: " << function->getName() 
              << " 共 " << iteration << " 轮迭代" 
              << (changed ? " (有变化)" : " (无变化)") << std::endl;
    
    return changed;
}

} // namespace IRpass