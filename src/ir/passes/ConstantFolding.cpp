#include "ir/passes/ConstantFolding.h"
#include "ir/IR.h"
#include "utils/Debug.h"
#include <map>
#include <vector>
#include <iostream>
#include <cassert>

using namespace sysy;

namespace IRpass {

bool ConstantPropagation::isConstantValue(Value* value) {
    if (!value) {
        std::cout << "    警告：isConstantValue 收到空值指针" << std::endl;
        return false;
    }

    std::cout << "    检查值是否为常量: ";
    //value->print(std::cout);
    std::cout << std::endl;

    // 如果是常量值
    if (value->getKind() == Value::kConstant) {
        std::cout << "    是常量值" << std::endl;
        return true;
    }

    // 如果是全局常量
    if (value->getKind() == Value::kGlobal) {
        auto global = static_cast<GlobalValue*>(value);
        bool isConst = global->isConstant();
        std::cout << "    是全局值，是否常量: " << (isConst ? "是" : "否") << std::endl;
        return isConst;
    }

    // 检查是否是未初始化的变量
    if (value->getKind() == Value::kArgument || 
        (value->getKind() >= Value::kFirstInst && value->getKind() <= Value::kLastInst)) {
        std::cout << "    是变量或指令" << std::endl;
        // 检查是否在常量映射中
        bool inMap = constantMap.find(value) != constantMap.end();
        std::cout << "    在常量映射中: " << (inMap ? "是" : "否") << std::endl;
        if (inMap) {
            std::cout << "    映射的常量值: ";
            try {
                auto constVal = constantMap[value];
                if (constVal && constVal->getKind() == Value::kConstant) {
                    if (constVal->getType()->isI32()) {
                        std::cout << "整数常量: " << static_cast<ConstantValue*>(constVal)->getInt();
                    } else if (constVal->getType()->isFloat()) {
                        std::cout << "浮点常量: " << static_cast<ConstantValue*>(constVal)->getFloat();
                    }
                }
            } catch (...) {
                std::cout << "无法打印常量值";
            }
            std::cout << std::endl;
        }
        return inMap;
    }

    return false;
}

sysy::Value* ConstantPropagation::foldBinaryInst(sysy::BinaryInst* inst) {
    if (!inst) {
        std::cout << "    警告：foldBinaryInst 收到空指令指针" << std::endl;
        return nullptr;
    }

    sysy::Value* lhs = inst->getLhs();
    sysy::Value* rhs = inst->getRhs();

    if (!lhs || !rhs) {
        std::cout << "    警告：二元指令的操作数为空" << std::endl;
        return nullptr;
    }

    std::cout << "    检查二元指令操作数:" << std::endl;
    std::cout << "      左操作数: ";
    if (lhs) {
        try {
            if (lhs->getType()) {
                lhs->getType()->print(std::cout);
                std::cout << " ";
            }
            // 打印操作数的类型信息
            std::cout << "类型: ";
            switch (lhs->getKind()) {
                case sysy::Value::kConstant: std::cout << "常量"; break;
                case sysy::Value::kArgument: std::cout << "参数"; break;
                case sysy::Value::kAdd: std::cout << "加法"; break;
                case sysy::Value::kSub: std::cout << "减法"; break;
                case sysy::Value::kMul: std::cout << "乘法"; break;
                case sysy::Value::kDiv: std::cout << "除法"; break;
                case sysy::Value::kRem: std::cout << "取余"; break;
                default: std::cout << "其他类型(" << lhs->getKind() << ")";
            }
            std::cout << " ";
            // 如果是常量值，打印其值
            if (lhs->getKind() == sysy::Value::kConstant) {
                auto constVal = static_cast<sysy::ConstantValue*>(lhs);
                if (lhs->getType()->isI32()) {
                    std::cout << "值: " << constVal->getInt();
                } else if (lhs->getType()->isFloat()) {
                    std::cout << "值: " << constVal->getFloat();
                }
            }
            // 安全访问名称
            std::string name = lhs->hasName() ? lhs->getName() : "unnamed";
            std::cout << " 名称: " << name;
        } catch (...) {
            std::cout << "error-printing-lhs";
        }
    } else {
        std::cout << "null";
    }
    std::cout << std::endl;

    std::cout << "      右操作数: ";
    if (rhs) {
        try {
            if (rhs->getType()) {
                rhs->getType()->print(std::cout);
                std::cout << " ";
            }
            // 打印操作数的类型信息
            std::cout << "类型: ";
            switch (rhs->getKind()) {
                case sysy::Value::kConstant: std::cout << "常量"; break;
                case sysy::Value::kArgument: std::cout << "参数"; break;
                case sysy::Value::kAdd: std::cout << "加法"; break;
                case sysy::Value::kSub: std::cout << "减法"; break;
                case sysy::Value::kMul: std::cout << "乘法"; break;
                case sysy::Value::kDiv: std::cout << "除法"; break;
                case sysy::Value::kRem: std::cout << "取余"; break;
                default: std::cout << "其他类型(" << rhs->getKind() << ")";
            }
            std::cout << " ";
            // 如果是常量值，打印其值
            if (rhs->getKind() == sysy::Value::kConstant) {
                auto constVal = static_cast<sysy::ConstantValue*>(rhs);
                if (rhs->getType()->isI32()) {
                    std::cout << "值: " << constVal->getInt();
                } else if (rhs->getType()->isFloat()) {
                    std::cout << "值: " << constVal->getFloat();
                }
            }
            // 安全访问名称
            std::string name = rhs->hasName() ? rhs->getName() : "unnamed";
            std::cout << " 名称: " << name;
        } catch (...) {
            std::cout << "error-printing-rhs";
        }
    } else {
        std::cout << "null";
    }
    std::cout << std::endl;

    // 检查左操作数是否在常量映射中
    if (constantMap.find(lhs) != constantMap.end()) {
        std::cout << "    左操作数在常量映射中" << std::endl;
        lhs = constantMap[lhs];
    }

    // 检查右操作数是否在常量映射中
    if (constantMap.find(rhs) != constantMap.end()) {
        std::cout << "    右操作数在常量映射中" << std::endl;
        rhs = constantMap[rhs];
    }

    // 确保两个操作数都是常量
    if (!isConstantValue(lhs) || !isConstantValue(rhs)) {
        std::cout << "    操作数不是常量值" << std::endl;
        return nullptr;
    }

    // 获取实际常量值
    sysy::Value* constLhs = constantMap.count(lhs) ? constantMap[lhs] : lhs;
    sysy::Value* constRhs = constantMap.count(rhs) ? constantMap[rhs] : rhs;

    if (!constLhs || !constRhs) {
        std::cout << "    警告：获取常量值时遇到空指针" << std::endl;
        return nullptr;
    }

    std::cout << "    获取到常量值:" << std::endl;
    std::cout << "      左操作数常量: ";
    if (constLhs) {
        try {
            if (constLhs->getType()) {
                constLhs->getType()->print(std::cout);
                std::cout << " ";
            }
            if (constLhs->getKind() == sysy::Value::kConstant) {
                std::cout << "常量值 ";
                auto constVal = static_cast<sysy::ConstantValue*>(constLhs);
                if (constLhs->getType()->isI32()) {
                    std::cout << "值: " << constVal->getInt();
                } else if (constLhs->getType()->isFloat()) {
                    std::cout << "值: " << constVal->getFloat();
                }
            } else {
                std::cout << "未知常量类型";
            }
        } catch (...) {
            std::cout << "error-printing-const-lhs";
        }
    } else {
        std::cout << "null";
    }
    std::cout << std::endl;

    std::cout << "      右操作数常量: ";
    if (constRhs) {
        try {
            if (constRhs->getType()) {
                constRhs->getType()->print(std::cout);
                std::cout << " ";
            }
            if (constRhs->getKind() == sysy::Value::kConstant) {
                std::cout << "常量值 ";
                auto constVal = static_cast<sysy::ConstantValue*>(constRhs);
                if (constRhs->getType()->isI32()) {
                    std::cout << "值: " << constVal->getInt();
                } else if (constRhs->getType()->isFloat()) {
                    std::cout << "值: " << constVal->getFloat();
                }
            } else {
                std::cout << "未知常量类型";
            }
        } catch (...) {
            std::cout << "error-printing-const-rhs";
        }
    } else {
        std::cout << "null";
    }
    std::cout << std::endl;

    // 整数运算
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        if (constLhs->getKind() != Value::kConstant || constRhs->getKind() != Value::kConstant) {
            std::cout << "    警告：整数运算的操作数不是整数常量" << std::endl;
            return nullptr;
        }
        
        try {
            auto constIntLhs = dynamic_cast<ConstantValue*>(constLhs);
            auto constIntRhs = dynamic_cast<ConstantValue*>(constRhs);
            
            int lhsVal = constIntLhs->getInt();
            int rhsVal = constIntRhs->getInt();
            int result = 0;

            std::cout << "    执行整数运算: " << lhsVal << " " << inst->getKind() << " " << rhsVal << std::endl;

            switch (inst->getKind()) {
                case sysy::Value::kAdd: result = lhsVal + rhsVal; break;
                case sysy::Value::kSub: result = lhsVal - rhsVal; break;
                case sysy::Value::kMul: result = lhsVal * rhsVal; break;
                case sysy::Value::kDiv: 
                    if (rhsVal == 0) {
                        std::cout << "    警告：除零错误" << std::endl;
                        return nullptr;
                    }
                    result = lhsVal / rhsVal; 
                    break;
                case sysy::Value::kRem: 
                    if (rhsVal == 0) {
                        std::cout << "    警告：除零错误" << std::endl;
                        return nullptr;
                    }
                    result = lhsVal % rhsVal; 
                    break;
                default: 
                    std::cout << "    警告：未知的整数运算类型" << std::endl;
                    return nullptr;
            }
            
            std::cout << "    计算结果: " << result << std::endl;
            return sysy::ConstantValue::get(result);
        } catch (...) {
            std::cout << "    警告：整数运算时发生异常" << std::endl;
            return nullptr;
        }
    }
    // 浮点数运算
    else if (inst->getType()->isFloat()) {
        if (constLhs->getKind() != Value::kConstant || constRhs->getKind() != Value::kConstant) {
            std::cout << "    警告：浮点运算的操作数不是浮点常量" << std::endl;
            return nullptr;
        }
        
        try {
            auto constFloatLhs = dynamic_cast<ConstantValue*>(constLhs);
            auto constFloatRhs = dynamic_cast<ConstantValue*>(constRhs);
            
            float lhsVal = constFloatLhs->getFloat();
            float rhsVal = constFloatRhs->getFloat();
            float result = 0.0f;

            std::cout << "    执行浮点运算: " << lhsVal << " " << inst->getKind() << " " << rhsVal << std::endl;

            switch (inst->getKind()) {
                case sysy::Value::kFAdd: result = lhsVal + rhsVal; break;
                case sysy::Value::kFSub: result = lhsVal - rhsVal; break;
                case sysy::Value::kFMul: result = lhsVal * rhsVal; break;
                case sysy::Value::kFDiv: 
                    if (rhsVal == 0.0f) {
                        std::cout << "    警告：除零错误" << std::endl;
                        return nullptr;
                    }
                    result = lhsVal / rhsVal; 
                    break;
                default: 
                    std::cout << "    警告：未知的浮点运算类型" << std::endl;
                    return nullptr;
            }
            
            std::cout << "    计算结果: " << result << std::endl;
            return sysy::ConstantValue::get(result);
        } catch (...) {
            std::cout << "    警告：浮点运算时发生异常" << std::endl;
            return nullptr;
        }
    }
    
    std::cout << "    警告：不支持的运算类型" << std::endl;
    return nullptr;
}

sysy::Value* ConstantPropagation::foldUnaryInst(sysy::UnaryInst* inst) {
    sysy::Value* operand = inst->getOperand();
    
    if (!isConstantValue(operand)) {
        return nullptr;
    }
    
    sysy::Value* constOperand = constantMap.count(operand) ? constantMap[operand] : operand;
    auto constInt = dynamic_cast<sysy::ConstantValue*>(constOperand);
    auto constFloat = dynamic_cast<sysy::ConstantValue*>(constOperand);
    
    if (inst->getType()->isI32() || inst->getType()->isI1()) {
        if (!constInt) return nullptr;
        
        int val = constInt->getInt();
        switch (inst->getKind()) {
            case sysy::Value::kNeg: return sysy::ConstantValue::get(-val);
            case sysy::Value::kNot: return sysy::ConstantValue::get(!val);
            default: return nullptr;
        }
    } 
    else if (inst->getType()->isFloat()) {
        if (!constFloat) return nullptr;
        
        float val = constFloat->getFloat();
        switch (inst->getKind()) {
            case sysy::Value::kFNeg: return sysy::ConstantValue::get(-val);
            default: return nullptr;
        }
    }
    
    return nullptr;
}

sysy::Value* ConstantPropagation::foldCmpInst(sysy::Instruction* inst) {
    sysy::Value* lhs = inst->getOperand(0);
    sysy::Value* rhs = inst->getOperand(1);
    
    if (!isConstantValue(lhs) || !isConstantValue(rhs)) {
        return nullptr;
    }
    
    sysy::Value* constLhs = constantMap.count(lhs) ? constantMap[lhs] : lhs;
    sysy::Value* constRhs = constantMap.count(rhs) ? constantMap[rhs] : rhs;
    
    auto constIntLhs = dynamic_cast<sysy::ConstantValue*>(constLhs);
    auto constIntRhs = dynamic_cast<sysy::ConstantValue*>(constRhs);
    auto constFloatLhs = dynamic_cast<sysy::ConstantValue*>(constLhs);
    auto constFloatRhs = dynamic_cast<sysy::ConstantValue*>(constRhs);
    
    bool result = false;
    
    // 整数比较
    if (constIntLhs && constIntRhs) {
        int lhsVal = constIntLhs->getInt();
        int rhsVal = constIntRhs->getInt();
        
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
    else if (constFloatLhs && constFloatRhs) {
        float lhsVal = constFloatLhs->getFloat();
        float rhsVal = constFloatRhs->getFloat();
        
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

sysy::Value* ConstantPropagation::foldCastInst(sysy::Instruction* inst) {
    sysy::Value* operand = inst->getOperand(0);
    
    if (!isConstantValue(operand)) {
        return nullptr;
    }
    
    sysy::Value* constOperand = constantMap.count(operand) ? constantMap[operand] : operand;
    auto constInt = dynamic_cast<sysy::ConstantValue*>(constOperand);
    auto constFloat = dynamic_cast<sysy::ConstantValue*>(constOperand);
    
        if (inst->getKind() == sysy::Value::kFtoI && constFloat) {
        return sysy::ConstantValue::get(static_cast<int>(constFloat->getFloat()));
    }
    else if (inst->getKind() == sysy::Value::kIToF && constInt) {
        return sysy::ConstantValue::get(static_cast<float>(constInt->getInt()));
    }
    
    return nullptr;
}

sysy::Value* ConstantPropagation::foldPhiInst(sysy::PhiInst* phi) {
    // 检查所有输入值是否都是相同的常量
    sysy::Value* commonValue = nullptr;
    
    for (int i = 0; i < phi->getNumIncomings(); i++) {
        sysy::Value* incoming = phi->getIncomingValue(i);
        
        if (!isConstantValue(incoming)) {
            return nullptr;
        }
        
        sysy::Value* constValue = constantMap.count(incoming) ? constantMap[incoming] : incoming;
        
        if (!commonValue) {
            commonValue = constValue;
        } else if (commonValue != constValue) {
            // 找到不同的常量值，无法折叠
            return nullptr;
        }
    }
    
    return commonValue;
}

void ConstantPropagation::replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant) {
    // 替换所有使用点
    inst->replaceAllUsesWith(constant);
    
    // 从基本块中移除指令
    sysy::BasicBlock* parent = inst->getParent();
    auto& instructions = parent->getInstructions();
    
    for (auto it = instructions.begin(); it != instructions.end(); ++it) {
        if (it->get() == inst) {
            instructions.erase(it);
            break;
        }
    }
}

bool ConstantPropagation::propagateConstants(sysy::Instruction* inst) {
    if (!inst) {
        std::cout << "    警告：遇到空指令指针" << std::endl;
        return false;
    }

    // 设置当前块
    this->block = inst->getParent();

    std::cout << "    开始处理指令: ";
    try {
        inst->print(std::cout);
    } catch (...) {
        std::cout << "error-printing-instruction";
    }
    std::cout << std::endl;

    // 尝试折叠指令
    sysy::Value* constant = nullptr;
    
    std::cout << "    尝试折叠指令: ";
    try {
        inst->print(std::cout);
    } catch (...) {
        std::cout << "error-printing-instruction";
    }
    std::cout << std::endl;
    
    // 检查操作数是否在常量映射中
    std::cout << "    检查操作数..." << std::endl;
    std::cout << "    指令类型: " << inst->getKind() << std::endl;
    std::cout << "    操作数数量: " << inst->getNumOperands() << std::endl;

    try {
        // 对于二元指令，直接使用 getOperand
        if (auto binary = dynamic_cast<sysy::BinaryInst*>(inst)) {
            std::cout << "    检测到二元指令，使用 getOperand" << std::endl;
            
            // 加强空指针检查
            if (inst->getNumOperands() < 2) {
                std::cout << "    警告：二元指令的操作数数量不足" << std::endl;
                return false;
            }

            sysy::Value* lhs = binary->getLhs();
            sysy::Value* rhs = binary->getRhs();

            if (!lhs || !rhs) {
                std::cout << "    警告：二元指令的操作数为空" << std::endl;
                return false;
            }

            // 安全打印操作数信息
            std::cout << "      左操作数: " << (lhs ? "valid" : "null") << "\n";
            std::cout << "      右操作数: " << (rhs ? "valid" : "null") << "\n";

            // 检查左操作数是否在常量映射中
            if (constantMap.find(lhs) != constantMap.end()) {
                std::cout << "    左操作数在常量映射中" << std::endl;
                lhs = constantMap[lhs];
            }

            // 检查右操作数是否在常量映射中
            if (constantMap.find(rhs) != constantMap.end()) {
                std::cout << "    右操作数在常量映射中" << std::endl;
                rhs = constantMap[rhs];
            }

            // 如果两个操作数都是常量，尝试折叠
            if (isConstantValue(lhs) && isConstantValue(rhs)) {
                constant = foldBinaryInst(binary);
            }

            // 如果左操作数是 LoadInst，并且 incomingVals 非空，则替换为 incomingVals 的最后一个值
            if (auto load = dynamic_cast<sysy::LoadInst*>(lhs)) {
                if (load && load->getPointer() && this->currentAlloca && 
                    load->getPointer() == this->currentAlloca && 
                    !this->incomingVals[this->block].empty()) {
                    binary->setOperand(0, this->incomingVals[this->block].back());
                }
            }

            // 如果右操作数是 LoadInst，并且 incomingVals 非空，则替换为 incomingVals 的最后一个值
            if (auto load = dynamic_cast<sysy::LoadInst*>(rhs)) {
                if (load && load->getPointer() && this->currentAlloca && 
                    load->getPointer() == this->currentAlloca && 
                    !this->incomingVals[this->block].empty()) {
                    binary->setOperand(1, this->incomingVals[this->block].back());
                }
            }
        } else {
            // 对于其他类型的指令，使用 getOperand
            for (int i = 0; i < inst->getNumOperands(); i++) {
                std::cout << "    正在获取操作数 " << i << "..." << std::endl;
                sysy::Value* operand = nullptr;
                try {
                    operand = inst->getOperand(i);
                } catch (...) {
                    std::cout << "    错误：获取操作数 " << i << " 时发生异常" << std::endl;
                    continue;
                }
                if (!operand) {
                    std::cout << "      警告：操作数 " << i << " 为空" << std::endl;
                    continue;
                }

                // 安全打印操作数信息
                std::cout << "      操作数 " << i << ": " << (operand ? "valid" : "null") << "\n";
            }
        }
    } catch (...) {
        std::cout << "    错误：处理操作数时发生异常" << std::endl;
        return false;
    }
    
    if (constant) {
        std::cout << "    指令被折叠为常量: ";
        try {
            constant->print(std::cout);
        } catch (...) {
            std::cout << "error-printing-constant";
        }
        std::cout << std::endl;
        constantMap[inst] = constant;
        replaceInstructionWithConstant(inst, constant);
        return true;
    }
    
    return false;
}

bool ConstantPropagation::runOnFunction(sysy::Function* function) {
    if (!function) {
        std::cout << "警告：函数指针为空" << std::endl;
        return false;
    }

    bool changed = false;
    bool localChanged;
    
    std::cout << "开始常量传播优化，函数: " << function->getName() << std::endl;
    
    // 查找第一个 alloca 指令
    for (auto& inst : function->getEntryBlock()->getInstructions()) {
        if (auto allocaInst = dynamic_cast<sysy::AllocaInst*>(inst.get())) {
            this->currentAlloca = allocaInst;
            break;
        }
    }
    
    // 多次迭代直到没有变化
    do {
        localChanged = false;
        
        // 遍历所有基本块
        for (auto& block : function->getBasicBlocks()) {
            if (!block) {
                std::cout << "警告：遇到空基本块" << std::endl;
                continue;
            }

            std::cout << "处理基本块: " << block->getName() << std::endl;
            
            // 遍历基本块中的所有指令
            auto& instructions = block->getInstructions();
            for (auto it = instructions.begin(); it != instructions.end(); ) {
                if (!it->get()) {
                    std::cout << "警告：遇到空指令指针" << std::endl;
                    ++it;
                    continue;
                }

                sysy::Instruction* inst = it->get();
                
                std::cout << "  处理指令: ";
                inst->print(std::cout);
                std::cout << std::endl;
                
                // 跳过终结符指令（分支、返回等）
                if (inst->isTerminator()) {
                    std::cout << "    跳过终结符指令" << std::endl;
                    ++it;
                    continue;
                }
                
                // 尝试传播常量和折叠
                bool instChanged = false;
                try {
                    instChanged = propagateConstants(inst);
                } catch (const std::exception& e) {
                    std::cout << "    警告：处理指令时发生异常: " << e.what() << std::endl;
                    ++it;
                    continue;
                }
                
                if (instChanged) {
                    std::cout << "    指令被优化" << std::endl;
                    // 如果指令被替换，it 可能已经失效
                    localChanged = true;
                    changed = true;
                    it = instructions.begin(); // 重新开始遍历
                } else {
                    std::cout << "    指令未被优化" << std::endl;
                    ++it;
                }
            }
        }
    } while (localChanged);
    
    std::cout << "常量传播优化完成，函数: " << function->getName() 
              << "，是否发生改变: " << (changed ? "是" : "否") << std::endl;
    
    return changed;
}

} // namespace pass

