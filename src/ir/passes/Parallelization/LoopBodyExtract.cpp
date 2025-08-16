#include "Parallelization/LoopBodyExtract.h"

#include <iostream>
#include <memory>

namespace sysy {
namespace IRpass {

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;
    
    bool changed = false;
    Module* module = function->getParent();
    
    // 1. 获取已经标准化的循环信息
    auto loops = findParallelizableLoops(function);
    
    for (const auto& parallelInfo : loops) {
        if (parallelInfo.isParallelizable) {
            // 2. 提取循环体到新函数
            Function* extractedFunc = extractLoopToNewFunction(parallelInfo, module);
            
            if (extractedFunc) {
                // 3. 替换原循环为函数调用
                replaceLoopWithCall(parallelInfo, extractedFunc);
                changed = true;
                std::cout << "[LoopBodyExtract] 成功提取循环到函数: " 
                         << extractedFunc->getName() << std::endl;
            }
        }
    }
    
    return changed;
}

std::vector<SimpleParallelInfo> LoopBodyExtractPass::findParallelizableLoops(Function* function) {
    std::vector<SimpleParallelInfo> parallelLoops;
    
    // 获取已有的并行化分析结果
    auto& analysis = function->getAnalysis<ParallelizabilityInfo>();
    
    // 获取函数中的所有循环
    auto loopInfo = function->getAnalysis<LoopAnalysis>();
    
    // 分析每个循环
    for (const auto& loop : loopInfo.getLoops()) {
        auto info = analysis.getLoopInfo(loop);
        if (info.isParallelizable) {
            SimpleParallelInfo parallelInfo;
            parallelInfo.isParallelizable = true;
            parallelInfo.loopHeader = loop->header;
            parallelInfo.loopBody = loop->header;
            parallelInfo.loopExit = loop->exits.empty() ? nullptr : *loop->exits.begin();
            parallelInfo.inductionVar = info.inductionVars.empty() ? nullptr : info.inductionVars[0];
            parallelLoops.push_back(parallelInfo);
        }
    }
    
    return parallelLoops;
}



Function* LoopBodyExtractPass::extractLoopToNewFunction(const SimpleParallelInfo& parallelInfo, 
                                                       Module* module) {
    if (!parallelInfo.loopBody || !module) {
        return nullptr;
    }
    
    // 1. 创建新函数
    std::string funcName = generateExtractedFunctionName();
    
    // 2. 分析需要传递的参数
    std::vector<Value*> parameters = analyzeRequiredParameters(parallelInfo);
    
    // 3. 创建函数类型
    std::vector<Type*> paramTypes;
    for (Value* param : parameters) {
        if (param && param->getType()) {
            paramTypes.push_back(param->getType());
        }
    }
    
    Type* returnType = module->getContext().getVoidType(); // 简化：总是返回void
    Type* funcType = module->getContext().getFunctionType(returnType, paramTypes);
    
    // 4. 创建函数
    Function* newFunc = module->createFunction(funcName, funcType, false);
    if (!newFunc) {
        std::cout << "[LoopBodyExtract] 函数创建失败" << std::endl;
        return nullptr;
    }
    
    // 5. 复制循环体内容到新函数
    copyLoopBodyToFunction(parallelInfo.loopBody, newFunc, parameters);
    
    std::cout << "[LoopBodyExtract] 创建提取函数: " << funcName << std::endl;
    return newFunc;
}

std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const SimpleParallelInfo& parallelInfo) {
    std::vector<Value*> parameters;
    
    if (!parallelInfo.loopBody) {
        return parameters;
    }
    
    // 1. 添加循环索引参数
    if (parallelInfo.inductionVar) {
        parameters.push_back(parallelInfo.inductionVar);
    }
    
    // 2. 分析循环体中使用的外部变量
    for (const auto& inst : parallelInfo.loopBody->getInstructions()) {
        for (int i = 0; i < inst->getNumOperands(); ++i) {
            Value* operand = inst->getOperand(i);
            if (operand && isExternalToLoop(operand, parallelInfo)) {
                // 避免重复添加
                bool alreadyAdded = false;
                for (Value* param : parameters) {
                    if (param == operand) {
                        alreadyAdded = true;
                        break;
                    }
                }
                if (!alreadyAdded) {
                    parameters.push_back(operand);
                }
            }
        }
    }
    
    std::cout << "[LoopBodyExtract] 分析到 " << parameters.size() << " 个参数" << std::endl;
    return parameters;
}

bool LoopBodyExtractPass::isExternalToLoop(Value* value, const SimpleParallelInfo& parallelInfo) {
    if (!value) return false;
    
    // 常量不需要作为参数传递
    if (value->getKind() == Value::kConstant) {
        return false;
    }
    
    // 全局变量不需要作为参数传递
    if (value->getKind() == Value::kGlobal) {
        return false;
    }
    
    // 如果是指令，检查是否在循环体外定义
    if (auto* inst = dynamic_cast<Instruction*>(value)) {
        return inst->getParent() != parallelInfo.loopBody;
    }
    
    return false;
}

void LoopBodyExtractPass::copyLoopBodyToFunction(BasicBlock* loopBody, Function* targetFunc, 
                                                 const std::vector<Value*>& parameters) {
    if (!loopBody || !targetFunc) {
        return;
    }
    
    BasicBlock* targetBlock = targetFunc->getEntryBlock();
    if (!targetBlock) {
        std::cout << "[LoopBodyExtract] 目标函数没有入口块" << std::endl;
        return;
    }
    
    // 1. 创建参数映射
    std::map<Value*, Value*> valueMap;
    auto arguments = targetBlock->getArguments();
    size_t argIndex = 0;
    
    for (Value* param : parameters) {
        if (argIndex < arguments.size()) {
            Value* arg = arguments[argIndex].get();
            valueMap[param] = arg;
            argIndex++;
        }
    }
    
    // 2. 复制指令到目标函数
    IRBuilder builder(targetBlock);
    builder.setInsertPoint(targetBlock, targetBlock->end());
    
    for (const auto& inst : loopBody->getInstructions()) {
        // 跳过分支指令（会在最后添加return）
        if (inst->getKind() == Value::kBr || inst->getKind() == Value::kCondBr) {
            continue;
        }
        
        // 克隆指令并映射操作数
        Instruction* clonedInst = cloneInstructionWithMapping(inst.get(), valueMap, builder);
        if (clonedInst) {
            // 更新映射表
            valueMap[inst.get()] = clonedInst;
        }
    }
    
    // 3. 添加return指令
    builder.createReturnInst();
    
    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
}

Instruction* LoopBodyExtractPass::cloneInstructionWithMapping(Instruction* original,
                                                            std::map<Value*, Value*>& valueMap,
                                                            IRBuilder& builder) {
    if (!original) return nullptr;
    
    // 获取映射后的操作数
    std::vector<Value*> newOperands;
    for (int i = 0; i < original->getNumOperands(); ++i) {
        Value* operand = original->getOperand(i);
        Value* mappedOperand = valueMap.count(operand) ? valueMap[operand] : operand;
        newOperands.push_back(mappedOperand);
    }
    
    // 根据指令类型创建相应的克隆指令
    switch (original->getKind()) {
        case Value::kAdd: {
            return builder.createBinaryInst(Instruction::kAdd, original->getType(), newOperands[0], newOperands[1], "");
        }
        case Value::kSub: {
            return builder.createBinaryInst(Instruction::kSub, original->getType(), newOperands[0], newOperands[1], "");
        }
        case Value::kMul: {
            return builder.createBinaryInst(Instruction::kMul, original->getType(), newOperands[0], newOperands[1], "");
        }
        case Value::kDiv: {
            return builder.createBinaryInst(Instruction::kDiv, original->getType(), newOperands[0], newOperands[1], "");
        }
        case Value::kLoad: {
            return builder.createLoadInst(newOperands[0]);
        }
        case Value::kStore: {
            return builder.createStoreInst(newOperands[0], newOperands[1]);
        }
        case Value::kBr: {
            if (newOperands.size() == 1) {
                return builder.createBrInst(static_cast<BasicBlock*>(newOperands[0]));
            } else if (newOperands.size() == 3) {
                std::vector<Value*> thenArgs, elseArgs;
                return builder.createCondBrInst(newOperands[0], 
                                               static_cast<BasicBlock*>(newOperands[1]),
                                               static_cast<BasicBlock*>(newOperands[2]),
                                               thenArgs, elseArgs);
            }
            break;
        }
        case Value::kCall: {
            auto callInst = static_cast<CallInst*>(original);
            std::vector<Value*> args(newOperands.begin() + 1, newOperands.end());
            return builder.createCallInst(static_cast<Function*>(newOperands[0]), args);
        }
        case Instruction::kRet: {
            if (newOperands.empty()) {
                return builder.createRetInst();
            } else {
                return builder.createRetInst(newOperands[0]);
            }
        }
        case Instruction::kCmp: {
            auto cmpInst = static_cast<CmpInst*>(original);
            return builder.createCmpInst(cmpInst->getCmpOp(), original->getType(), newOperands[0], newOperands[1], "");
        }
        case Value::kPhi: {
            auto phiInst = static_cast<PhiInst*>(original);
            auto newPhi = builder.createPhiInst(original->getType(), "");
            
            // 复制所有incoming值和基本块
            for (unsigned i = 0; i < phiInst->getNumIncomingValues(); ++i) {
                Value* incomingValue = phiInst->getIncomingValue(i);
                BasicBlock* incomingBlock = phiInst->getIncomingBlock(i);
                
                // 使用映射后的值，如果没有映射则使用原值
                Value* mappedValue = valueMap.count(incomingValue) ? valueMap[incomingValue] : incomingValue;
                BasicBlock* mappedBlock = static_cast<BasicBlock*>(
                    valueMap.count(incomingBlock) ? valueMap[incomingBlock] : incomingBlock);
                
                newPhi->addIncoming(mappedValue, mappedBlock);
            }
            
            return newPhi;
        }
        case Value::kAlloca: {
            auto allocaInst = static_cast<AllocaInst*>(original);
            return builder.createAllocaInst(allocaInst->getType(), allocaInst->getArraySize(), "");
        }
        case Value::kGEP: {
            auto gepInst = static_cast<GEPInst*>(original);
            std::vector<Value*> indices(newOperands.begin() + 1, newOperands.end());
            return builder.createGetElementPtrInst(original->getType(), newOperands[0], indices, {}, {}, "");
        }
        case Value::kBitCast: {
            return builder.createCastInst(Instruction::kBitCast, newOperands[0], original->getType(), "");
        }
        case Value::kGetElementPtr: {
            auto gepInst = static_cast<GetElementPtrInst*>(original);
            std::vector<Value*> indices(newOperands.begin() + 1, newOperands.end());
            return builder.createGetElementPtrInst(original->getType(), newOperands[0], indices, {}, {}, "");
        }
        // 其他指令类型的处理...
        default:
            // 不支持的指令类型，返回nullptr
            return nullptr;
    }
    
    return nullptr;
}

void LoopBodyExtractPass::replaceLoopWithCall(const SimpleParallelInfo& parallelInfo, 
                                             Function* extractedFunc) {
    if (!parallelInfo.loopBody || !extractedFunc) {
        return;
    }
    
    BasicBlock* loopBody = parallelInfo.loopBody;
    
    // 1. 清除循环体的所有指令
    auto& instructions = loopBody->insts();
    instructions.clear();
    
    // 2. 创建函数调用
    IRBuilder builder(loopBody);
    builder.setInsertPoint(loopBody, loopBody->begin());
    
    // 3. 准备调用参数
    std::vector<Value*> callArgs = analyzeRequiredParameters(parallelInfo);
    
    // 4. 创建调用指令
    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs, "extracted_loop_call");
    
    // 5. 添加合适的终结指令
    if (parallelInfo.loopExit) {
        builder.createBrInst(parallelInfo.loopExit);
    } else {
        builder.createReturnInst();
    }
    
    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}

} // namespace IRpass
} // namespace sysy
} // namespace sysy