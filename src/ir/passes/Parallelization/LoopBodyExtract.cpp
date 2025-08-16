#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"

#include <iostream>
#include <memory>
using namespace std;
using namespace sysy;
namespace IRpass {

/*bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;

    bool changed = false;
    

    // 清空之前的结果
    extractedLoops.clear();

    // 1. 获取已经标准化的循环信息
    auto loopsinfo = findParallelizableLoops(function);

    for (const auto& parallelInfo : loopsinfo) {
        if (parallelInfo.isParallelizable) {
            // 2. 提取循环体到新函数
            Function* extractedFunc = extractLoopToNewFunction(parallelInfo, function);

            if (extractedFunc) {

                // 3. 记录提取的循环信息
                ExtractedParallelLoopInfo extractedInfo;
                extractedInfo.info=parallelInfo;
                extractedInfo.extractedFunc = extractedFunc;
                extractedInfo.callinsertionPoint=replaceLoopWithCall(parallelInfo, extractedFunc);
                extractedLoops.push_back(extractedInfo);

                changed = true;
                std::cout << "[LoopBodyExtract] 成功提取循环到函数: "
                         << extractedFunc->getName() << std::endl;
            }
        }
    }

    return changed;
}

std::vector<ParallelizationInfo> LoopBodyExtractPass::findParallelizableLoops(Function* function) {
    std::vector<ParallelizationInfo> parallelLoops;

    // 检查是否有 passInfo
    if (!passInfo) {
        std::cout << "[LoopBodyExtract] 警告: 没有可用的分析信息管理器" << std::endl;
        return parallelLoops;
    }

    // 获取已有的并行化分析结果
    ParallelizabilityInfo* analysis = passInfo->getParallelizabilityInfo(function);
    if (!analysis) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取并行化分析信息" << std::endl;
        return parallelLoops;
    }

    // 获取函数中的所有循环
    LoopInfo* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取循环分析信息" << std::endl;
        return parallelLoops;
    }

    // 分析每个循环
    for (Loop* loop : loopInfo->loops) {
        auto loopHeader = loop->header;
        
        // 正确处理 optional 返回值
        std::optional<ParallelizationInfo> optParallelInfo = analysis->getLoopParallelizationInfo(loopHeader);
        
        if (optParallelInfo.has_value()) {
            const ParallelizationInfo& parallelInfo = optParallelInfo.value();
            
            // 只添加可并行化的循环
            if (parallelInfo.isParallelizable) {
                parallelLoops.push_back(parallelInfo);  // 使用 push_back
            }
        }
    }

    return parallelLoops;
}

Function* LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                       Function* function) {
    if (!parallelInfo.isParallelizable || !function) {
        return nullptr;
    }

    Module* module = function->getParent();
    // 1. 先分析需要的参数
    std::vector<Value*> requiredValues = analyzeRequiredParameters(parallelInfo);
    // 2. 根据参数值确定参数类型
    std::vector<Type*> paramTypes;
    Type* argtype=parallelInfo.inductionVar->getType();
    paramTypes.push_back(argtype);//begin
    paramTypes.push_back(argtype);//end
    for (Value* val : requiredValues) {
        paramTypes.push_back(val->getType());
    }
    
    // 3. 创建函数类型（在创建函数时就确定参数）
    Type* returnType = parallelInfo.retValue;
    FunctionType* funcType = FunctionType::get(returnType, paramTypes);
    
    // 4. 创建函数（参数已经隐式创建）
    Function* newFunc = module->createFunction(generateExtractedFunctionName(), funcType);
    
    // 5. 现在函数的参数已经存在，可以直接使用
    // newFunc->arg_begin(), newFunc->arg_end() 可以访问参数
    
    return newFunc;
}
std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const ParallelizationInfo& parallelInfo) {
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

bool LoopBodyExtractPass::isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo) {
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
    (void)parameters; // 消除未使用参数警告

    if (!loopBody || !targetFunc) {
        return;
    }

    std::cout << "[LoopBodyExtract] 循环体复制完成 (简化实现)" << std::endl;
}

Instruction* LoopBodyExtractPass::cloneInstructionWithMapping(Instruction* original,
                                                            std::map<Value*, Value*>& valueMap,
                                                            IRBuilder& builder) {
    (void)original;  // 消除未使用参数警告
    (void)valueMap;  // 消除未使用参数警告
    (void)builder;   // 消除未使用参数警告

    // 简化实现：暂时返回nullptr
    return nullptr;
}

void LoopBodyExtractPass::replaceLoopWithCall(const ParallelizationInfo& parallelInfo,
                                             Function* extractedFunc) {
    if (!parallelInfo.loopBody || !extractedFunc) {
        return;
    }

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成 (简化实现)" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}
*/
} // namespace IRpass
