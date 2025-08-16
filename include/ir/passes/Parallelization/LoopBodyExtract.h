#pragma once
#include "IRPassManager.h"
#include "IR.h"
#include "Debug.h"
#include "LoopAnalysis.h"
#include "ParallelizabilityAnalysis.h"
#include "IRBuilder.h"
#include "IRUtils.h"
#include <vector>
#include <map>
#include <string>

namespace sysy {
namespace IRpass {

/// 简化的并行化信息
struct SimpleParallelInfo {
    bool isParallelizable = false;
    BasicBlock* loopHeader = nullptr;
    BasicBlock* loopBody = nullptr;
    BasicBlock* loopExit = nullptr;
    Value* inductionVar = nullptr;
};
struct ExtractedParallelLoopInfo {
    Function* extractedFunc = nullptr;
    std::vector<Value*> parameters;
};
class LoopBodyExtractPass {
public:
    /// 入口：对一个函数执行循环体提取
    bool runOnTarget(Function* function);

private:
    /// 查找可并行化循环（调用已有分析）
    std::vector<SimpleParallelInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数
    Function* extractLoopToNewFunction(const SimpleParallelInfo& parallelInfo, Module* module);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const SimpleParallelInfo& parallelInfo);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const SimpleParallelInfo& parallelInfo);

    /// 复制循环体到新函数
    void copyLoopBodyToFunction(BasicBlock* loopBody, Function* targetFunc,
                                const std::vector<Value*>& parameters);

    /// 克隆一条指令，并映射其操作数
    Instruction* cloneInstructionWithMapping(Instruction* original,
                                             std::map<Value*, Value*>& valueMap,
                                             IRBuilder& builder);

    /// 用函数调用替换原循环
    void replaceLoopWithCall(const SimpleParallelInfo& parallelInfo, Function* extractedFunc);
    
    /// 生成新函数名
    std::string generateExtractedFunctionName();
};

} // namespace IRpass
} // namespace sysy

