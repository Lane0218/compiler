#pragma once
#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <string>

using namespace sysy;
namespace IRpass {

struct ExtractedParallelLoopInfo{
    ParallelizationInfo info;
    Function* extractedFunc; 
    BasicBlock::iterator callinsertionPoint;
};//对于单个循环

class LoopBodyExtractPass : public GenericPass<sysy::Function> {
public:
    LoopBodyExtractPass() : GenericPass<sysy::Function>("LoopBodyExtract") {}
    /// 入口：对一个函数执行循环体提取
    bool runOnTarget(Function* function) override;

    /// 获取提取的循环信息
    const std::vector<ExtractedParallelLoopInfo>& getExtractedLoops() const { return extractedLoops; }

private:
    std::vector<ExtractedParallelLoopInfo> extractedLoops;
    /// 查找可并行化循环（调用已有分析）
    std::vector<ParallelizationInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数
    Function* extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* function);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo);

    /// 复制循环体到新函数
    void copyLoopBodyToFunction(BasicBlock* loopBody, Function* targetFunc,
                                const std::vector<Value*>& parameters);

    /// 克隆一条指令，并映射其操作数
    Instruction* cloneInstructionWithMapping(Instruction* original,
                                             std::map<Value*, Value*>& valueMap,
                                             IRBuilder& builder);

    /// 用函数调用替换原循环
    void replaceLoopWithCall(const ParallelizationInfo& parallelInfo, Function* extractedFunc);
    
    /// 生成新函数名
    std::string generateExtractedFunctionName();
};

} // namespace IRpass

