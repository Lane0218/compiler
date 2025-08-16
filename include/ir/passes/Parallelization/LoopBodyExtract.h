#pragma once
#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <string>
#include <set>
#include <optional>

using namespace sysy;
namespace IRpass {

// 简化的循环结构，用于标准化的循环
struct SimplifiedLoop {
    BasicBlock* header = nullptr;
    std::vector<BasicBlock*> bodyBlocks;  // 多个循环体块
    BasicBlock* latch = nullptr;          // 循环回跳块
    BasicBlock* exit = nullptr;

    // 归纳变量信息
    Value* inductionVar = nullptr;
    Value* startValue = nullptr;
    Value* endValue = nullptr;
    Value* stepValue = nullptr;

    // 循环体包含的所有块
    std::set<BasicBlock*> allBlocks;

    bool isValid = false;
};

struct ExtractedParallelLoopInfo{
    Function* extractedFunc = nullptr;
    BasicBlock* originalLoopHeader = nullptr;  // 原循环头
    Function* originalFunction = nullptr;      // 原函数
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

    /// 分析并简化循环结构
    std::optional<SimplifiedLoop> analyzeAndSimplifyLoop(const ParallelizationInfo& parallelInfo);

    /// 检查循环是否已标准化
    bool isStandardizedLoop(const ParallelizationInfo& parallelInfo);

    /// 识别循环的各个组成块
    bool identifyLoopBlocks(const ParallelizationInfo& parallelInfo, SimplifiedLoop& simplified);

    /// 将循环体提取为新的函数
    Function* extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* function);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 分析循环内定义但循环外使用的值（输出值）
    std::vector<Value*> analyzeOutputValues(const ParallelizationInfo& parallelInfo);

    /// 创建全局 payload 来存储参数和返回值
    GlobalValue* createGlobalPayload(Module* module,
                                    const std::vector<Value*>& inputs,
                                    const std::vector<Value*>& outputs);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo);

    /// 复制循环体到新函数
    void copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo, Function* targetFunc,
                               GlobalValue* payload, const std::vector<Value*>& inputs,
                               const std::vector<Value*>& outputs);

    /// 用函数调用替换原循环
    void replaceLoopWithCall(const ParallelizationInfo& parallelInfo, Function* extractedFunc);

    /// 删除循环块（除了 header）
    void removeLoopBlocks(const ParallelizationInfo& parallelInfo);

    /// 生成新函数名
    std::string generateExtractedFunctionName();
};

} // namespace IRpass

