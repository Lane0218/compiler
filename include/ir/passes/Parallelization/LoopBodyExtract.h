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

    // 存储预分析的参数信息，避免在基本块移动后访问已删除的基本块
    std::map<Function*, std::vector<Value*>> extractedFunctionInputs;
    std::map<Function*, std::vector<Value*>> extractedFunctionOutputs;

    // 新的全局指针数组方案：存储所有变量和全局指针数组的映射
    std::map<Function*, std::vector<Value*>> extractedFunctionAllVars;  // 所有变量（输入+输出）
    std::map<Function*, size_t> extractedFunctionInputCount;            // 输入变量数量
    std::map<Function*, size_t> extractedFunctionOutputCount;           // 输出变量数量
    std::map<Function*, GlobalValue*> extractedFunctionGlobalArray;     // 全局指针数组
    /// 查找可并行化循环（调用已有分析）
    std::vector<ParallelizationInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数
    bool extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* extractedFunc);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 分析循环内定义但循环外使用的值（输出值）
    std::vector<Value*> analyzeOutputValues(const ParallelizationInfo& parallelInfo);



    /// 复制出口块到目标函数（不移动原始块）
    void copyExitBlocks(const std::vector<BasicBlock*>& exitBlocks, Function* targetFunc,
                       const std::map<Value*, Value*>& valueMap);

    /// 修复entry块，添加跳转到循环头
    void fixEntryBlockJump(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                          const std::map<Value*, Value*>& valueMap);

    /// 创建全局 payload 来存储参数和返回值
    GlobalValue* createGlobalPayload(Module* module, Function* targetFunc,
                                    const std::vector<Value*>& inputs,
                                    const std::vector<Value*>& outputs);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo);

    /// 复制循环体到新函数
    void copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo, Function* targetFunc,
                               GlobalValue* payload, const std::vector<Value*>& inputs,
                               const std::vector<Value*>& outputs);



    /// 立即在exit块中添加load并替换输出值使用（在循环体提取之前）
    void replaceOutputValuesInOriginalFunctionImmediate(const ParallelizationInfo& parallelInfo,
                                                       Function* extractedFunc,
                                                       const std::vector<Value*>& outputs);

    /// 在基本块移动之前替换循环为函数调用（简化版本）
    void replaceLoopWithCallBeforeMove(const ParallelizationInfo& parallelInfo, Function* extractedFunc, BasicBlock* preheader);

    /// 生成新函数名
    std::string generateExtractedFunctionName();

    // TODO: 全局指针数组方案的占位函数
    /// 在原函数中存储变量地址到全局指针数组
    void storeVariableAddressesToGlobalArray(Function* originalFunc, Function* extractedFunc,
                                            const std::vector<Value*>& variables);

    /// 在提取函数中从全局指针数组加载变量指针
    void loadVariablePointersFromGlobalArray(Function* extractedFunc,
                                            const std::vector<Value*>& variables,
                                            std::map<Value*, Value*>& valueMap);

    /// 处理数组类型变量的特殊情况
    void handleArrayTypeVariables(Function* extractedFunc,
                                 const std::vector<Value*>& variables,
                                 std::map<Value*, Value*>& valueMap);
};

} // namespace IRpass

