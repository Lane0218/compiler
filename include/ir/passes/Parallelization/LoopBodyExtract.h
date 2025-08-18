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
    std::map<Function*, BasicBlock*> extractedFunctionPreheaders;  // 存储preheader信息
    std::map<Function*, BasicBlock*> extractedFunctionexits;      // 存储出口块信息
    std::map<Function*, std::vector<Type*>> extractedFunctionOutputTypes;  // 存储输出参数的类型信息

    // 新的全局指针数组方案：存储所有变量和全局指针数组的映射
    std::map<Function*, std::vector<Value*>> extractedFunctionAllVars;  // 所有变量（输入+输出）
    std::map<Function*, size_t> extractedFunctionInputCount;            // 输入变量数量
    std::map<Function*, size_t> extractedFunctionOutputCount;           // 输出变量数量
    std::map<Function*, GlobalValue*> extractedFunctionGlobalArray;     // 全局指针数组
    /// 查找可并行化循环（调用已有分析）
    std::vector<ParallelizationInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数
    Function* extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* function);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 分析循环内定义但循环外使用的值（输出值）
    std::vector<Value*> analyzeOutputValues(const ParallelizationInfo& parallelInfo);

    /// 替换循环为函数调用
    void replaceLoopWithCall(const ParallelizationInfo& parallelInfo, Function* extractedFunc,
                           const std::vector<Value*>& inputs, const std::vector<Value*>& outputs,
                           BasicBlock* preheader, BasicBlock* exitBlock = nullptr);

    /// 删除原循环的基本块
    void removeLoopBlocks(const ParallelizationInfo& parallelInfo);

    /// 修复preheader的跳转，从循环头改为循环出口
    void fixPreheaderJump(const ParallelizationInfo& parallelInfo, BasicBlock* preheader);

    /// 复制出口块到目标函数（不移动原始块）
    void copyExitBlocks(const std::vector<BasicBlock*>& exitBlocks, Function* targetFunc,
                       const std::map<Value*, Value*>& valueMap);

    /// 修复entry块，添加跳转到循环头
    void fixEntryBlockJump(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                          const std::map<BasicBlock*, BasicBlock*>& blockMap);

    /// 修复循环头的出口跳转，将跳转到出口块改为返回
    void fixLoopExitJumps(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                         const std::map<BasicBlock*, BasicBlock*>& blockMap);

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



    /// 生成新函数名
    std::string generateExtractedFunctionName();
};

} // namespace IRpass

