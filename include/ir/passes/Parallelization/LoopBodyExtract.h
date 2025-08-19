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

    // 存储每个变量对应的全局变量映射
    std::map<Function*, std::vector<GlobalValue*>> extractedFunctionInputGlobals;
    std::map<Function*, std::vector<GlobalValue*>> extractedFunctionOutputGlobals;
    /// 查找可并行化循环（调用已有分析）
    std::vector<ParallelizationInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数
    bool extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* extractedFunc, BasicBlock* preheader);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 分析循环内定义但循环外使用的值（输出值）
    std::vector<Value*> analyzeOutputValues(const ParallelizationInfo& parallelInfo);

    /// 分析循环中对局部数组的写操作
    std::vector<Value*> analyzeLocalArrayWrites(const ParallelizationInfo& parallelInfo);

    /// 分析循环中涉及的所有局部数组（读写操作）
    std::vector<Value*> analyzeLocalArrayAccesses(const ParallelizationInfo& parallelInfo);

    /// 检查循环是否使用了函数参数数组
    bool containsFunctionParameterArrays(const ParallelizationInfo& parallelInfo);

    /// 为局部数组创建对应的全局数组
    void createGlobalArraysForLocalArrays(Module* module, const std::vector<Value*>& localArrays);

    /// 替换循环中所有对局部数组的操作为对全局数组的操作
    void replaceLocalArrayUsesWithGlobalArrays(const ParallelizationInfo& parallelInfo);

    /// 替换原函数中所有对局部数组的使用为对全局数组的使用
    void replaceLocalArrayUsesInOriginalFunction(Function* originalFunc);



    /// 复制出口块到目标函数（不移动原始块）
    void copyExitBlocks(const std::vector<BasicBlock*>& exitBlocks, Function* targetFunc,
                       const std::map<Value*, Value*>& valueMap);

    /// 修复entry块，添加跳转到循环头
    void fixEntryBlockJump(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                          std::map<Value*, Value*>& valueMap, BasicBlock* originalLoopHeader,
                          BasicBlock* movedLoopHeader = nullptr);

    /// 创建全局 payload 来存储参数和返回值
    GlobalValue* createGlobalPayload(Module* module, Function* targetFunc,
                                    const std::vector<Value*>& inputs,
                                    const std::vector<Value*>& outputs);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo);

    /// 复制循环体到新函数
    void copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo, Function* targetFunc,
                               GlobalValue* payload, const std::vector<Value*>& inputs,
                               const std::vector<Value*>& outputs, BasicBlock* preheader);



    /// 立即在exit块中添加load并替换输出值使用（在循环体提取之前）
    void replaceOutputValuesInOriginalFunctionImmediate(const ParallelizationInfo& parallelInfo,
                                                       Function* extractedFunc,
                                                       const std::vector<Value*>& outputs);

    /// 替换提取函数中的输入参数使用为从全局变量的加载
    void replaceInputParametersInExtractedFunction(Function* extractedFunc,
                                                  const std::vector<Value*>& inputs);

    /// 修复提取函数中phi指令的incoming块引用
    void fixPhiIncomingBlocks(Function* extractedFunc,
                             const ParallelizationInfo& parallelInfo,
                             const std::map<BasicBlock*, BasicBlock*>& blockMap,
                             BasicBlock* originalPreheader,
                             const std::set<std::string>& originalLoopBlockNames);

    /// 修复原函数中剩余PHI节点的引用
    void fixRemainingPhiNodesInOriginalFunction(Function* originalFunc,
                                               const ParallelizationInfo& parallelInfo,
                                               BasicBlock* preheader,
                                               const std::set<std::string>& extractedBlockNames);

    /// 在基本块移动之前替换循环为函数调用（简化版本）
    void replaceLoopWithCallBeforeMove(const ParallelizationInfo& parallelInfo, Function* extractedFunc, BasicBlock* preheader);

    /// 生成新函数名
    std::string generateExtractedFunctionName();

    /// 设置全局数组指针（在基本块移动之前调用）
    void setGlobalArrayPointers(BasicBlock* preheader);

    /// 立即设置全局数组指针（不依赖于映射，直接使用传入的数组列表）
    void setGlobalArrayPointersImmediate(BasicBlock* preheader, const std::vector<Value*>& localArrays);

private:
    int globalPayloadCounter = 0;

    // 存储局部数组到全局数组的映射
    std::map<Value*, GlobalValue*> localArrayToGlobalArray;
};

} // namespace IRpass

