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

    // 循环分析结果（只分析一次，避免重复和use-after-free）
    std::vector<Value*> inputs;               // 原函数中的输入参数
    std::vector<Value*> outputs;              // 原函数中的输出参数（移动前保存）

    // 值映射信息（在循环体移动时保存）
    std::vector<Value*> mappedInputs;         // 新函数中对应的输入参数
    std::vector<Value*> mappedOutputs;        // 新函数中对应的输出参数

    // 安全的输出信息（在移动前保存，避免use-after-free）
    struct SafeOutputInfo {
        Type* type;                           // 输出值的类型
        std::string name;                     // 输出值的名称
        std::vector<std::pair<Instruction*, size_t>> externalUses; // 外部使用信息
        bool isValid;                         // 是否有效
    };
    std::vector<SafeOutputInfo> safeOutputInfos;
    //extractInfo->inputs 保留原始值（调用端用）。
    //另外维护一个 extractInfo->mappedInputs（提取函数用）
    std::vector<Type*> inputTypes;            // 输入参数类型
    std::vector<Type*> outputTypes;           // 输出参数类型
    BasicBlock* preheader = nullptr;          // 循环前驱块
    BasicBlock* exitBlock = nullptr;          // 循环出口块

    // payload相关信息
    GlobalValue* payload = nullptr;           // 全局payload数组

    // 清理方法
    void clear() {
        extractedFunc = nullptr;
        originalLoopHeader = nullptr;
        originalFunction = nullptr;
        inputs.clear();
        outputs.clear();
        inputTypes.clear();
        outputTypes.clear();
        mappedInputs.clear();
        mappedOutputs.clear();
        safeOutputInfos.clear();
        preheader = nullptr;
        exitBlock = nullptr;
        payload = nullptr;
    }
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
    
    /// 根据循环头查找对应的ExtractedParallelLoopInfo
    ExtractedParallelLoopInfo* findExtractedLoopInfo(BasicBlock* loopHeader);


    /// 查找可并行化循环（调用已有分析）
    std::vector<ParallelizationInfo> findParallelizableLoops(Function* function);

    /// 将循环体提取为新的函数（信息存储在extractedLoops中）
    bool extractLoopToNewFunction(const ParallelizationInfo& parallelInfo, Function* function);

    /// 分析循环体需要传递给新函数的参数
    std::vector<Value*> analyzeRequiredParameters(const ParallelizationInfo& parallelInfo);

    /// 分析循环内定义但循环外使用的值（输出值）
    std::vector<Value*> analyzeOutputValues(const ParallelizationInfo& parallelInfo);

    /// 替换循环为函数调用（从extractedLoops中查找信息）
    void replaceLoopWithCall(const ParallelizationInfo& parallelInfo);

    /// 复制循环体到新函数（使用extractedLoops中的信息）
    void copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo);


    /// 创建全局 payload 来存储参数和返回值
    GlobalValue* createGlobalPayload(Module* module, const std::vector<Value*>& inputs,
                                   const std::vector<Value*>& outputs);

    /// 修复entry块，添加跳转到循环头
    void fixEntryBlockJump(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                          const std::map<BasicBlock*, BasicBlock*>& blockMap);

    /// 修复循环头的出口跳转，将跳转到出口块改为返回
    void fixLoopExitJumps(Function* targetFunc, const ParallelizationInfo& parallelInfo,
                         const std::map<BasicBlock*, BasicBlock*>& blockMap);

    /// 判断一个值是否为循环体外部值（需要作为参数传递）
    bool isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo);

    /// 生成输出值存储指令（在返回块中调用）
    void generateOutputStoreInstructions(IRBuilder& builder);

    /// 生成新函数名
    std::string generateExtractedFunctionName();
};

} // namespace IRpass

