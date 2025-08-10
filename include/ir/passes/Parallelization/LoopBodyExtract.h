#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/passes/Parallelization/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <set>

namespace IRpass {

// 循环体提取信息
struct ExtractedParallelLoopInfo {
    sysy::Function* loopBodyFunction;      // 提取的循环体函数
    sysy::Function* parallelBodyFunction;  // 并行执行函数
    std::vector<sysy::Value*> capturedVars; // 捕获的变量
    std::vector<sysy::Type*> paramTypes;    // 参数类型
    ParallelLoopInfo originalLoop;                  // 原始循环信息
    ParallelizationInfo parallelInfo;      // 并行化信息
};

// 循环体提取Pass
class LoopBodyExtractPass : public GenericPass<sysy::Function> {
public:
    LoopBodyExtractPass() : GenericPass<sysy::Function>("LoopBodyExtract") {}
    
    bool runOnTarget(sysy::Function* function) override;
    
    // 获取提取的循环信息
    const std::vector<ExtractedParallelLoopInfo>& getExtractedLoops() const { 
        return extractedLoops; 
    }
    
private:
    std::vector<ExtractedParallelLoopInfo> extractedLoops;
    
    // 提取单个循环体
    ExtractedParallelLoopInfo extractLoopBody(const ParallelLoopInfo& loop, const ParallelizationInfo& parallelInfo,
                                     sysy::Module* module);

    // 分析需要捕获的变量
    std::vector<sysy::Value*> analyzeCapturedVariables(const ParallelLoopInfo& loop);

    // 创建循环体函数
    sysy::Function* createLoopBodyFunction(const ParallelLoopInfo& loop,
                                          const std::vector<sysy::Value*>& capturedVars,
                                          sysy::Module* module);

    // 创建并行体函数
    sysy::Function* createParallelBodyFunction(sysy::Function* loopBodyFunc,
                                              const ParallelLoopInfo& originalLoop,
                                              const ParallelizationInfo& parallelInfo,
                                              sysy::Module* module);

    // 克隆循环体到新函数
    void cloneLoopBodyToFunction(const ParallelLoopInfo& loop, sysy::Function* targetFunc,
                                const std::vector<sysy::Value*>& capturedVars);
    
    // 生成并行体代码
    void generateParallelBodyCode(sysy::Function* parallelFunc, sysy::Function* loopBodyFunc,
                                 const ParallelizationInfo& parallelInfo);
    
    // 处理归约变量
    void handleReductionVariables(sysy::Function* parallelFunc, 
                                 const std::vector<sysy::Value*>& reductionVars,
                                 const ParallelizationInfo& parallelInfo);
    
    // 辅助函数
    std::string generateLoopBodyName(const ParallelLoopInfo& loop);
    std::string generateParallelBodyName(const ParallelLoopInfo& loop);
    
    // 值映射和指令克隆
    std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* original,
                                                       std::map<sysy::Value*, sysy::Value*>& valueMap);
    
    void updateValueMapping(std::map<sysy::Value*, sysy::Value*>& valueMap,
                           sysy::Value* oldValue, sysy::Value* newValue);
    
    // 参数传递分析
    bool needsParameterPassing(sysy::Value* value, const ParallelLoopInfo& loop);
    sysy::Type* getParameterType(sysy::Value* value);

    // 循环边界处理
    void extractLoopBounds(const ParallelLoopInfo& loop, sysy::Function* parallelFunc,
                          sysy::Value*& startParam, sysy::Value*& endParam);
};

// 并行体生成Pass
class ParallelBodyExtractPass : public GenericPass<sysy::Function> {
public:
    ParallelBodyExtractPass() : GenericPass<sysy::Function>("ParallelBodyExtract") {}
    
    bool runOnTarget(sysy::Function* function) override;
    
private:
    // 为每个提取的循环体创建并行版本
    void createParallelVersion(ExtractedParallelLoopInfo& extractedInfo, sysy::Module* module);
    
    // 生成线程分块代码
    void generateChunkingCode(sysy::Function* parallelFunc, sysy::Function* loopBodyFunc,
                             const ParallelizationInfo& parallelInfo);
    
    // 生成归约合并代码
    void generateReductionCode(sysy::Function* parallelFunc,
                              const std::vector<sysy::Value*>& reductionVars,
                              const ParallelizationInfo& parallelInfo);
    
    // 处理私有变量
    void handlePrivateVariables(sysy::Function* parallelFunc,
                               const std::vector<sysy::Value*>& privateVars);
};

} // namespace IRpass
