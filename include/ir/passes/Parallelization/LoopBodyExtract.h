#pragma once

#include "IRPassManager.h"
#include "IR.h"
#include "passes/Parallelization/LoopSimplify.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <set>

namespace IRpass {

// 简化的循环信息结构
struct SimpleLoopInfo {
    sysy::BasicBlock* header = nullptr;
    sysy::BasicBlock* body = nullptr;
    sysy::BasicBlock* exit = nullptr;
    sysy::BasicBlock* preheader = nullptr;
    sysy::BasicBlock* latch = nullptr;
    std::vector<sysy::BasicBlock*> exitBlocks;
    std::vector<sysy::BasicBlock*> blocks;
    bool isSimpleLoop = true;
    bool hasMultipleExits = false;
    int loopDepth = 1;

    // 检查循环结构是否有效
    bool isValid() const {
        return header && body;
    }
};

// 循环体提取信息
struct ExtractedParallelLoopInfo {
    sysy::Function* loopBodyFunction = nullptr;      // 提取的循环体函数
    sysy::Function* parallelBodyFunction = nullptr;  // 并行执行函数
    std::vector<sysy::Value*> capturedVars; // 捕获的变量
    std::vector<sysy::Type*> paramTypes;    // 参数类型
    const LoopInfo* originalLoop = nullptr;          // 原始循环信息指针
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
    ExtractedParallelLoopInfo extractLoopBody(const SimpleLoopInfo& loop, const ParallelizationInfo& parallelInfo,
                                     sysy::Module* module);

    // 分析需要捕获的变量
    std::vector<sysy::Value*> analyzeCapturedVariables(const SimpleLoopInfo& loop);

    // 创建循环体函数
    sysy::Function* createLoopBodyFunction(const SimpleLoopInfo& loop,
                                          const std::vector<sysy::Value*>& capturedVars,
                                          sysy::Module* module);

    // 创建并行体函数
    sysy::Function* createParallelBodyFunction(sysy::Function* loopBodyFunc,
                                              const SimpleLoopInfo& originalLoop,
                                              const ParallelizationInfo& parallelInfo,
                                              sysy::Module* module);

    // 克隆循环体到新函数
    void cloneLoopBodyToFunction(const SimpleLoopInfo& loop, sysy::Function* targetFunc,
                                const std::vector<sysy::Value*>& capturedVars);
    
    // 生成并行体代码
    void generateParallelBodyCode(sysy::Function* parallelFunc, sysy::Function* loopBodyFunc,
                                 const ParallelizationInfo& parallelInfo);
    
    // 处理归约变量
    void handleReductionVariables(sysy::Function* parallelFunc, 
                                 const std::vector<sysy::Value*>& reductionVars,
                                 const ParallelizationInfo& parallelInfo);
    
    // 辅助函数
    std::string generateLoopBodyName(const SimpleLoopInfo& loop);
    std::string generateParallelBodyName(const SimpleLoopInfo& loop);

    // 新增的辅助方法
    std::vector<SimpleLoopInfo> detectSimpleLoops(sysy::Function* function);
    sysy::Module* getModuleFromFunction(sysy::Function* function);
    bool analyzeLoopParallelizability(const SimpleLoopInfo& loop, ParallelizationInfo& info);
    bool needsCapture(sysy::Value* value, const SimpleLoopInfo& loop);
    
    // 值映射和指令克隆
    std::unique_ptr<sysy::Instruction> cloneInstruction(const sysy::Instruction* original,
                                                       std::map<sysy::Value*, sysy::Value*>& valueMap);

    void updateValueMapping(std::map<sysy::Value*, sysy::Value*>& valueMap,
                           sysy::Value* oldValue, sysy::Value* newValue);
    
    // 参数传递分析
    bool needsParameterPassing(sysy::Value* value, const SimpleLoopInfo& loop);
    sysy::Type* getParameterType(sysy::Value* value);

    // 循环边界处理
    void extractLoopBounds(const SimpleLoopInfo& loop, sysy::Function* parallelFunc,
                          sysy::Value*& startParam, sysy::Value*& endParam);

    // 移植的并行性检查方法
    bool hasLoopCarriedDependencies(const SimpleLoopInfo& loop);
    bool hasComplexControlFlow(const SimpleLoopInfo& loop);
    bool mayAlias(sysy::Value* addr1, sysy::Value* addr2);
    bool hasArrayIndexDependency(sysy::Value* storeAddr, sysy::Value* loadAddr);
    bool isLoopStructureValid(const SimpleLoopInfo& loop);
    bool isPhiInstruction(sysy::Value* value);
    sysy::Value* findInductionVariable(const SimpleLoopInfo& loop);
    sysy::Value* findGeneralInductionVariable(const SimpleLoopInfo& loop, sysy::Value* mainInductionVar);
    bool isBasicInductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);
    bool isGeneralInductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);

    // PHI分析结果结构（前向声明）
    struct PhiAnalysisResult {
        bool isValid = false;
        int phiCount = 0;
        sysy::Value* inductionVar = nullptr;
        sysy::Value* generalInductionVar = nullptr;
        std::vector<sysy::Value*> allPhiInsts;
        std::vector<std::string> analysisReasons;
    };

    PhiAnalysisResult analyzePhiInstructions(const SimpleLoopInfo& loop);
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
