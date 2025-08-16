#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <set>

namespace IRpass {

// 前置声明
struct MemoryAccess;
struct AffineIndex;
enum class ReductionType;

// 完善的循环信息结构
struct SimpleLoopInfo {
    // 核心循环块
    sysy::BasicBlock* header = nullptr;      // 循环头（条件检查块）
    sysy::BasicBlock* body = nullptr;        // 循环体（主要计算块）
    sysy::BasicBlock* latch = nullptr;       // 循环回边块（通常包含循环变量更新）
    sysy::BasicBlock* preheader = nullptr;   // 循环前置块（循环外的前驱）

    // 出口处理
    std::vector<sysy::BasicBlock*> exitBlocks;    // 循环出口块（循环外的后继）
    std::vector<sysy::BasicBlock*> exitingBlocks; // 可能退出循环的块

    // 循环结构
    std::vector<sysy::BasicBlock*> blocks;   // 所有循环内的块

    // 循环属性
    bool isSimpleLoop = false;               // 是否为简单循环（单一入口、出口）
    bool hasMultipleExits = false;           // 是否有多个出口
    int loopDepth = 1;                       // 循环嵌套深度

    // 辅助方法
    bool isValid() const {
        return header != nullptr && body != nullptr;
    }

    bool hasPreheader() const {
        return preheader != nullptr;
    }

    bool hasLatch() const {
        return latch != nullptr;
    }
};

// 循环体提取信息
struct ExtractedParallelLoopInfo {
    sysy::Function* loopBodyFunction = nullptr;      // 提取的循环体函数
    sysy::Function* parallelBodyFunction = nullptr;  // 并行执行函数
    std::vector<sysy::Value*> capturedVars; // 捕获的变量
    std::vector<sysy::Type*> paramTypes;    // 参数类型
    sysy::BasicBlock* originalLoopHeader = nullptr;  // 原始循环头指针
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

    // PHI指令分析方法
    PhiAnalysisResult analyzePhiInstructions(const SimpleLoopInfo& loop);
    bool isLoopStructureValid(const SimpleLoopInfo& loop);
    sysy::Value* findInductionVariable(const SimpleLoopInfo& loop);
    sysy::Value* findGeneralInductionVariable(const SimpleLoopInfo& loop, sysy::Value* mainInductionVar);
    bool isPhiInstruction(sysy::Value* value);
    bool isBasicInductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);
    bool isGeneralInductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);
    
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

    // 依赖分析方法
    bool hasLoopCarriedDependencies(const SimpleLoopInfo& loop);
    bool hasComplexControlFlow(const SimpleLoopInfo& loop);
    bool mayAlias(sysy::Value* addr1, sysy::Value* addr2);
    bool hasArrayIndexDependency(sysy::Value* storeAddr, sysy::Value* loadAddr);

    // 新增：归约变量分析方法
    std::vector<sysy::Value*> findReductionVariables(const SimpleLoopInfo& loop);
    bool isReductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);
    bool isReductionUpdate(sysy::Instruction* inst, sysy::Value* phi);

    // 新增：内存访问分析方法
    void collectMemoryAccessesFromLoop(const SimpleLoopInfo& loop, std::vector<MemoryAccess>& accesses);
    void groupAccessesByBase(const std::vector<MemoryAccess>& accesses, std::map<sysy::Value*, std::vector<MemoryAccess*>>& baseGroups);
    bool hasLoopCarriedDependenceInGroup(const std::vector<MemoryAccess*>& accesses, sysy::Value* inductionVar, const std::vector<sysy::Value*>& reductionVars);
    bool isAccessToReductionVar(MemoryAccess* access, sysy::Value* reductionVar);

    // 新增：循环检测方法（使用现有LoopInfo系统）
    std::vector<SimpleLoopInfo> detectSimpleLoopsByNaming(sysy::Function* function); // 原实现重命名
    void convertLoopToSimpleLoop(const Loop* loop, SimpleLoopInfo& simpleLoop);
    int calculateLoopDepth(const Loop* loop);

    // 注意：循环层次分析应该使用现有的LoopInfo系统，而不是重新实现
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
