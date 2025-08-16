#pragma once

#include "ir/IRPassManager.h"
#include "ir/IR.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include <vector>
#include <map>
#include <set>
#include <unordered_set>
#include <unordered_map>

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
                                              sysy::Module* module,
                                              const std::vector<sysy::Value*>& capturedVars);

    // 克隆循环体到新函数
    void cloneLoopBodyToFunction(const SimpleLoopInfo& loop, sysy::Function* targetFunc,
                                const std::vector<sysy::Value*>& capturedVars);
    
    // 生成并行体代码
    void generateParallelBodyCode(sysy::Function* parallelFunc, sysy::Function* loopBodyFunc,
                                 const ParallelizationInfo& parallelInfo,
                                 const SimpleLoopInfo& originalLoop,
                                 const std::vector<sysy::Value*>& capturedVars,
                                 sysy::Module* module);
    
    // 处理归约变量
    void handleReductionVariables(sysy::Function* parallelFunc, 
                                 const std::vector<sysy::Value*>& reductionVars,
                                 const ParallelizationInfo& parallelInfo);
    
    // 辅助函数
    std::string generateLoopBodyName(const SimpleLoopInfo& loop);
    std::string generateParallelBodyName(const SimpleLoopInfo& loop);
    std::string generateCallBlockName(const SimpleLoopInfo& loop);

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
    bool isGeneralInductionCandidate(sysy::Value* value, const SimpleLoopInfo& loop);
    
    // 值映射和指令克隆
    sysy::Instruction* cloneInstructionWithMapping(sysy::Instruction* original,
                                                  std::map<sysy::Value*, sysy::Value*>& valueMap,
                                                  sysy::IRBuilder& builder);

    void updateValueMapping(std::map<sysy::Value*, sysy::Value*>& valueMap,
                           sysy::Value* oldValue, sysy::Value* newValue);

    // 按照参考实现的循环体移动方法
    void moveLoopBodyToFunction(const SimpleLoopInfo& loop,
                               sysy::Function* targetFunc,
                               const std::vector<sysy::Value*>& capturedVars,
                               sysy::Module* module);

    // 重建原循环，用调用替换循环体
    void rebuildOriginalLoop(const SimpleLoopInfo& loop,
                            sysy::Function* loopBodyFunc,
                            sysy::Module* module);

    // 创建callBlock替换被移动的循环体（调用并行体函数）
    void createCallBlockToReplaceMovedBody(const SimpleLoopInfo& loop,
                                          sysy::Function* parallelBodyFunc,
                                          sysy::Module* module,
                                          const std::unordered_map<sysy::Value*, sysy::Value*>& arg2val,
                                          const std::vector<sysy::Value*>& capturedVars);
    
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

    // 基于参考实现的关键依赖检查函数
    bool checkInstUsedByOuter(sysy::Function* func, const SimpleLoopInfo& loop,
                             sysy::Value* indVar, sysy::Value* giv,
                             std::unordered_set<sysy::Value*>& allowedToBeUsedByOuter);
    bool checkGivUsedByOuter(sysy::Value* giv, const SimpleLoopInfo& loop);
    bool checkGivUsedByOtherInner(sysy::Value* giv, const SimpleLoopInfo& loop, bool& error);
    bool matchAddRec(sysy::Value* giv, sysy::BasicBlock* latch, std::unordered_set<sysy::Value*>& values);

    // 基于参考实现的参数映射系统
    bool buildBodyFunc(sysy::Function* func, const SimpleLoopInfo& loop, sysy::Value* indVar,
                      sysy::Value* giv, sysy::Module* module, sysy::Function*& bodyFunc,
                      std::unordered_map<sysy::Value*, sysy::Value*>& arg2val);
    bool rebuildFunc(sysy::Function* func, const SimpleLoopInfo& loop, sysy::Function* bodyFunc,
                    sysy::Value* giv, const std::unordered_map<sysy::Value*, sysy::Value*>& arg2val);
    void mapOperandInLoopToLoopBodyArgument(const SimpleLoopInfo& loop, sysy::Function* bodyFunc,
                                           std::unordered_map<sysy::Value*, sysy::Value*>& val2arg);
    void replaceOperandInLoopWithArg(const SimpleLoopInfo& loop,
                                   const std::unordered_map<sysy::Value*, sysy::Value*>& val2arg,
                                   std::unordered_map<sysy::Value*, sysy::Value*>& arg2val);

    // 借鉴LoopSimplify的块位置调整方法
    sysy::BasicBlock* createCallBlockBefore(sysy::Function* function, sysy::BasicBlock* callBlock, sysy::BasicBlock* beforeBlock);

    // 移除不再需要的循环头
    void removeObsoleteLoopHeader(sysy::Function* function, const SimpleLoopInfo& loop);

    // 参数存储和传递机制（参考reference实现）
    sysy::Value* createGlobalParameterStorage(sysy::Module* module, sysy::Value* parameter);
    void fixGivPhiNode(sysy::Value* giv, sysy::Value* callInst, const SimpleLoopInfo& loop);

    // 循环边界分析
    std::pair<sysy::Value*, sysy::Value*> analyzeLoopBounds(const SimpleLoopInfo& loop);

    // 修复统一出口的返回值
    void fixExitBlockReturnValue(sysy::BasicBlock* exitBlock, sysy::Value* parallelCallResult, const SimpleLoopInfo& loop);

    // 在整个函数中替换对PHI节点的引用为并行体函数调用结果
    void replacePhiUsageInEntireFunction(sysy::Function* func, sysy::Value* parallelCallResult, const SimpleLoopInfo& loop);



    // 参数传递系统方法
    void buildPayloadSystem(sysy::Function* parallelFunc,
                           sysy::Function* loopBodyFunc,
                           const std::vector<sysy::Value*>& capturedVars,
                           sysy::Module* module);
    size_t getTypeSize(sysy::Type* type);
    size_t alignTo(size_t value, size_t align);
    int getUniquePayloadId();

    // 运行时函数支持方法
    sysy::Function* getOrCreateParallelForFunction(sysy::Module* module);
    void replaceLoopWithParallelCall(const SimpleLoopInfo& loop,
                                   sysy::Function* parallelBodyFunc,
                                   const ParallelizationInfo& parallelInfo,
                                   sysy::Module* module);

    // 新增：辅助函数声明
    sysy::Value* stripToBaseObject(sysy::Value* addr);
    bool isDistinctObjects(sysy::Value* obj1, sysy::Value* obj2);
    AffineIndex extractAffineIndex(sysy::Value* addr, sysy::Value* inductionVar);
    bool hasLoopCarriedDependence(const AffineIndex& write, const AffineIndex& read, sysy::Value* inductionVar);

    // 循环检测方法（使用现有LoopInfo系统）
    std::vector<SimpleLoopInfo> detectSimpleLoopsByNaming(sysy::Function* function);
    void convertLoopToSimpleLoop(const Loop* loop, SimpleLoopInfo& simpleLoop);
    int calculateLoopDepth(const Loop* loop);

    // 内存访问分析
    void collectMemoryAccessesFromLoop(const SimpleLoopInfo& loop, std::vector<MemoryAccess>& accesses);
    void groupAccessesByBase(const std::vector<MemoryAccess>& accesses, std::map<sysy::Value*, std::vector<MemoryAccess*>>& baseGroups);
    bool hasLoopCarriedDependenceInGroup(const std::vector<MemoryAccess*>& accesses, sysy::Value* inductionVar, const std::vector<sysy::Value*>& reductionVars);
    bool isAccessToReductionVar(MemoryAccess* access, sysy::Value* reductionVar);

    // 归约变量分析
    std::vector<sysy::Value*> findReductionVariables(const SimpleLoopInfo& loop);
    bool isReductionVariable(sysy::Value* phi, const SimpleLoopInfo& loop);
    bool isReductionUpdate(sysy::Instruction* inst, sysy::Value* phi);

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
