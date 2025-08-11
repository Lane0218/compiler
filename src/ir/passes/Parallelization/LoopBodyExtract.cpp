#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include "Debug.h"
#include "ir/analysis/LoopAnalysis.h"
#include <iostream>
#include <memory>

using namespace sysy;

namespace IRpass {

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "\n========== [LoopBodyExtract] 开始循环体提取 ==========\n";
    std::cout << "[LoopBodyExtract] 函数名: " << function->getName() << std::endl;

    // 清空之前的结果
    extractedLoops.clear();

    std::cout << "\n[LoopBodyExtract] 步骤1: 获取循环信息..." << std::endl;

    // 简化实现：检测基本的循环结构
    auto loops = detectSimpleLoops(function);
    if (loops.empty()) {
        std::cout << "[LoopBodyExtract] 未发现循环" << std::endl;
        return false;
    }

    std::cout << "[LoopBodyExtract] 发现 " << loops.size() << " 个循环" << std::endl;

    std::cout << "\n[LoopBodyExtract] 步骤2: 分析可并行性..." << std::endl;

    bool changed = false;
    Module* module = getModuleFromFunction(function);

    for (const auto& loopInfo : loops) {
        ParallelizationInfo parallelInfo;
        if (analyzeLoopParallelizability(loopInfo, parallelInfo)) {
            std::cout << "[LoopBodyExtract] 循环可并行化，开始提取..." << std::endl;

            auto extractedInfo = extractLoopBody(loopInfo, parallelInfo, module);
            if (extractedInfo.loopBodyFunction) {
                extractedLoops.push_back(extractedInfo);
                changed = true;
                std::cout << "[LoopBodyExtract] ✅ 成功提取循环体函数: "
                         << extractedInfo.loopBodyFunction->getName() << std::endl;
            }
        } else {
            std::cout << "[LoopBodyExtract] 循环不可并行化，跳过" << std::endl;
        }
    }

    std::cout << "\n========== [LoopBodyExtract] 处理完成 ==========\n";
    std::cout << "[LoopBodyExtract] 提取了 " << extractedLoops.size() << " 个循环体" << std::endl;
    std::cout << "[LoopBodyExtract] 结果: " << (changed ? "✅ 成功" : "❌ 无变化") << std::endl;
    return changed;
}

ExtractedParallelLoopInfo LoopBodyExtractPass::extractLoopBody(const SimpleLoopInfo& loop,
                                                              const ParallelizationInfo& parallelInfo,
                                                              Module* module) {
    ExtractedParallelLoopInfo extractedInfo;

    std::cout << "[LoopBodyExtract] 开始提取循环体..." << std::endl;

    // 分析捕获变量
    auto capturedVars = analyzeCapturedVariables(loop);
    std::cout << "[LoopBodyExtract] 分析到 " << capturedVars.size() << " 个捕获变量" << std::endl;

    // 创建循环体函数
    extractedInfo.loopBodyFunction = createLoopBodyFunction(loop, capturedVars, module);
    if (!extractedInfo.loopBodyFunction) {
        std::cout << "[LoopBodyExtract] ❌ 循环体函数创建失败" << std::endl;
        return extractedInfo;
    }

    // 创建并行体函数
    extractedInfo.parallelBodyFunction = createParallelBodyFunction(
        extractedInfo.loopBodyFunction, loop, parallelInfo, module);

    // 设置其他信息
    extractedInfo.capturedVars = capturedVars;
    extractedInfo.parallelInfo = parallelInfo;

    std::cout << "[LoopBodyExtract] ✅ 循环体提取完成" << std::endl;
    return extractedInfo;
}

std::vector<Value*> LoopBodyExtractPass::analyzeCapturedVariables(const SimpleLoopInfo& loop) {
    std::vector<Value*> capturedVars;

    std::cout << "[LoopBodyExtract] 分析捕获变量..." << std::endl;

    // 简化实现：分析循环体中使用但未在循环内定义的变量
    if (loop.body) {
        for (const auto& inst : loop.body->getInstructions()) {
            // 检查指令的操作数
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                Value* operand = inst->getOperand(i);
                if (operand && needsCapture(operand, loop)) {
                    // 避免重复添加
                    if (std::find(capturedVars.begin(), capturedVars.end(), operand) == capturedVars.end()) {
                        capturedVars.push_back(operand);
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 找到 " << capturedVars.size() << " 个需要捕获的变量" << std::endl;
    return capturedVars;
}

Function* LoopBodyExtractPass::createLoopBodyFunction(const SimpleLoopInfo& loop,
                                                          const std::vector<Value*>& capturedVars,
                                                          Module* module) {
    std::cout << "[LoopBodyExtract] 创建循环体函数..." << std::endl;

    // 简化实现：创建一个占位符函数
    std::string functionName = generateLoopBodyName(loop);

    // TODO: 实现真正的函数创建
    // 1. 创建函数类型（基于捕获变量）
    // 2. 创建函数对象
    // 3. 克隆循环体指令到新函数
    // 4. 处理参数映射和返回值

    std::cout << "[LoopBodyExtract] 函数名: " << functionName << std::endl;
    std::cout << "[LoopBodyExtract] ⚠️  函数创建逻辑尚未完全实现" << std::endl;

    return nullptr; // 暂时返回nullptr
}

Function* LoopBodyExtractPass::createParallelBodyFunction(Function* loopBodyFunc,
                                                              const SimpleLoopInfo& originalLoop,
                                                              const ParallelizationInfo& parallelInfo,
                                                              Module* module) {
    std::cout << "[LoopBodyExtract] 创建并行体函数..." << std::endl;

    // 简化实现：创建一个调用循环体函数的并行包装函数
    std::string functionName = generateParallelBodyName(originalLoop);

    // TODO: 实现真正的并行体函数创建
    // 1. 创建接受线程ID和工作范围的函数
    // 2. 在函数内调用循环体函数
    // 3. 处理线程同步和数据分块

    std::cout << "[LoopBodyExtract] 并行体函数名: " << functionName << std::endl;
    std::cout << "[LoopBodyExtract] ⚠️  并行体函数创建逻辑尚未完全实现" << std::endl;

    return nullptr; // 暂时返回nullptr
}

void LoopBodyExtractPass::cloneLoopBodyToFunction(const SimpleLoopInfo& loop,
                                                 Function* targetFunc,
                                                 const std::vector<Value*>& capturedVars) {
    std::cout << "[LoopBodyExtract] 克隆循环体到函数..." << std::endl;

    // TODO: 实现循环体克隆
    // 1. 遍历循环体中的所有指令
    // 2. 克隆每个指令到目标函数
    // 3. 更新值映射关系
    // 4. 处理参数和返回值

    std::cout << "[LoopBodyExtract] ⚠️  循环体克隆逻辑尚未完全实现" << std::endl;
}

void LoopBodyExtractPass::generateParallelBodyCode(sysy::Function* parallelFunc,
                                                  sysy::Function* loopBodyFunc,
                                                  const ParallelizationInfo& parallelInfo) {
    // TODO: 实现并行体代码生成
    std::cout << "[LoopBodyExtract] Generate parallel body code placeholder" << std::endl;
}

void LoopBodyExtractPass::handleReductionVariables(sysy::Function* parallelFunc,
                                                  const std::vector<sysy::Value*>& reductionVars,
                                                  const ParallelizationInfo& parallelInfo) {
    // TODO: 实现归约变量处理
    std::cout << "[LoopBodyExtract] Handle reduction variables placeholder" << std::endl;
}

// 这些方法已经在文件末尾重新实现了，删除重复定义

std::unique_ptr<Instruction> LoopBodyExtractPass::cloneInstruction(const Instruction* original,
                                                                       std::map<Value*, Value*>& valueMap) {
    std::cout << "[LoopBodyExtract] 克隆指令..." << std::endl;
    // TODO: 实现指令克隆
    // 1. 根据指令类型创建新指令
    // 2. 复制操作数（通过valueMap映射）
    // 3. 设置指令属性

    std::cout << "[LoopBodyExtract] ⚠️  指令克隆逻辑尚未完全实现" << std::endl;
    return nullptr;
}

void LoopBodyExtractPass::updateValueMapping(std::map<Value*, Value*>& valueMap,
                                            Value* oldValue, Value* newValue) {
    valueMap[oldValue] = newValue;
}

bool LoopBodyExtractPass::needsParameterPassing(Value* value, const SimpleLoopInfo& loop) {
    // TODO: 实现参数传递需求分析
    return false;
}

Type* LoopBodyExtractPass::getParameterType(Value* value) {
    return value ? value->getType() : nullptr;
}

void LoopBodyExtractPass::extractLoopBounds(const SimpleLoopInfo& loop, Function* parallelFunc,
                                           Value*& startParam, Value*& endParam) {
    std::cout << "[LoopBodyExtract] 提取循环边界..." << std::endl;
    // TODO: 实现循环边界提取
    // 1. 分析循环的起始和结束条件
    // 2. 创建对应的函数参数
    // 3. 设置参数的默认值

    startParam = nullptr;
    endParam = nullptr;
    std::cout << "[LoopBodyExtract] ⚠️  循环边界提取逻辑尚未完全实现" << std::endl;
}

// ParallelBodyExtractPass implementation
bool ParallelBodyExtractPass::runOnTarget(sysy::Function* function) {
    std::cout << "[ParallelBodyExtract] Processing function: " << function->getName() << std::endl;

    // TODO: 实现并行体提取逻辑
    std::cout << "[ParallelBodyExtract] Not implemented yet" << std::endl;
    return false;
}

void ParallelBodyExtractPass::createParallelVersion(ExtractedParallelLoopInfo& extractedInfo, sysy::Module* module) {
    // TODO: 实现并行版本创建
    std::cout << "[ParallelBodyExtract] Create parallel version placeholder" << std::endl;
}

void ParallelBodyExtractPass::generateChunkingCode(sysy::Function* parallelFunc, sysy::Function* loopBodyFunc,
                                                  const ParallelizationInfo& parallelInfo) {
    // TODO: 实现分块代码生成
    std::cout << "[ParallelBodyExtract] Generate chunking code placeholder" << std::endl;
}

void ParallelBodyExtractPass::generateReductionCode(sysy::Function* parallelFunc,
                                                   const std::vector<sysy::Value*>& reductionVars,
                                                   const ParallelizationInfo& parallelInfo) {
    // TODO: 实现归约代码生成
    std::cout << "[ParallelBodyExtract] Generate reduction code placeholder" << std::endl;
}

void ParallelBodyExtractPass::handlePrivateVariables(sysy::Function* parallelFunc,
                                                    const std::vector<sysy::Value*>& privateVars) {
    // TODO: 实现私有变量处理
    std::cout << "[ParallelBodyExtract] Handle private variables placeholder" << std::endl;
}

// === 辅助方法实现 ===

// 检测简单循环
std::vector<SimpleLoopInfo> LoopBodyExtractPass::detectSimpleLoops(Function* function) {
    std::vector<SimpleLoopInfo> loops;

    // 简化实现：查找包含回边的基本块
    for (auto& bb : function->getBasicBlocks()) {
        // 检查是否有回边（简化检测）
        bool hasBackEdge = false;
        for (auto* pred : bb->getPredecessors()) {
            // 简化判断：如果有前驱块，可能是循环
            hasBackEdge = true;
            break;
        }

        if (hasBackEdge && bb->getInstructions().size() > 1) {
            SimpleLoopInfo loop;
            loop.header = bb.get();
            loop.body = bb.get(); // 简化：假设头就是体
            loop.blocks.push_back(bb.get());
            loops.push_back(loop);
        }
    }

    return loops;
}

// 获取模块引用
Module* LoopBodyExtractPass::getModuleFromFunction(Function* function) {
    // 简化实现：通过函数的父模块获取
    // 注意：这里需要根据实际的IR结构来实现
    return nullptr; // TODO: 实现正确的模块获取
}

// 分析循环并行化可行性
bool LoopBodyExtractPass::analyzeLoopParallelizability(const SimpleLoopInfo& loop,
                                                      ParallelizationInfo& info) {
    std::cout << "[LoopBodyExtract] 分析循环并行化可行性..." << std::endl;

    // 简化实现：假设简单循环都可以并行化
    info.isParallelizable = true;
    info.strategy = ParallelStrategy::SimpleParallel;

    // TODO: 实现真正的依赖分析
    // - 检查循环携带依赖
    // - 分析归纳变量
    // - 检测归约操作

    return info.isParallelizable;
}

// 检查变量是否需要捕获
bool LoopBodyExtractPass::needsCapture(Value* value, const SimpleLoopInfo& loop) {
    if (!value) return false;

    // 简化实现：检查值是否在循环外定义
    if (auto* inst = dynamic_cast<Instruction*>(value)) {
        BasicBlock* defBlock = inst->getParent();
        // 如果定义在循环外，需要捕获
        return std::find(loop.blocks.begin(), loop.blocks.end(), defBlock) == loop.blocks.end();
    }

    // 常量和全局变量通常不需要捕获
    return false;
}

// 生成循环体函数名
std::string LoopBodyExtractPass::generateLoopBodyName(const SimpleLoopInfo& loop) {
    static int counter = 0;
    return "loop_body_" + std::to_string(counter++);
}

// 生成并行体函数名
std::string LoopBodyExtractPass::generateParallelBodyName(const SimpleLoopInfo& loop) {
    static int counter = 0;
    return "parallel_body_" + std::to_string(counter++);
}

} // namespace IRpass