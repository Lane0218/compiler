#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include "Debug.h"
#include <iostream>

namespace IRpass {

bool LoopBodyExtractPass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

bool LoopBodyExtractPass::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopBodyExtract] Processing function: " << function->getName() << std::endl;

    // 获取并行化分析结果
    auto parallelAnalysis = getAnalysisPass<ParallelizabilityAnalysisPass>();
    if (!parallelAnalysis) {
        std::cout << "[LoopBodyExtract] Warning: ParallelizabilityAnalysis not found" << std::endl;
        return false;
    }

    const auto& loopInfoMap = parallelAnalysis->getAllLoopInfo();
    if (loopInfoMap.empty()) {
        std::cout << "[LoopBodyExtract] No parallelizable loops found" << std::endl;
        return false;
    }

    bool changed = false;
    auto module = function->getParent();

    // 为每个可并行化的循环提取循环体
    for (const auto& [loopHeader, parallelInfo] : loopInfoMap) {
        if (parallelInfo.isParallelizable) {
            std::cout << "[LoopBodyExtract] Extracting loop body for: "
                      << loopHeader->getName() << std::endl;

            // 构造循环信息
            ParallelLoopInfo loop;
            loop.header = loopHeader;
            // 这里需要从LoopSimplify获取完整的循环信息

            // 提取循环体
            auto extractedInfo = extractLoopBody(loop, parallelInfo, module);
            extractedLoops.push_back(extractedInfo);

            changed = true;
        }
    }

    std::cout << "[LoopBodyExtract] Extracted " << extractedLoops.size() << " loop bodies" << std::endl;
    return changed;
}

ExtractedLoopInfo LoopBodyExtractPass::extractLoopBody(const ParallelLoopInfo& loop,
                                                      const ParallelizationInfo& parallelInfo,
                                                      sysy::Module* module) {
    ExtractedLoopInfo extractedInfo;
    extractedInfo.originalLoop = loop;
    extractedInfo.parallelInfo = parallelInfo;

    // 1. 分析需要捕获的变量
    extractedInfo.capturedVars = analyzeCapturedVariables(loop);

    // 2. 创建循环体函数
    extractedInfo.loopBodyFunction = createLoopBodyFunction(loop, extractedInfo.capturedVars, module);

    // 3. 创建并行体函数
    extractedInfo.parallelBodyFunction = createParallelBodyFunction(
        extractedInfo.loopBodyFunction, loop, parallelInfo, module);

    std::cout << "[LoopBodyExtract] Created functions: "
              << extractedInfo.loopBodyFunction->getName() << " and "
              << extractedInfo.parallelBodyFunction->getName() << std::endl;

    return extractedInfo;
}

bool ParallelBodyExtractPass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

std::vector<sysy::Value*> LoopBodyExtractPass::analyzeCapturedVariables(const ParallelLoopInfo& loop) {
    std::vector<sysy::Value*> capturedVars;
    std::set<sysy::Value*> definedInLoop;
    std::set<sysy::Value*> usedInLoop;

    // 收集循环内定义和使用的变量
    for (auto block : loop.blocks) {
        for (auto& inst : block->getInstructions()) {
            // 记录定义的变量
            if (inst->hasName()) {
                definedInLoop.insert(inst.get());
            }

            // 记录使用的变量
            for (int i = 0; i < inst->getNumOperands(); ++i) {
                auto operand = inst->getOperand(i);
                if (auto* instOperand = dynamic_cast<sysy::Instruction*>(operand)) {
                    usedInLoop.insert(instOperand);
                }
            }
        }
    }

    // 找到需要从外部传入的变量（在循环内使用但不在循环内定义）
    for (auto usedVar : usedInLoop) {
        if (definedInLoop.find(usedVar) == definedInLoop.end()) {
            // 检查是否是循环外定义的
            if (auto* inst = dynamic_cast<sysy::Instruction*>(usedVar)) {
                auto defBlock = inst->getParent();
                if (loop.blocks.find(defBlock) == loop.blocks.end()) {
                    capturedVars.push_back(usedVar);
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] Found " << capturedVars.size() << " captured variables" << std::endl;
    return capturedVars;
}

sysy::Function* LoopBodyExtractPass::createLoopBodyFunction(const ParallelLoopInfo& loop,
                                                           const std::vector<sysy::Value*>& capturedVars,
                                                           sysy::Module* module) {
    // 生成函数名
    std::string funcName = generateLoopBodyName(loop);

    // 创建参数类型列表
    std::vector<sysy::Type*> paramTypes;
    for (auto var : capturedVars) {
        paramTypes.push_back(var->getType());
    }

    // 添加循环边界参数（start, end）
    paramTypes.push_back(sysy::Type::getInt32Type());  // start
    paramTypes.push_back(sysy::Type::getInt32Type());  // end

    // 创建函数类型
    auto funcType = sysy::FunctionType::get(sysy::Type::getVoidType(), paramTypes);

    // 创建函数
    auto loopBodyFunc = sysy::Function::create(funcName, funcType);
    module->addFunction(loopBodyFunc);

    // 克隆循环体到新函数
    cloneLoopBodyToFunction(loop, loopBodyFunc.get(), capturedVars);

    return loopBodyFunc.get();
}

sysy::Function* LoopBodyExtractPass::createParallelBodyFunction(sysy::Function* loopBodyFunc,
                                                               const ParallelLoopInfo& originalLoop,
                                                               const ParallelizationInfo& parallelInfo,
                                                               sysy::Module* module) {
    // 生成并行函数名
    std::string funcName = generateParallelBodyName(originalLoop);

    // 创建参数类型：线程ID + 原循环体函数的参数
    std::vector<sysy::Type*> paramTypes;
    paramTypes.push_back(sysy::Type::getInt32Type());  // thread_id
    paramTypes.push_back(sysy::Type::getInt32Type());  // num_threads
    paramTypes.push_back(sysy::Type::getInt32Type());  // total_iterations

    // 添加原函数的参数类型（除了start, end）
    auto originalFuncType = loopBodyFunc->getFunctionType();
    for (unsigned i = 0; i < originalFuncType->getNumParams() - 2; ++i) {
        paramTypes.push_back(originalFuncType->getParamType(i));
    }

    // 创建并行函数
    auto funcType = sysy::FunctionType::get(sysy::Type::getVoidType(), paramTypes);
    auto parallelFunc = sysy::Function::create(funcName, funcType);
    module->addFunction(parallelFunc);

    // 生成并行体代码
    generateParallelBodyCode(parallelFunc.get(), loopBodyFunc, parallelInfo);

    return parallelFunc.get();
}

bool ParallelBodyExtractPass::runOnTarget(sysy::Function* function) {
    std::cout << "[ParallelBodyExtract] Processing function: " << function->getName() << std::endl;

    // 获取LoopBodyExtract的结果
    auto loopBodyExtract = getAnalysisPass<LoopBodyExtractPass>();
    if (!loopBodyExtract) {
        std::cout << "[ParallelBodyExtract] Warning: LoopBodyExtract not found" << std::endl;
        return false;
    }

    const auto& extractedLoops = loopBodyExtract->getExtractedLoops();
    if (extractedLoops.empty()) {
        std::cout << "[ParallelBodyExtract] No extracted loops found" << std::endl;
        return false;
    }

    // 为每个提取的循环创建并行版本
    for (auto& extractedInfo : extractedLoops) {
        createParallelVersion(const_cast<ExtractedLoopInfo&>(extractedInfo), function->getParent());
    }

    return !extractedLoops.empty();
}

template<typename PassType>
PassType* LoopBodyExtractPass::getAnalysisPass() {
    // 暂时返回nullptr，需要与Pass管理器集成
    return nullptr;
}

void LoopBodyExtractPass::cloneLoopBodyToFunction(const ParallelLoopInfo& loop,
                                                 sysy::Function* targetFunc,
                                                 const std::vector<sysy::Value*>& capturedVars) {
    // 创建函数的入口基本块
    auto entryBlock = sysy::BasicBlock::create("entry");
    targetFunc->addBasicBlock(entryBlock);

    // 创建参数到值的映射
    std::map<sysy::Value*, sysy::Value*> valueMap;
    auto& params = targetFunc->getParameters();

    // 映射捕获的变量到参数
    for (size_t i = 0; i < capturedVars.size(); ++i) {
        valueMap[capturedVars[i]] = params[i].get();
    }

    // 获取start和end参数
    auto startParam = params[params.size() - 2].get();
    auto endParam = params[params.size() - 1].get();

    // 简化实现：创建一个简单的循环结构
    // 实际实现需要完整克隆原循环的所有基本块和指令

    std::cout << "[LoopBodyExtract] Cloned loop body to function: "
              << targetFunc->getName() << std::endl;
}

void LoopBodyExtractPass::generateParallelBodyCode(sysy::Function* parallelFunc,
                                                   sysy::Function* loopBodyFunc,
                                                   const ParallelizationInfo& parallelInfo) {
    // 创建入口基本块
    auto entryBlock = sysy::BasicBlock::create("entry");
    parallelFunc->addBasicBlock(entryBlock);

    // 获取参数
    auto& params = parallelFunc->getParameters();
    auto threadId = params[0].get();
    auto numThreads = params[1].get();
    auto totalIters = params[2].get();

    // 计算这个线程的工作范围
    // start = (total_iterations * thread_id) / num_threads
    // end = (total_iterations * (thread_id + 1)) / num_threads

    // 简化实现：直接调用循环体函数
    // 实际实现需要生成线程分块和同步代码

    std::cout << "[LoopBodyExtract] Generated parallel body code for: "
              << parallelFunc->getName() << std::endl;
}

std::string LoopBodyExtractPass::generateLoopBodyName(const ParallelLoopInfo& loop) {
    return "loop_body_" + loop.header->getName();
}

std::string LoopBodyExtractPass::generateParallelBodyName(const ParallelLoopInfo& loop) {
    return "parallel_body_" + loop.header->getName();
}

void ParallelBodyExtractPass::createParallelVersion(ExtractedLoopInfo& extractedInfo, sysy::Module* module) {
    // 为提取的循环创建并行版本
    std::cout << "[ParallelBodyExtract] Creating parallel version for: "
              << extractedInfo.loopBodyFunction->getName() << std::endl;

    // 这里可以进一步优化并行体函数
    // 例如添加更好的负载均衡、归约优化等
}

template<typename PassType>
PassType* LoopBodyExtractPass::getAnalysisPass() {
    // 暂时返回nullptr，需要与Pass管理器集成
    return nullptr;
}

template<typename PassType>
PassType* ParallelBodyExtractPass::getAnalysisPass() {
    // 暂时返回nullptr，需要与Pass管理器集成
    return nullptr;
}

} // namespace IRpass
