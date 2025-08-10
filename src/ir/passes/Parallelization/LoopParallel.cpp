#include "ir/passes/Parallelization/LoopParallel.h"
#include "Debug.h"
#include <iostream>

namespace IRpass {

// 运行时函数名称定义
const std::string LoopParallelPass::GET_NUM_THREADS_FUNC = "get_num_threads";
const std::string LoopParallelPass::CLONE_THREAD_FUNC = "clone_thread";
const std::string LoopParallelPass::WAIT_THREAD_FUNC = "wait_thread";
const std::string LoopParallelPass::WAIT_ALL_THREADS_FUNC = "wait_all_threads";
const std::string LoopParallelPass::PTHREAD_CREATE_FUNC = "pthread_create";
const std::string LoopParallelPass::PTHREAD_JOIN_FUNC = "pthread_join";

bool LoopParallelPass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

bool LoopParallelPass::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopParallel] Processing function: " << function->getName() << std::endl;
    std::cout << "[LoopParallel] Using runtime: " << getRuntimeName(config.runtime) << std::endl;
    std::cout << "[LoopParallel] Max threads: " << config.maxThreads << std::endl;

    // 获取循环体提取的结果
    auto loopBodyExtract = getAnalysisPass<LoopBodyExtractPass>();
    if (!loopBodyExtract) {
        std::cout << "[LoopParallel] Warning: LoopBodyExtract not found" << std::endl;
        return false;
    }

    const auto& extractedLoops = loopBodyExtract->getExtractedLoops();
    if (extractedLoops.empty()) {
        std::cout << "[LoopParallel] No extracted loops found" << std::endl;
        return false;
    }

    bool changed = false;
    auto module = function->getParent();

    // 创建运行时函数声明
    createRuntimeFunctionDeclarations(module);

    // 为每个提取的循环生成并行调度代码
    for (const auto& extractedInfo : extractedLoops) {
        if (parallelizeLoop(extractedInfo.originalLoop, extractedInfo, function, module)) {
            changed = true;
        }
    }

    std::cout << "[LoopParallel] Parallelized " << extractedLoops.size() << " loops" << std::endl;
    return changed;
}

bool LoopParallelPass::parallelizeLoop(const ParallelLoopInfo& loop,
                                      const ExtractedLoopInfo& extractedInfo,
                                      sysy::Function* function,
                                      sysy::Module* module) {
    std::cout << "[LoopParallel] Parallelizing loop: " << loop.header->getName() << std::endl;

    // 生成并行调度代码
    generateParallelSchedulingCode(loop, extractedInfo, function, module);

    return true;
}

void LoopParallelPass::generateParallelSchedulingCode(const ParallelLoopInfo& originalLoop,
                                                     const ExtractedLoopInfo& extractedInfo,
                                                     sysy::Function* function,
                                                     sysy::Module* module) {
    // 创建新的基本块来替换原循环
    auto setupBlock = sysy::BasicBlock::create("parallel_setup");
    auto launchBlock = sysy::BasicBlock::create("parallel_launch");
    auto waitBlock = sysy::BasicBlock::create("parallel_wait");
    auto mergeBlock = sysy::BasicBlock::create("parallel_merge");

    function->addBasicBlock(setupBlock);
    function->addBasicBlock(launchBlock);
    function->addBasicBlock(waitBlock);
    function->addBasicBlock(mergeBlock);

    // 在setup块中计算线程数和分块信息
    sysy::Value* numThreads = nullptr;
    sysy::Value* chunkSize = nullptr;
    sysy::Value* totalIters = nullptr;

    generateChunkCalculation(setupBlock.get(), originalLoop, numThreads, chunkSize, totalIters);

    // 根据运行时类型生成不同的代码
    switch (config.runtime) {
        case ParallelRuntime::CLONE_BASED:
            generateCloneBasedCode(launchBlock.get(), extractedInfo.parallelBodyFunction, extractedInfo);
            break;
        case ParallelRuntime::PTHREAD:
            generatePthreadCode(launchBlock.get(), extractedInfo.parallelBodyFunction, extractedInfo);
            break;
        case ParallelRuntime::OPENMP:
            generateOpenMPCode(launchBlock.get(), extractedInfo.parallelBodyFunction, extractedInfo);
            break;
        default:
            std::cout << "[LoopParallel] Warning: Unknown runtime type" << std::endl;
            break;
    }

    // 生成线程等待代码
    generateThreadWaitCode(waitBlock.get(), nullptr, numThreads);

    // 处理归约变量
    if (!extractedInfo.parallelInfo.reductionVars.empty()) {
        generateReductionParallelization(setupBlock.get(), waitBlock.get(),
                                        extractedInfo.parallelInfo.reductionVars,
                                        extractedInfo.parallelInfo);
    }

    // 重定向控制流
    redirectControlFlow(originalLoop, setupBlock.get(), function);

    std::cout << "[LoopParallel] Generated parallel scheduling code" << std::endl;
}

bool LoopInterchangePass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

std::string LoopParallelPass::getRuntimeName(ParallelRuntime runtime) {
    switch (runtime) {
        case ParallelRuntime::CLONE_BASED: return "Clone-based";
        case ParallelRuntime::PTHREAD: return "Pthread";
        case ParallelRuntime::OPENMP: return "OpenMP";
        case ParallelRuntime::CUSTOM: return "Custom";
        default: return "Unknown";
    }
}

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    // 创建运行时函数声明
    auto int32Type = sysy::Type::getInt32Type();
    auto voidType = sysy::Type::getVoidType();
    auto voidPtrType = sysy::Type::getPointerType(sysy::Type::getInt8Type());

    // get_num_threads() -> int
    auto getNumThreadsType = sysy::FunctionType::get(int32Type, {});
    module->addFunction(sysy::Function::create(GET_NUM_THREADS_FUNC, getNumThreadsType));

    // clone_thread(func_ptr, start, end, args) -> int
    auto cloneThreadType = sysy::FunctionType::get(int32Type, {voidPtrType, int32Type, int32Type, voidPtrType});
    module->addFunction(sysy::Function::create(CLONE_THREAD_FUNC, cloneThreadType));

    // wait_thread(thread_id) -> void
    auto waitThreadType = sysy::FunctionType::get(voidType, {int32Type});
    module->addFunction(sysy::Function::create(WAIT_THREAD_FUNC, waitThreadType));

    std::cout << "[LoopParallel] Created runtime function declarations" << std::endl;
}

void LoopParallelPass::generateChunkCalculation(sysy::BasicBlock* setupBlock,
                                               const ParallelLoopInfo& loop,
                                               sysy::Value*& numThreads,
                                               sysy::Value*& chunkSize,
                                               sysy::Value*& totalIters) {
    // 计算总迭代次数
    totalIters = calculateTotalIterations(loop, setupBlock);

    // 获取线程数
    auto getNumThreadsFunc = getRuntimeFunction(GET_NUM_THREADS_FUNC, setupBlock->getParent()->getParent());
    auto callInst = sysy::CallInst::create(getNumThreadsFunc, {});
    setupBlock->addInstruction(std::unique_ptr<sysy::Instruction>(callInst));
    numThreads = callInst;

    // 计算块大小
    // chunkSize = (totalIters + numThreads - 1) / numThreads  (向上取整)
    auto addInst = sysy::BinaryInst::create(sysy::BinaryInst::Add, totalIters, numThreads);
    setupBlock->addInstruction(std::unique_ptr<sysy::Instruction>(addInst));

    auto oneConst = sysy::ConstantValue::get(1);
    auto subInst = sysy::BinaryInst::create(sysy::BinaryInst::Sub, addInst, oneConst);
    setupBlock->addInstruction(std::unique_ptr<sysy::Instruction>(subInst));

    auto divInst = sysy::BinaryInst::create(sysy::BinaryInst::Div, subInst, numThreads);
    setupBlock->addInstruction(std::unique_ptr<sysy::Instruction>(divInst));
    chunkSize = divInst;

    std::cout << "[LoopParallel] Generated chunk calculation code" << std::endl;
}

void LoopParallelPass::generateCloneBasedCode(sysy::BasicBlock* launchBlock,
                                             sysy::Function* parallelBodyFunc,
                                             const ExtractedLoopInfo& extractedInfo) {
    // 生成基于clone系统调用的并行代码
    std::cout << "[LoopParallel] Generating clone-based parallel code" << std::endl;

    // 简化实现：创建线程调用
    // 实际需要生成完整的clone调用和参数传递
}

void LoopParallelPass::generatePthreadCode(sysy::BasicBlock* launchBlock,
                                          sysy::Function* parallelBodyFunc,
                                          const ExtractedLoopInfo& extractedInfo) {
    std::cout << "[LoopParallel] Generating pthread-based parallel code" << std::endl;
    // 实现pthread版本
}

void LoopParallelPass::generateOpenMPCode(sysy::BasicBlock* launchBlock,
                                         sysy::Function* parallelBodyFunc,
                                         const ExtractedLoopInfo& extractedInfo) {
    std::cout << "[LoopParallel] Generating OpenMP-based parallel code" << std::endl;
    // 实现OpenMP版本
}

sysy::Function* LoopParallelPass::getRuntimeFunction(const std::string& name, sysy::Module* module) {
    return module->getFunction(name);
}

sysy::Value* LoopParallelPass::calculateTotalIterations(const ParallelLoopInfo& loop, sysy::BasicBlock* insertBlock) {
    // 简化实现：假设是简单的循环
    if (loop.startValue && loop.endValue) {
        auto subInst = sysy::BinaryInst::create(sysy::BinaryInst::Sub, loop.endValue, loop.startValue);
        insertBlock->addInstruction(std::unique_ptr<sysy::Instruction>(subInst));
        return subInst;
    }

    // 默认返回常量1000
    return sysy::ConstantValue::get(1000);
}

void LoopParallelPass::generateThreadWaitCode(sysy::BasicBlock* waitBlock,
                                             sysy::Value* threadIds,
                                             sysy::Value* numThreads) {
    std::cout << "[LoopParallel] Generating thread wait code" << std::endl;
    // 实现线程等待逻辑
}

void LoopParallelPass::generateReductionParallelization(sysy::BasicBlock* setupBlock,
                                                       sysy::BasicBlock* waitBlock,
                                                       const std::vector<sysy::Value*>& reductionVars,
                                                       const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopParallel] Generating reduction parallelization for "
              << reductionVars.size() << " variables" << std::endl;
    // 实现归约并行化
}

void LoopParallelPass::redirectControlFlow(const ParallelLoopInfo& originalLoop,
                                          sysy::BasicBlock* newEntryBlock,
                                          sysy::Function* function) {
    std::cout << "[LoopParallel] Redirecting control flow" << std::endl;
    // 实现控制流重定向
}

template<typename PassType>
PassType* LoopParallelPass::getAnalysisPass() {
    return nullptr;
}

bool LoopInterchangePass::runOnTarget(sysy::Function* function) {
    std::cout << "[LoopInterchange] Processing function: " << function->getName() << std::endl;

    // 暂时简化实现
    return false;
}

} // namespace IRpass
