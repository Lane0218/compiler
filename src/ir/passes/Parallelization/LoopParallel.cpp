#include "ir/passes/Parallelization/LoopParallel.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include "Debug.h"
#include <iostream>
#include <memory>

using namespace sysy;

namespace IRpass {

bool LoopParallelPass::runOnTarget(sysy::Function* function) {
    std::cout << "\n========== [LoopParallel] 开始循环并行化 ==========\n";
    std::cout << "[LoopParallel] 函数名: " << function->getName() << std::endl;
    std::cout << "[LoopParallel] Pass被成功调用！" << std::endl;
    std::cout << "[LoopParallel] 函数是否为外部函数: " << (function->isExternal() ? "是" : "否") << std::endl;

    // 重置统计信息
    stats = ParallelizationStats{};

    // 清空之前的结果
    candidateLoops.clear();
    parallelizationInfos.clear();
    extractedLoops.clear();

    std::cout << "\n[LoopParallel] 步骤1: 循环规范化..." << std::endl;

    // 1. 循环规范化 - 暂时关闭以避免段错误
    // LoopSimplifyPass simplifyPass;
    // simplifyPass.setPassInfoManager(passInfo); // 传递PassInfo
    // std::cout << "[LoopParallel] 正在调用LoopSimplifyPass..." << std::endl;
    // bool simplified = simplifyPass.runOnTarget(function);
    // std::cout << "[LoopParallel] LoopSimplifyPass返回结果: " << (simplified ? "true" : "false") << std::endl;

    std::cout << "[LoopParallel] ⚠️  循环规范化已暂时关闭，避免与循环展开冲突" << std::endl;
    bool simplified = false; // 暂时返回false

    std::cout << "\n========== [LoopParallel] 处理完成 ==========\n";
    std::cout << "[LoopParallel] 循环规范化测试完成" << std::endl;
    std::cout << "[LoopParallel] 结果: ✅ 循环规范化跳过" << std::endl;

    return simplified; // 返回循环规范化的结果
}

// 实现头文件中声明的createRuntimeFunctionDeclarations方法

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    std::cout << "[LoopParallel] 创建运行时函数声明..." << std::endl;

    // TODO: 创建必要的运行时函数声明
    // 例如: __create_threads, __join_threads, __barrier_wait 等

    std::cout << "[LoopParallel] ⚠️  运行时函数声明创建逻辑尚未实现" << std::endl;
}

} // namespace IRpass