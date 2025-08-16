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

    // 初始化变化标志
    bool changed = false;

    // 清空之前的结果
    candidateLoops.clear();
    parallelizationInfos.clear();
    extractedLoops.clear();

    std::cout << "\n[LoopParallel] 步骤1: 循环规范化..." << std::endl;

    // 1. 循环规范化
    LoopSimplifyPass simplifyPass;
    simplifyPass.setPassInfoManager(passInfo); // 传递PassInfo
    std::cout << "[LoopParallel] 正在调用LoopSimplifyPass..." << std::endl;
    bool simplified = simplifyPass.runOnTarget(function);
    std::cout << "[LoopParallel] LoopSimplifyPass返回结果: " << (simplified ? "true" : "false") << std::endl;
    // 注意：即使LoopSimplify返回false（没有变化），我们仍然可以继续并行化分析
    // 因为循环可能已经是规范形式了
    std::cout << "[LoopParallel] 继续进行并行化分析..." << std::endl;

    std::cout << "\n[LoopParallel] 步骤2: 循环体提取..." << std::endl;

    // 2. 循环体提取
    LoopBodyExtractPass extractPass;
    extractPass.setPassInfoManager(passInfo); // 传递PassInfo
    bool extracted = extractPass.runOnTarget(function);
    if (!extracted) {
        std::cout << "[LoopParallel] 循环体提取未发现可并行化的循环" << std::endl;
        // 即使没有可并行化的循环，我们仍然认为处理成功
        stats.totalLoopsAnalyzed = 0;
    } else {
        // 获取提取的循环信息
        extractedLoops = extractPass.getExtractedLoops();
        stats.totalLoopsAnalyzed = extractedLoops.size();
        std::cout << "[LoopParallel] 成功提取 " << extractedLoops.size() << " 个循环" << std::endl;
        changed = true;
    }

    std::cout << "\n[LoopParallel] 步骤3: 生成并行调度代码..." << std::endl;
    std::cout << "[LoopParallel] ⚠️  并行调度代码生成已暂时关闭" << std::endl;

    // 3. 为每个提取的循环生成并行调度代码 - 暂时关闭
    // TODO: 获取模块的正确方法
    Module* module = nullptr; // 暂时设为nullptr
    bool codeGenerated = false;

    // for (const auto& extractedInfo : extractedLoops) {
    //     if (extractedInfo.parallelInfo.isParallelizable) {
    //         std::cout << "[LoopParallel] 为循环生成并行调度代码..." << std::endl;
    //
    //         // 检查函数是否创建成功
    //         if (extractedInfo.loopBodyFunction) {
    //             std::cout << "[LoopParallel] 循环体函数: "
    //                       << extractedInfo.loopBodyFunction->getName() << std::endl;
    //         } else {
    //             std::cout << "[LoopParallel] 循环体函数: 未创建（占位符实现）" << std::endl;
    //         }
    //
    //         if (extractedInfo.parallelBodyFunction) {
    //             std::cout << "[LoopParallel] 并行体函数: 已创建" << std::endl;
    //         } else {
    //             std::cout << "[LoopParallel] 并行体函数: 未创建（占位符实现）" << std::endl;
    //         }
    //
    //         stats.loopsParallelized++;
    //         stats.functionsExtracted++;
    //         codeGenerated = true;
    //     }
    // }

    // 4. 创建运行时函数声明 - 暂时关闭
    // if (codeGenerated && module) {
    //     createRuntimeFunctionDeclarations(module);
    // }

    // 计算估计加速比 - 简单实现
    stats.estimatedSpeedup = 1.0;

    std::cout << "\n========== [LoopParallel] 处理完成 ==========\n";
    std::cout << "[LoopParallel] 循环规范化: ✅ 成功" << std::endl;
    std::cout << "[LoopParallel] 循环体提取: " << (extracted ? "✅ 成功" : "⚪ 无可并行化循环") << std::endl;
    std::cout << "[LoopParallel] 分析的循环数: " << stats.totalLoopsAnalyzed << std::endl;
    std::cout << "[LoopParallel] 结果: ✅ 循环并行化处理完成" << std::endl;

    return changed; // 返回是否有变化
}

// 实现头文件中声明的createRuntimeFunctionDeclarations方法

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    std::cout << "[LoopParallel] 创建运行时函数声明..." << std::endl;

    // TODO: 创建必要的运行时函数声明
    // 例如: __create_threads, __join_threads, __barrier_wait 等

    std::cout << "[LoopParallel] ⚠️  运行时函数声明创建逻辑尚未实现" << std::endl;
}

} // namespace IRpass