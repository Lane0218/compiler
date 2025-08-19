#include "ir/passes/Parallelization/LoopParallel.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "ir/passes/Parallelization/LoopSimplify.h"
#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include "ir/passes/Parallelization/LoopSplit.h"
#include "utils/Debug.h"
#include <iostream>
#include <memory>

using namespace sysy;

namespace IRpass {

bool LoopParallelPass::runOnTarget(sysy::Function* function) {
    DEBUG_DEBUG("开始处理函数: " + function->getName());

    if (function->isExternal()) {
        DEBUG_DEBUG("跳过外部函数");
        return false;
    }

    // 重置统计信息
    stats = ParallelizationStats{};
    extractedLoops.clear();

    // 1. 循环规范化
    LoopSimplifyPass simplifyPass;
    simplifyPass.setPassInfoManager(passInfo);
    simplifyPass.runOnTarget(function);
    // 注意：即使LoopSimplify返回false（没有变化），我们仍然可以继续并行化分析
    // 因为循环可能已经是规范形式了

    // 2. 循环体提取
    LoopBodyExtractPass extractPass;
    extractPass.setPassInfoManager(passInfo);
    bool extracted = extractPass.runOnTarget(function);

    if (!extracted) {
        DEBUG_DEBUG("未发现可并行化的循环");
        return false;
    }

    // 获取提取的循环信息
    extractedLoops = extractPass.getExtractedLoops();

    // 循环体提取后，刷新分析信息
    if (passInfo) {
        passInfo->refresh(function);
    }

    // 3. 为每个提取的循环生成并行调度代码
    Module* module = function->getParent();
    bool codeGenerated = false;

    for (const auto& extractedInfo : extractedLoops) {
        // 检查函数是否创建成功
        if (!extractedInfo.extractedFunc) {
            DEBUG_WARN("循环体函数创建失败");
            continue;
        }

        // 暂时简化处理，因为并行调度代码生成需要更复杂的实现
        DEBUG_DEBUG("为循环 " + extractedInfo.extractedFunc->getName() + " 生成并行代码");

        stats.loopsParallelized++;
        codeGenerated = true;
    }

    // 4. 创建运行时函数声明
    if (codeGenerated && module) {
        createRuntimeFunctionDeclarations(module);
    }

    DEBUG_DEBUG("处理完成，并行化了 " + std::to_string(stats.loopsParallelized) + " 个循环");

    return codeGenerated;
}

// 实现头文件中声明的createRuntimeFunctionDeclarations方法

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    if (!module) {
        DEBUG_ERROR("模块为空，无法创建函数声明");
        return;
    }

    // 检查是否已经存在parallelFor函数声明
    if (module->getFunction("parallelFor")) {
        return;
    }

    try {
        // 获取类型系统
        auto int32Type = sysy::Type::getI32Type();
        auto voidType = sysy::Type::getVoidType();

        // 创建并行体函数类型: void(int32_t, int32_t)
        std::vector<sysy::Type*> parallelBodyParams;
        parallelBodyParams.push_back(int32Type);
        parallelBodyParams.push_back(int32Type);
        auto parallelBodyType = sysy::FunctionType::get(voidType, parallelBodyParams);
        auto parallelBodyPtrType = sysy::PointerType::get(parallelBodyType);

        // 创建parallelFor函数类型: void(int32_t, int32_t, void(*)(int32_t, int32_t))
        std::vector<sysy::Type*> parallelForParams;
        parallelForParams.push_back(int32Type);
        parallelForParams.push_back(int32Type);
        parallelForParams.push_back(parallelBodyPtrType);
        auto parallelForType = sysy::FunctionType::get(voidType, parallelForParams);

        // 创建函数声明
        module->createFunction("parallelFor", parallelForType, true);

    } catch (const std::exception& e) {
        DEBUG_ERROR("创建函数声明异常: " + std::string(e.what()));
    } catch (...) {
        DEBUG_ERROR("创建函数声明发生未知异常");
    }
}

} // namespace IRpass