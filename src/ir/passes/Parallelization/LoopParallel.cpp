#include "passes/Parallelization/LoopParallel.h"
#include "analysis/LoopAnalysis.h"
#include "analysis/ParallelizabilityAnalysis.h"
#include "passes/Parallelization/LoopSimplify.h"
#include "passes/Parallelization/LoopBodyExtract.h"
#include "passes/Parallelization/LoopSplit.h"
#include "IRBuilder.h"
#include "Debug.h"
#include <sstream>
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

    // 3. 先创建运行时函数声明
    Module* module = function->getParent();
    if (module && !extractedLoops.empty()) {
        createRuntimeFunctionDeclarations(module);
        DEBUG_DEBUG("运行时函数声明创建完成");
    }

    // 4. 为每个提取的循环生成并行调度代码
    bool codeGenerated = false;

    DEBUG_DEBUG("开始生成并行调度代码，提取的循环数量: " + std::to_string(extractedLoops.size()));

    for (const auto& extractedInfo : extractedLoops) {
        // 检查函数是否创建成功
        if (!extractedInfo.extractedFunc) {
            DEBUG_WARN("循环体函数创建失败");
            continue;
        }

        DEBUG_DEBUG("处理提取的循环函数: " + extractedInfo.extractedFunc->getName());
        DEBUG_DEBUG("  函数地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedInfo.extractedFunc)));
        DEBUG_DEBUG("  函数类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedInfo.extractedFunc->getType())));

        // 获取函数的参数类型信息
        auto funcType = extractedInfo.extractedFunc->getType()->as<FunctionType>();
        auto paramTypes = funcType->getParamTypes();
        DEBUG_DEBUG("  参数数量: " + std::to_string(paramTypes.size()));
        size_t paramIndex = 0;
        for (auto paramType : paramTypes) {
            DEBUG_DEBUG("    参数" + std::to_string(paramIndex) + "类型地址: " + std::to_string(reinterpret_cast<uintptr_t>(paramType)));
            paramIndex++;
        }

        DEBUG_DEBUG("为循环 " + extractedInfo.extractedFunc->getName() + " 生成并行代码");

        // 分析extractedInfo的内容
        DEBUG_DEBUG("extractedInfo详细信息:");
        DEBUG_DEBUG("  extractedFunc名称: " + extractedInfo.extractedFunc->getName());
        DEBUG_DEBUG("  extractedFunc地址: " + std::to_string(reinterpret_cast<uintptr_t>(extractedInfo.extractedFunc)));

        std::ostringstream funcTypeOss;
        extractedInfo.extractedFunc->getType()->print(funcTypeOss);
        DEBUG_DEBUG("  extractedFunc类型: " + funcTypeOss.str());

        // 1. 找到原始的函数调用指令
        CallInst* originalCall = findOriginalCall(function, extractedInfo.extractedFunc);
        if (!originalCall) {
            DEBUG_WARN("未找到原始调用指令: " + extractedInfo.extractedFunc->getName());
            continue;
        }
        DEBUG_DEBUG("找到原始调用指令，操作数数量: " + std::to_string(originalCall->getNumOperands()));

        // 详细分析原始调用的操作数
        for (size_t i = 0; i < originalCall->getNumOperands(); ++i) {
            Value* operand = originalCall->getOperand(i);
            DEBUG_DEBUG("  操作数" + std::to_string(i) + ":");
            DEBUG_DEBUG("    地址: " + std::to_string(reinterpret_cast<uintptr_t>(operand)));
            DEBUG_DEBUG("    类型: " + std::to_string(reinterpret_cast<uintptr_t>(operand->getType())));

            // 尝试打印操作数的类型信息
            std::ostringstream typeOss;
            operand->getType()->print(typeOss);
            DEBUG_DEBUG("    类型字符串: " + typeOss.str());

            // 检查是否是常量
            if (operand->isConstant()) {
                DEBUG_DEBUG("    是常量值");
                if (auto constVal = dyncast<ConstantValue>(operand)) {
                    if (constVal->getType()->isI32()) {
                        DEBUG_DEBUG("    常量值: " + std::to_string(constVal->getInt()));
                    }
                }
            } else {
                DEBUG_DEBUG("    不是常量值");
            }
        }

        // 2. 获取parallelFor函数
        Function* parallelForFunc = module->getFunction("parallelFor");
        if (!parallelForFunc) {
            DEBUG_ERROR("parallelFor函数未找到");
            continue;
        }
        DEBUG_DEBUG("找到parallelFor函数");

        // 详细分析parallelFor函数的类型信息
        DEBUG_DEBUG("parallelFor函数类型分析:");
        auto parallelForFuncType = parallelForFunc->getType()->as<FunctionType>();
        auto parallelForParamTypes = parallelForFuncType->getParamTypes();
        DEBUG_DEBUG("  参数数量: " + std::to_string(parallelForParamTypes.size()));

        size_t paramIdx = 0;
        for (auto paramType : parallelForParamTypes) {
            std::ostringstream paramTypeOss;
            paramType->print(paramTypeOss);
            DEBUG_DEBUG("    参数" + std::to_string(paramIdx) + "类型: " + paramTypeOss.str());
            DEBUG_DEBUG("    参数" + std::to_string(paramIdx) + "类型ID: " + std::to_string(paramType->getKind()));
            if (paramType->getKind() == Type::kPointer) {
                auto ptrType = paramType->as<PointerType>();
                std::ostringstream baseTypeOss;
                ptrType->getBaseType()->print(baseTypeOss);
                DEBUG_DEBUG("      指针基类型: " + baseTypeOss.str());
                DEBUG_DEBUG("      指针基类型ID: " + std::to_string(ptrType->getBaseType()->getKind()));
            }
            paramIdx++;
        }
        DEBUG_DEBUG("extractedFunc类型分析:");
        auto extractedFuncType = extractedInfo.extractedFunc->getType();
        std::ostringstream extractedFuncTypeOss;
        extractedFuncType->print(extractedFuncTypeOss);

        // 创建函数指针类型进行对比
        auto expectedFuncPtrType = PointerType::get(extractedFuncType);
        std::ostringstream expectedFuncPtrTypeOss;
        expectedFuncPtrType->print(expectedFuncPtrTypeOss);
        DEBUG_DEBUG("  期望的函数指针类型: " + expectedFuncPtrTypeOss.str());
        DEBUG_DEBUG("  期望的函数指针类型ID: " + std::to_string(expectedFuncPtrType->getKind()));

        // 3. 创建新的parallelFor调用参数
        // CallInst操作数结构：[被调用函数, 参数1, 参数2, ...]
        // 所以：getOperand(0)=函数, getOperand(1)=start, getOperand(2)=end
        std::vector<Value*> args;

        // 详细分析原始调用的参数
        DEBUG_DEBUG("=== 原始调用参数详细分析 ===");
        Value* startParam = originalCall->getOperand(1);
        Value* endParam = originalCall->getOperand(2);

        DEBUG_DEBUG("原始调用start参数分析:");
        DEBUG_DEBUG("  地址: " + std::to_string(reinterpret_cast<uintptr_t>(startParam)));
        std::ostringstream startTypeOss;
        startParam->getType()->print(startTypeOss);
        DEBUG_DEBUG("  类型: " + startTypeOss.str());
        if (auto constStart = dyncast<ConstantValue>(startParam)) {
            if (constStart->getType()->isI32()) {
                DEBUG_DEBUG("  常量值: " + std::to_string(constStart->getInt()));
            }
        } else {
            DEBUG_DEBUG("  不是常量，名称: " + startParam->getName());
        }

        DEBUG_DEBUG("原始调用end参数分析:");
        DEBUG_DEBUG("  地址: " + std::to_string(reinterpret_cast<uintptr_t>(endParam)));
        std::ostringstream endTypeOss;
        endParam->getType()->print(endTypeOss);
        DEBUG_DEBUG("  类型: " + endTypeOss.str());
        if (auto constEnd = dyncast<ConstantValue>(endParam)) {
            if (constEnd->getType()->isI32()) {
                DEBUG_DEBUG("  常量值: " + std::to_string(constEnd->getInt()));
            }
        } else {
            DEBUG_DEBUG("  不是常量，名称: " + endParam->getName());
        }

        args.push_back(startParam); // start参数
        args.push_back(endParam);   // end参数
        args.push_back(extractedInfo.extractedFunc);
        
        // 详细分析extractedFunc的类型信息
        
        DEBUG_DEBUG("  extractedFunc类型: " + extractedFuncTypeOss.str());
        DEBUG_DEBUG("  extractedFunc类型ID: " + std::to_string(extractedFuncType->getKind()));

        // 检查是否是FunctionType
        if (extractedFuncType->getKind() == Type::kFunction) {
            DEBUG_DEBUG("  确认是FunctionType");
            auto funcType = extractedFuncType->as<FunctionType>();
            auto funcParamTypes = funcType->getParamTypes();
            DEBUG_DEBUG("    函数参数数量: " + std::to_string(funcParamTypes.size()));

            size_t funcParamIdx = 0;
            for (auto funcParamType : funcParamTypes) {
                std::ostringstream funcParamTypeOss;
                funcParamType->print(funcParamTypeOss);
                DEBUG_DEBUG("      函数参数" + std::to_string(funcParamIdx) + "类型: " + funcParamTypeOss.str());
                funcParamIdx++;
            }
        }

        DEBUG_DEBUG("创建parallelFor调用参数，参数数量: " + std::to_string(args.size()));

        // 详细分析每个参数
        for (size_t i = 0; i < args.size(); ++i) {
            Value* arg = args[i];
            DEBUG_DEBUG("  参数" + std::to_string(i) + ":");
            DEBUG_DEBUG("    地址: " + std::to_string(reinterpret_cast<uintptr_t>(arg)));

            std::ostringstream argTypeOss;
            arg->getType()->print(argTypeOss);
            DEBUG_DEBUG("    类型: " + argTypeOss.str());

            if (arg->isConstant()) {
                DEBUG_DEBUG("    是常量");
                if (auto constVal = dyncast<ConstantValue>(arg)) {
                    if (constVal->getType()->isI32()) {
                        DEBUG_DEBUG("    常量值: " + std::to_string(constVal->getInt()));
                    }
                }
            } else {
                DEBUG_DEBUG("    不是常量，名称: " + arg->getName());
            }
        }

        // 验证参数值的正确性
        DEBUG_DEBUG("=== 参数值验证 ===");
        if (args.size() >= 2) {
            if (auto startConst = dyncast<ConstantValue>(args[0])) {
                if (startConst->getType()->isI32()) {
                    int startVal = startConst->getInt();
                    DEBUG_DEBUG("验证start参数: " + std::to_string(startVal) + " (期望: 0)");
                    if (startVal != 0) {
                        DEBUG_ERROR("❌ start参数值错误！期望0，实际" + std::to_string(startVal));
                    }
                }
            }

            if (auto endConst = dyncast<ConstantValue>(args[1])) {
                if (endConst->getType()->isI32()) {
                    int endVal = endConst->getInt();
                    DEBUG_DEBUG("验证end参数: " + std::to_string(endVal) + " (期望: 100)");
                    if (endVal != 100) {
                        DEBUG_ERROR("❌ end参数值错误！期望100，实际" + std::to_string(endVal));
                    }
                }
            }
        }

        // 类型匹配分析
        DEBUG_DEBUG("类型匹配分析:");
        if (args.size() >= 3) {
            // 检查第三个参数（函数指针）的类型是否与parallelFor期望的类型匹配
            auto actualThirdParamType = args[2]->getType();
            auto expectedThirdParamType = parallelForParamTypes.begin();
            std::advance(expectedThirdParamType, 2); // 获取第三个参数类型

            std::ostringstream actualTypeOss, expectedTypeOss;
            actualThirdParamType->print(actualTypeOss);
            (*expectedThirdParamType)->print(expectedTypeOss);

            DEBUG_DEBUG("  实际第三个参数类型: " + actualTypeOss.str());
            DEBUG_DEBUG("  期望第三个参数类型: " + expectedTypeOss.str());
            DEBUG_DEBUG("  类型是否匹配: " + std::string(actualThirdParamType == *expectedThirdParamType ? "是" : "否"));
            DEBUG_DEBUG("  实际类型ID: " + std::to_string(actualThirdParamType->getKind()));
            DEBUG_DEBUG("  期望类型ID: " + std::to_string((*expectedThirdParamType)->getKind()));
        }

        // 4. 创建新的调用指令
        // 找到原始调用在基本块中的位置
        auto& instructionList = originalCall->getParent()->getInstructions();
        auto insertPos = std::find_if(instructionList.begin(), instructionList.end(),
                                     [originalCall](const auto& inst) { return inst.get() == originalCall; });

        DEBUG_DEBUG("准备创建IRBuilder和新的调用指令");
        DEBUG_DEBUG("  目标函数: " + parallelForFunc->getName());
        DEBUG_DEBUG("  基本块: " + originalCall->getParent()->getName());

        // 在原始调用位置创建IRBuilder
        IRBuilder builder(originalCall->getParent(), insertPos);
        CallInst* parallelCall = builder.createCallInst(parallelForFunc, args);
        DEBUG_DEBUG("创建parallelFor调用指令成功");

        // 分析创建的新调用指令
        DEBUG_DEBUG("新创建的调用指令信息:");
        DEBUG_DEBUG("  操作数数量: " + std::to_string(parallelCall->getNumOperands()));
        for (size_t i = 0; i < parallelCall->getNumOperands(); ++i) {
            Value* operand = parallelCall->getOperand(i);
            std::ostringstream operandTypeOss;
            operand->getType()->print(operandTypeOss);
            DEBUG_DEBUG("    操作数" + std::to_string(i) + "类型: " + operandTypeOss.str());
        }

        // 5. 替换原始调用
        originalCall->replaceAllUsesWith(parallelCall);
        // 从基本块中删除原始指令
        auto erasePos = std::find_if(instructionList.begin(), instructionList.end(),
                                    [originalCall](const auto& inst) { return inst.get() == originalCall; });
        if (erasePos != instructionList.end()) {
            instructionList.erase(erasePos);
        }
        DEBUG_DEBUG("替换原始调用完成");

        stats.loopsParallelized++;
        codeGenerated = true;
    }

    DEBUG_DEBUG("处理完成，并行化了 " + std::to_string(stats.loopsParallelized) + " 个循环");

    return codeGenerated;
}

CallInst* LoopParallelPass::findOriginalCall(Function* function, Function* extractedFunc) {
    DEBUG_DEBUG("查找函数 " + extractedFunc->getName() + " 的原始调用");

    for (auto& bb : function->getBasicBlocks()) {
        for (auto& inst : bb->getInstructions()) {
            if (auto call = dyncast<CallInst>(inst.get())) {
                if (call->getCallee() == extractedFunc) {
                    DEBUG_DEBUG("找到原始调用，位置: " + bb->getName());
                    return call;
                }
            }
        }
    }

    DEBUG_WARN("未找到函数 " + extractedFunc->getName() + " 的原始调用");
    return nullptr;
}

// 实现头文件中声明的createRuntimeFunctionDeclarations方法

void LoopParallelPass::createRuntimeFunctionDeclarations(sysy::Module* module) {
    if (!module) {
        DEBUG_ERROR("模块为空，无法创建函数声明");
        return;
    }

    // 检查是否已经存在parallelFor函数声明
    if (module->getFunction("parallelFor")) {
        DEBUG_DEBUG("parallelFor函数声明已存在，跳过创建");
        return;
    }

    try {
        // 获取类型系统
        auto int32Type = sysy::Type::getI32Type();
        auto voidType = sysy::Type::getVoidType();

        // 添加调试信息
        DEBUG_DEBUG("获取到的类型信息:");
        DEBUG_DEBUG("  int32Type地址: " + std::to_string(reinterpret_cast<uintptr_t>(int32Type)));
        DEBUG_DEBUG("  voidType地址: " + std::to_string(reinterpret_cast<uintptr_t>(voidType)));

        // 创建并行体函数类型: void(int32_t, int32_t)
        std::vector<sysy::Type*> parallelBodyParams;
        parallelBodyParams.push_back(int32Type);
        parallelBodyParams.push_back(int32Type);

        DEBUG_DEBUG("创建parallelBodyParams，参数数量: " + std::to_string(parallelBodyParams.size()));
        DEBUG_DEBUG("  参数0地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelBodyParams[0])));
        DEBUG_DEBUG("  参数1地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelBodyParams[1])));

        auto parallelBodyType = sysy::FunctionType::get(voidType, parallelBodyParams);
        DEBUG_DEBUG("创建parallelBodyType成功，地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelBodyType)));

        // 测试parallelBodyType的打印输出
        std::ostringstream oss;
        parallelBodyType->print(oss);
        DEBUG_DEBUG("parallelBodyType打印结果: " + oss.str());

        auto parallelBodyPtrType = sysy::PointerType::get(parallelBodyType);
        DEBUG_DEBUG("创建parallelBodyPtrType成功，地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelBodyPtrType)));

        // 测试parallelBodyPtrType的打印输出
        std::ostringstream oss2;
        parallelBodyPtrType->print(oss2);
        DEBUG_DEBUG("parallelBodyPtrType打印结果: " + oss2.str());

        // 创建parallelFor函数类型: void(int32_t, int32_t, void(*)(int32_t, int32_t))
        std::vector<sysy::Type*> parallelForParams;
        parallelForParams.push_back(int32Type);
        parallelForParams.push_back(int32Type);
        parallelForParams.push_back(parallelBodyPtrType);

        DEBUG_DEBUG("创建parallelForParams，参数数量: " + std::to_string(parallelForParams.size()));
        DEBUG_DEBUG("  参数0地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelForParams[0])));
        DEBUG_DEBUG("  参数1地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelForParams[1])));
        DEBUG_DEBUG("  参数2地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelForParams[2])));

        auto parallelForType = sysy::FunctionType::get(voidType, parallelForParams);
        DEBUG_DEBUG("创建parallelForType成功，地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelForType)));

        // 创建函数声明
        auto parallelForFunc = module->createFunction("parallelFor", parallelForType, true);
        DEBUG_DEBUG("parallelFor函数创建结果: " + std::string(parallelForFunc ? "成功" : "失败"));
        if (parallelForFunc) {
            DEBUG_DEBUG("parallelFor函数地址: " + std::to_string(reinterpret_cast<uintptr_t>(parallelForFunc)));
        }

    } catch (const std::exception& e) {
        DEBUG_ERROR("创建函数声明异常: " + std::string(e.what()));
    } catch (...) {
        DEBUG_ERROR("创建函数声明发生未知异常");
    }
}

} // namespace IRpass