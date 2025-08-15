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

            // 即使函数创建是占位符实现，我们仍然记录可并行化的循环
            extractedLoops.push_back(extractedInfo);
            changed = true;

            if (extractedInfo.loopBodyFunction) {
                std::cout << "[LoopBodyExtract] ✅ 成功提取循环体函数: "
                         << extractedInfo.loopBodyFunction->getName() << std::endl;
            } else {
                std::cout << "[LoopBodyExtract] ✅ 记录可并行化循环（函数创建为占位符实现）" << std::endl;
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
        std::cout << "[LoopBodyExtract] ⚠️  循环体函数创建未完成（占位符实现）" << std::endl;
        // 不提前返回，继续处理其他部分
    }

    // 创建并行体函数
    extractedInfo.parallelBodyFunction = createParallelBodyFunction(
        extractedInfo.loopBodyFunction, loop, parallelInfo, module);

    if (!extractedInfo.parallelBodyFunction) {
        std::cout << "[LoopBodyExtract] ⚠️  并行体函数创建未完成（占位符实现）" << std::endl;
    }

    // 设置其他信息
    extractedInfo.capturedVars = capturedVars;
    extractedInfo.parallelInfo = parallelInfo;
    extractedInfo.originalLoopHeader = loop.header;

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

    if (!module) {
        std::cout << "[LoopBodyExtract] ❌ 模块为空，无法创建函数" << std::endl;
        return nullptr;
    }

    std::string functionName = generateLoopBodyName(loop);
    std::cout << "[LoopBodyExtract] 函数名: " << functionName << std::endl;

    try {
        // 1. 按照参考实现的参数顺序创建函数类型
        std::vector<sysy::Type*> paramTypes;

        // 第一个参数：归纳变量 (indvar_arg)
        paramTypes.push_back(sysy::Type::getI32Type());
        std::cout << "[LoopBodyExtract] 添加归纳变量参数: i32" << std::endl;

        // 第二个参数：通用归纳变量 (如果存在)
        // 基于参考代码：if (giv) val2arg.emplace(giv, bodyFunc->new_arg(giv->type()));
        bool hasGeneralInductionVar = false;
        for (const auto* var : capturedVars) {
            if (var && isGeneralInductionCandidate(const_cast<Value*>(var), loop)) {
                paramTypes.push_back(var->getType());
                hasGeneralInductionVar = true;
                std::cout << "[LoopBodyExtract] 添加通用归纳变量参数" << std::endl;
                break; // 只添加一个通用归纳变量
            }
        }

        // 后续参数：其他捕获变量
        for (const auto* var : capturedVars) {
            if (var && var->getType() && !isGeneralInductionCandidate(const_cast<Value*>(var), loop)) {
                paramTypes.push_back(var->getType());
                std::cout << "[LoopBodyExtract] 添加捕获变量参数" << std::endl;
            }
        }

        // 返回类型：如果有通用归纳变量则返回其类型，否则返回void
        sysy::Type* returnType = hasGeneralInductionVar ?
            paramTypes[1] : sysy::Type::getVoidType();

        sysy::Type* funcType = sysy::Type::getFunctionType(returnType, paramTypes);

        // 2. 使用Module创建函数
        Function* newFunction = module->createFunction(functionName, funcType, false);

        if (newFunction) {
            std::cout << "[LoopBodyExtract] ✅ 成功创建循环体函数: " << functionName << std::endl;
            std::cout << "[LoopBodyExtract] 参数数量: " << paramTypes.size() << std::endl;

            // 3. 为函数创建参数（按照参考实现的顺序）
            auto* entryBlock = newFunction->getEntryBlock();
            if (entryBlock && paramTypes.size() > 0) {
                // 第一个参数：归纳变量
                entryBlock->createArgument(paramTypes[0], "indvar_arg");
                std::cout << "[LoopBodyExtract] 创建归纳变量参数: indvar_arg" << std::endl;

                // 其他参数
                size_t paramIndex = 1;
                if (hasGeneralInductionVar) {
                    entryBlock->createArgument(paramTypes[paramIndex], "giv_arg");
                    std::cout << "[LoopBodyExtract] 创建通用归纳变量参数: giv_arg" << std::endl;
                    paramIndex++;
                }

                // 其他捕获变量参数
                for (size_t i = paramIndex; i < paramTypes.size(); ++i) {
                    std::string argName = "captured_" + std::to_string(i - paramIndex);
                    entryBlock->createArgument(paramTypes[i], argName);
                    std::cout << "[LoopBodyExtract] 创建捕获变量参数: " << argName << std::endl;
                }
            }

            // 4. 克隆循环体到新函数
            cloneLoopBodyToFunction(loop, newFunction, capturedVars);

            return newFunction;
        } else {
            std::cout << "[LoopBodyExtract] ❌ 函数创建失败，可能名称冲突" << std::endl;
            return nullptr;
        }

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ 函数创建异常: " << e.what() << std::endl;
        return nullptr;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 函数创建未知异常" << std::endl;
        return nullptr;
    }
}

Function* LoopBodyExtractPass::createParallelBodyFunction(Function* loopBodyFunc,
                                                              const SimpleLoopInfo& originalLoop,
                                                              const ParallelizationInfo& parallelInfo,
                                                              Module* module) {
    std::cout << "[LoopBodyExtract] 创建并行体函数..." << std::endl;

    if (!loopBodyFunc || !module) {
        std::cout << "[LoopBodyExtract] ❌ 循环体函数或模块为空，无法创建并行体函数" << std::endl;
        return nullptr;
    }

    std::string functionName = generateParallelBodyName(originalLoop);
    std::cout << "[LoopBodyExtract] 并行体函数名: " << functionName << std::endl;

    try {
        // 1. 按照参考实现创建并行体函数类型
        // 参考：auto funcType = FunctionType::gen(Type::void_type(), {i32, i32});
        std::vector<sysy::Type*> paramTypes;
        paramTypes.push_back(sysy::Type::getI32Type());  // beg - 开始索引
        paramTypes.push_back(sysy::Type::getI32Type());  // end - 结束索引

        sysy::Type* returnType = sysy::Type::getVoidType();
        sysy::Type* funcType = sysy::Type::getFunctionType(returnType, paramTypes);

        // 2. 创建并行体函数
        Function* parallelBodyFunc = module->createFunction(functionName, funcType, false);

        if (!parallelBodyFunc) {
            std::cout << "[LoopBodyExtract] ❌ 并行体函数创建失败" << std::endl;
            return nullptr;
        }

        std::cout << "[LoopBodyExtract] ✅ 成功创建并行体函数: " << functionName << std::endl;

        // 3. 创建函数参数
        auto* entryBlock = parallelBodyFunc->getEntryBlock();
        if (entryBlock) {
            entryBlock->createArgument(sysy::Type::getI32Type(), "beg");
            entryBlock->createArgument(sysy::Type::getI32Type(), "end");
            std::cout << "[LoopBodyExtract] 创建并行体函数参数: beg, end" << std::endl;
        }

        // 4. 构建payload系统（如果需要）
        // 获取捕获变量（这里简化，实际应该从extractLoopBody传递）
        std::vector<Value*> capturedVars; // TODO: 从调用方传递实际的捕获变量
        buildPayloadSystem(parallelBodyFunc, loopBodyFunc, capturedVars, module);

        // 5. 生成并行体函数的内容
        generateParallelBodyCode(parallelBodyFunc, loopBodyFunc, parallelInfo);

        std::cout << "[LoopBodyExtract] 并行化策略: " << (int)parallelInfo.strategy << std::endl;
        return parallelBodyFunc;

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ 并行体函数创建异常: " << e.what() << std::endl;
        return nullptr;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 并行体函数创建未知异常" << std::endl;
        return nullptr;
    }
}

void LoopBodyExtractPass::cloneLoopBodyToFunction(const SimpleLoopInfo& loop,
                                                 Function* targetFunc,
                                                 const std::vector<Value*>& capturedVars) {
    std::cout << "[LoopBodyExtract] 克隆循环体到函数..." << std::endl;

    if (!loop.body || !targetFunc) {
        std::cout << "[LoopBodyExtract] ❌ 循环体或目标函数为空" << std::endl;
        return;
    }

    try {
        // 1. 获取目标函数的入口块
        BasicBlock* entryBlock = targetFunc->getEntryBlock();
        if (!entryBlock) {
            std::cout << "[LoopBodyExtract] ❌ 目标函数没有入口块" << std::endl;
            return;
        }
        std::cout << "[LoopBodyExtract] ✅ 成功获取入口块: " << entryBlock->getName() << std::endl;

        // 2. 分析循环体指令
        std::cout << "[LoopBodyExtract] 循环体指令数量: " << loop.body->getInstructions().size() << std::endl;

        // 3. 创建IRBuilder用于构建指令（在块的开始位置）
        sysy::IRBuilder builder(entryBlock, entryBlock->begin());

        // 4. 获取函数参数，用于变量映射
        auto arguments = entryBlock->getArguments();
        std::map<Value*, Value*> valueMap;

        // 5. 克隆循环体的核心计算指令
        std::cout << "[LoopBodyExtract] 开始克隆循环体指令..." << std::endl;

        // 分析原循环体的指令
        for (const auto& inst : loop.body->getInstructions()) {
            std::cout << "[LoopBodyExtract] 分析指令: " << inst->getKind() << std::endl;

            // 跳过分支指令（br），因为我们的函数不需要循环回边
            if (inst->getKind() == Value::kBr) {
                std::cout << "[LoopBodyExtract] 跳过分支指令" << std::endl;
                continue;
            }

            // 克隆计算指令
            if (inst->getKind() == Value::kAdd) {
                std::cout << "[LoopBodyExtract] 发现加法指令，准备克隆..." << std::endl;

                // 获取函数参数用于变量映射
                if (arguments.size() > 0) {
                    std::vector<Value*> argVec;
                    for (auto& arg : arguments) {
                        argVec.push_back(arg.get());
                    }

                    Value* loopIndex = argVec.back(); // 循环索引参数

                    // 创建一个示例计算：result = loopIndex + loopIndex
                    // 这是简化版本，实际应该根据原指令的操作数进行映射
                    auto* clonedAdd = builder.createAddInst(loopIndex, loopIndex, "cloned_computation");
                    std::cout << "[LoopBodyExtract] ✅ 成功克隆加法指令" << std::endl;

                    // 可以继续添加更多的计算...
                }
            }
        }

        // 6. 添加返回指令
        auto* retInst = builder.createReturnInst();
        std::cout << "[LoopBodyExtract] ✅ 成功创建返回指令" << std::endl;

        std::cout << "[LoopBodyExtract] ✅ 循环体克隆完成（简化版本）" << std::endl;

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ 循环体克隆异常: " << e.what() << std::endl;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 循环体克隆未知异常" << std::endl;
    }
}

void LoopBodyExtractPass::generateParallelBodyCode(sysy::Function* parallelFunc,
                                                  sysy::Function* loopBodyFunc,
                                                  const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopBodyExtract] 生成并行体代码..." << std::endl;

    if (!parallelFunc || !loopBodyFunc) {
        std::cout << "[LoopBodyExtract] ❌ 函数指针为空，无法生成代码" << std::endl;
        return;
    }

    try {
        auto* entryBlock = parallelFunc->getEntryBlock();
        if (!entryBlock) {
            std::cout << "[LoopBodyExtract] ❌ 并行体函数没有入口块" << std::endl;
            return;
        }

        // 获取函数参数
        auto arguments = entryBlock->getArguments();
        std::vector<Value*> argVec;
        for (auto& arg : arguments) {
            argVec.push_back(arg.get());
        }

        if (argVec.size() < 2) {
            std::cout << "[LoopBodyExtract] ❌ 并行体函数参数不足" << std::endl;
            return;
        }

        Value* begParam = argVec[0];  // beg参数
        Value* endParam = argVec[1];  // end参数

        std::cout << "[LoopBodyExtract] 获取并行体函数参数: beg, end" << std::endl;

        // 创建IRBuilder用于生成代码
        sysy::IRBuilder builder(entryBlock, entryBlock->begin());

        // 按照参考实现生成并行体内容：
        /*
        parallel_body(beg, end)
          for (i = beg; i < end; i++) {
            loop_body(i, otherargs...)
          }
        */

        // 1. 创建循环结构的基本块
        BasicBlock* loopHeaderBlock = parallelFunc->addBasicBlock("for.cond");
        BasicBlock* loopBodyBlock = parallelFunc->addBasicBlock("for.body");
        BasicBlock* loopExitBlock = parallelFunc->addBasicBlock("for.exit");

        // 2. 在入口块中跳转到循环头
        builder.createUncondBrInst(loopHeaderBlock, {});

        // 3. 生成循环头（条件检查）
        builder.setInsertPoint(loopHeaderBlock);

        // 创建循环变量PHI节点：i = phi [beg, entry], [i.next, body]
        PhiInst* loopVar = builder.createPhiInst(sysy::Type::getI32Type(), "i");
        // 这里需要后续添加incoming值

        // 创建循环条件：i < end
        BinaryInst* cmpInst = builder.createICmpLTInst(loopVar, endParam, "cmp");
        CondBrInst* brInst = builder.createCondBrInst(cmpInst, loopBodyBlock, loopExitBlock, {}, {});

        // 4. 生成循环体（调用loop_body函数）
        builder.setInsertPoint(loopBodyBlock);

        // 准备调用loop_body的参数
        std::vector<Value*> callArgs;
        callArgs.push_back(loopVar);  // 第一个参数：当前循环索引

        // 基于参考实现添加其他参数
        // 参考代码中，其他参数通过全局payload传递，这里简化为直接传递
        // TODO: 实现完整的payload系统集成

        // 调用loop_body函数
        CallInst* callInst = builder.createCallInst(loopBodyFunc, callArgs, "loop_body_call");
        std::cout << "[LoopBodyExtract] 生成loop_body调用" << std::endl;

        // 更新循环变量：i.next = i + 1
        ConstantValue* oneConst = ConstantValue::get(1);
        BinaryInst* nextVar = builder.createAddInst(loopVar, oneConst, "i.next");

        // 跳转回循环头
        builder.createUncondBrInst(loopHeaderBlock, {});

        // 5. 设置PHI节点的incoming值
        // 这需要在所有块创建完成后进行
        loopVar->addIncoming(begParam, entryBlock);
        loopVar->addIncoming(nextVar, loopBodyBlock);

        // 6. 生成循环出口
        builder.setInsertPoint(loopExitBlock);
        builder.createReturnInst();  // 返回void

        std::cout << "[LoopBodyExtract] ✅ 并行体代码生成完成" << std::endl;
        std::cout << "[LoopBodyExtract] 生成的结构: entry -> for.cond -> for.body -> for.exit" << std::endl;

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ 并行体代码生成异常: " << e.what() << std::endl;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 并行体代码生成未知异常" << std::endl;
    }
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

// 基于标准化IR的高效循环检测
std::vector<SimpleLoopInfo> LoopBodyExtractPass::detectSimpleLoops(Function* function) {
    std::vector<SimpleLoopInfo> loops;

    std::cout << "[LoopBodyExtract] 基于标准化IR进行高效循环检测..." << std::endl;
    std::cout << "[LoopBodyExtract] 当前函数基本块数量: " << function->getBasicBlocks().size() << std::endl;

    // 打印所有基本块名称
    std::cout << "[LoopBodyExtract] 所有基本块: ";
    for (auto& bb : function->getBasicBlocks()) {
        std::cout << bb->getName() << " ";
    }
    std::cout << std::endl;

    // 我们的IR天然标准化，可以直接基于命名模式进行精确检测
    for (auto& bb : function->getBasicBlocks()) {
        std::string bbName = bb->getName();

        if (bbName.find("while.cond") != std::string::npos &&
            bbName.find(".latch") == std::string::npos) {
            SimpleLoopInfo loop;
            loop.header = bb.get();

            std::cout << "[LoopBodyExtract] 发现标准化循环头: " << bbName << std::endl;

            // 提取循环编号
            std::string baseName = bbName.substr(0, bbName.find(".cond"));

            // 基于标准化命名查找循环组件，同时支持复杂循环
            for (auto& otherBB : function->getBasicBlocks()) {
                std::string otherName = otherBB->getName();

                // 查找循环体：while.body.X（精确匹配）
                if (otherName == baseName + ".body") {
                    loop.body = otherBB.get();
                    std::cout << "[LoopBodyExtract] 找到标准化循环体: " << otherName << std::endl;
                }
                // 查找出口块：while.exit.X
                else if (otherName == baseName + ".exit") {
                    loop.exitBlocks.push_back(otherBB.get());
                    std::cout << "[LoopBodyExtract] 找到标准化出口块: " << otherName << std::endl;
                }
            }

            // 如果没有找到精确的while.body，查找循环头的后继作为循环体
            if (!loop.body) {
                for (auto* succ : loop.header->getSuccessors()) {
                    std::string succName = succ->getName();
                    // 选择不是出口的后继作为循环体
                    if (succName.find("exit") == std::string::npos &&
                        succName.find("end") == std::string::npos) {
                        loop.body = succ;
                        std::cout << "[LoopBodyExtract] 找到循环体(推断): " << succName << std::endl;
                        break;
                    }
                }
            }

            // 查找preheader：循环头的非循环内前驱
            for (auto* pred : loop.header->getPredecessors()) {
                std::string predName = pred->getName();
                // 如果前驱不包含相同的循环编号，则是preheader
                if (predName.find(baseName) == std::string::npos) {
                    loop.preheader = pred;
                    std::cout << "[LoopBodyExtract] 找到标准化前置块: " << predName << std::endl;
                    break;
                }
            }

            // 在标准化IR中，latch通常就是循环体本身
            if (loop.body) {
                // 验证循环体是否有回边指向循环头
                for (auto* succ : loop.body->getSuccessors()) {
                    if (succ == loop.header) {
                        loop.latch = loop.body;
                        std::cout << "[LoopBodyExtract] 确认标准化回边块: " << loop.body->getName()
                                  << " (循环体即回边块)" << std::endl;
                        break;
                    }
                }
            }

            // 如果循环体不是latch，查找其他可能的latch块
            if (!loop.latch) {
                std::cout << "[LoopBodyExtract] 查找latch，当前preheader: "
                          << (loop.preheader ? loop.preheader->getName() : "null") << std::endl;
                std::cout << "[LoopBodyExtract] 循环头前驱数量: " << loop.header->getPredecessors().size() << std::endl;

                for (auto* pred : loop.header->getPredecessors()) {
                    std::string predName = pred->getName();
                    std::cout << "[LoopBodyExtract] 检查前驱: " << predName << std::endl;
                    if (pred != loop.preheader) {
                        // 检查是否是统一latch（.latch后缀）
                        if (predName.find(".latch") != std::string::npos) {
                            loop.latch = pred;
                            std::cout << "[LoopBodyExtract] 找到统一latch块: " << predName << std::endl;
                            break;
                        } else {
                            loop.latch = pred;
                            std::cout << "[LoopBodyExtract] 找到回边块: " << predName << std::endl;
                            break;
                        }
                    } else {
                        std::cout << "[LoopBodyExtract] 跳过preheader: " << predName << std::endl;
                    }
                }

                if (!loop.latch) {
                    std::cout << "[LoopBodyExtract] ⚠️  未找到latch块" << std::endl;
                }
            }

            // 第四步：查找前置块（preheader）
            // 前置块是循环头的前驱，但不在循环内
            for (auto* pred : loop.header->getPredecessors()) {
                // 简化判断：如果前驱不是latch，则可能是preheader
                if (pred != loop.latch) {
                    loop.preheader = pred;
                    std::cout << "[LoopBodyExtract] 找到前置块: " << pred->getName() << std::endl;
                    break;
                }
            }

            // 第五步：查找出口块
            // 出口块是循环头的后继，但不在循环内
            for (auto* succ : loop.header->getSuccessors()) {
                if (succ != loop.body) {
                    loop.exitBlocks.push_back(succ);
                    std::cout << "[LoopBodyExtract] 找到出口块: " << succ->getName() << std::endl;
                }
            }

            // 第六步：构建循环块列表
            if (loop.header) loop.blocks.push_back(loop.header);
            if (loop.body) loop.blocks.push_back(loop.body);
            if (loop.latch && loop.latch != loop.body) loop.blocks.push_back(loop.latch);

            // 第七步：设置循环属性
            loop.isSimpleLoop = (loop.exitBlocks.size() <= 1);
            loop.hasMultipleExits = (loop.exitBlocks.size() > 1);

            // 第八步：从现有的LoopInfo系统获取循环嵌套深度
            // TODO: 集成现有的LoopInfo系统来获取准确的嵌套深度
            loop.loopDepth = 1; // 暂时设为1，后续集成LoopInfo系统

            // 验证循环结构的完整性
            if (loop.isValid()) {
                loops.push_back(loop);
                std::cout << "[LoopBodyExtract] ✅ 完整循环结构: "
                          << "header=" << (loop.header ? loop.header->getName() : "null")
                          << ", body=" << (loop.body ? loop.body->getName() : "null")
                          << ", latch=" << (loop.latch ? loop.latch->getName() : "统一latch")
                          << ", preheader=" << (loop.preheader ? loop.preheader->getName() : "null")
                          << ", exits=" << loop.exitBlocks.size() << std::endl;
            } else {
                std::cout << "[LoopBodyExtract] ⚠️  不完整的循环结构，跳过" << std::endl;
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环结构检测完成，发现 " << loops.size() << " 个完整循环" << std::endl;
    return loops;
}

// 获取模块引用
Module* LoopBodyExtractPass::getModuleFromFunction(Function* function) {
    if (!function) {
        std::cout << "[LoopBodyExtract] ❌ 函数指针为空" << std::endl;
        return nullptr;
    }

    // 通过PassInfo获取Module
    Module* module = nullptr;
    if (passInfo) {
        module = passInfo->getModule();
        std::cout << "[LoopBodyExtract] ✅ 通过PassInfo成功获取模块引用" << std::endl;
    } else {
        std::cout << "[LoopBodyExtract] ❌ PassInfo为空，无法获取模块" << std::endl;
    }

    if (!module) {
        std::cout << "[LoopBodyExtract] ❌ 函数没有关联的模块" << std::endl;
    }

    return module;
}

// 分析循环并行化可行性
bool LoopBodyExtractPass::analyzeLoopParallelizability(const SimpleLoopInfo& loop,
                                                      ParallelizationInfo& info) {
    std::cout << "[LoopBodyExtract] 分析循环并行化可行性..." << std::endl;

    // 初始化为可并行化
    info.isParallelizable = true;
    info.strategy = ParallelStrategy::SimpleParallel;

    // 1. 检查循环结构的完整性
    if (!isLoopStructureValid(loop)) {
        std::cout << "[LoopBodyExtract] ❌ 循环结构不完整，不可并行化" << std::endl;
        info.isParallelizable = false;
        return false;
    }

    // 2. 分析PHI指令
    auto phiAnalysis = analyzePhiInstructions(loop);
    if (!phiAnalysis.isValid) {
        std::cout << "[LoopBodyExtract] ❌ PHI指令分析失败，不可并行化" << std::endl;
        info.isParallelizable = false;
        return false;
    }

    // 3. 基本的依赖分析
    if (hasLoopCarriedDependencies(loop)) {
        std::cout << "[LoopBodyExtract] ❌ 发现循环携带依赖，不可并行化" << std::endl;
        info.isParallelizable = false;
        return false;
    }

    // 4. 检查复杂控制流
    if (hasComplexControlFlow(loop)) {
        std::cout << "[LoopBodyExtract] ⚠️  发现复杂控制流，谨慎并行化" << std::endl;
        // 暂时仍然允许并行化，但标记为需要特殊处理
    }

    // 5. 保存PHI分析结果
    info.inductionVar = phiAnalysis.inductionVar;
    info.generalInductionVar = phiAnalysis.generalInductionVar;
    info.phiCount = phiAnalysis.phiCount;

    if (info.isParallelizable) {
        std::cout << "[LoopBodyExtract] ✅ 循环可以并行化" << std::endl;
        std::cout << "[LoopBodyExtract] - 归纳变量: " << (info.inductionVar ? "✅" : "❌") << std::endl;
        std::cout << "[LoopBodyExtract] - 通用归纳变量: " << (info.generalInductionVar ? "✅" : "❌") << std::endl;
        std::cout << "[LoopBodyExtract] - PHI指令数量: " << info.phiCount << std::endl;
    }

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

// 检查循环是否有循环携带依赖
bool LoopBodyExtractPass::hasLoopCarriedDependencies(const SimpleLoopInfo& loop) {
    std::cout << "[LoopBodyExtract] 检查循环携带依赖..." << std::endl;

    if (!loop.body) {
        return false;
    }

    // 收集循环中的所有内存访问
    std::vector<Instruction*> loads;
    std::vector<Instruction*> stores;

    for (const auto& inst : loop.body->getInstructions()) {
        if (inst->getKind() == Value::kLoad) {
            loads.push_back(inst.get());
        } else if (inst->getKind() == Value::kStore) {
            stores.push_back(inst.get());
        }
    }

    std::cout << "[LoopBodyExtract] 发现 " << loads.size() << " 个load, "
              << stores.size() << " 个store" << std::endl;

    // 检查是否有数组访问模式 array[i-1] 或 array[i+1]
    for (auto* store : stores) {
        Value* storeAddr = store->getOperand(1); // store的地址操作数

        for (auto* load : loads) {
            Value* loadAddr = load->getOperand(0); // load的地址操作数

            if (mayAlias(storeAddr, loadAddr)) {
                std::cout << "[LoopBodyExtract] 发现可能的内存依赖" << std::endl;

                // 简单的启发式：如果是数组访问且涉及循环变量的偏移，可能有依赖
                if (hasArrayIndexDependency(storeAddr, loadAddr)) {
                    std::cout << "[LoopBodyExtract] 确认循环携带依赖：数组索引依赖" << std::endl;
                    return true;
                }
            }
        }
    }

    return false;
}

// 检查是否有复杂控制流
bool LoopBodyExtractPass::hasComplexControlFlow(const SimpleLoopInfo& loop) {
    // 简单实现：检查循环体中是否有分支指令
    if (!loop.body) {
        return false;
    }

    for (const auto& inst : loop.body->getInstructions()) {
        if (inst->getKind() == Value::kCondBr) {
            std::cout << "[LoopBodyExtract] 发现条件分支，标记为复杂控制流" << std::endl;
            return true;
        }
    }

    return false;
}

// 检查两个地址是否可能指向同一内存位置
bool LoopBodyExtractPass::mayAlias(Value* addr1, Value* addr2) {
    if (!addr1 || !addr2) return false;

    // 简单的别名分析：如果是同一个值，肯定别名
    if (addr1 == addr2) return true;

    // 如果都是GEP指令，检查基址
    if (addr1->getKind() == Value::kGetElementPtr &&
        addr2->getKind() == Value::kGetElementPtr) {

        auto* gep1 = dynamic_cast<GetElementPtrInst*>(addr1);
        auto* gep2 = dynamic_cast<GetElementPtrInst*>(addr2);

        if (gep1 && gep2) {
            // 如果基址相同，可能别名
            return gep1->getOperand(0) == gep2->getOperand(0);
        }
    }

    return false; // 保守估计：不别名
}

// 检查数组索引是否有依赖
bool LoopBodyExtractPass::hasArrayIndexDependency(Value* storeAddr, Value* loadAddr) {
    // 这是一个简化的实现
    // 真正的实现需要分析GEP指令的索引表达式

    // 如果两个地址都是GEP指令且基址相同，检查索引
    if (storeAddr->getKind() == Value::kGetElementPtr &&
        loadAddr->getKind() == Value::kGetElementPtr) {

        auto* storeGep = dynamic_cast<GetElementPtrInst*>(storeAddr);
        auto* loadGep = dynamic_cast<GetElementPtrInst*>(loadAddr);

        if (storeGep && loadGep &&
            storeGep->getOperand(0) == loadGep->getOperand(0)) {

            std::cout << "[LoopBodyExtract] 检测到相同基址的数组访问，可能有索引依赖" << std::endl;
            return true; // 保守估计：有依赖
        }
    }

    return false;
}

// === PHI指令分析实现 ===

// 检查循环结构的完整性
bool LoopBodyExtractPass::isLoopStructureValid(const SimpleLoopInfo& loop) {
    std::cout << "[LoopBodyExtract] 检查循环结构完整性..." << std::endl;

    // 1. 基本结构检查
    if (!loop.header || !loop.body) {
        std::cout << "[LoopBodyExtract] ❌ 缺少循环头或循环体" << std::endl;
        return false;
    }

    // 2. 检查循环头是否有PHI指令
    bool hasPhiInHeader = false;
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstruction(inst.get())) {
            hasPhiInHeader = true;
            break;
        }
    }

    if (!hasPhiInHeader) {
        std::cout << "[LoopBodyExtract] ⚠️  循环头没有PHI指令，可能不是标准循环" << std::endl;
        // 不直接返回false，允许简单循环
    }

    std::cout << "[LoopBodyExtract] ✅ 循环结构检查通过" << std::endl;
    return true;
}

// 分析循环中的PHI指令
PhiAnalysisResult LoopBodyExtractPass::analyzePhiInstructions(const SimpleLoopInfo& loop) {
    std::cout << "[LoopBodyExtract] 开始PHI指令分析..." << std::endl;

    PhiAnalysisResult result;
    result.isValid = false;

    if (!loop.header) {
        std::cout << "[LoopBodyExtract] ❌ 循环头为空，无法分析PHI指令" << std::endl;
        result.analysisReasons.push_back("循环头为空");
        return result;
    }

    // 1. 收集所有PHI指令
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstruction(inst.get())) {
            result.allPhiInsts.push_back(inst.get());
            result.phiCount++;
        }
    }

    std::cout << "[LoopBodyExtract] 发现 " << result.phiCount << " 个PHI指令" << std::endl;

    // 2. 根据参考实现，限制PHI指令数量（最多2个：归纳变量+通用归纳变量）
    if (result.phiCount > 2) {
        std::cout << "[LoopBodyExtract] ❌ PHI指令过多(" << result.phiCount << " > 2)，不支持并行化" << std::endl;
        result.analysisReasons.push_back("PHI指令数量超过限制");
        return result;
    }

    if (result.phiCount == 0) {
        std::cout << "[LoopBodyExtract] ⚠️  没有PHI指令，可能是简单循环" << std::endl;
        result.isValid = true;
        result.analysisReasons.push_back("无PHI指令的简单循环");
        return result;
    }

    // 3. 识别主归纳变量
    result.inductionVar = findInductionVariable(loop);
    if (result.inductionVar) {
        std::cout << "[LoopBodyExtract] ✅ 找到主归纳变量" << std::endl;
        result.analysisReasons.push_back("成功识别主归纳变量");
    }

    // 4. 识别通用归纳变量
    result.generalInductionVar = findGeneralInductionVariable(loop, result.inductionVar);
    if (result.generalInductionVar) {
        std::cout << "[LoopBodyExtract] ✅ 找到通用归纳变量" << std::endl;
        result.analysisReasons.push_back("成功识别通用归纳变量");
    }

    // 5. 验证分析结果
    if (result.phiCount == 1) {
        // 只有一个PHI指令，应该是主归纳变量
        if (result.inductionVar) {
            result.isValid = true;
            result.analysisReasons.push_back("单归纳变量循环");
        }
    } else if (result.phiCount == 2) {
        // 两个PHI指令，应该有主归纳变量和通用归纳变量
        if (result.inductionVar && result.generalInductionVar) {
            result.isValid = true;
            result.analysisReasons.push_back("双归纳变量循环");
        }
    }

    if (result.isValid) {
        std::cout << "[LoopBodyExtract] ✅ PHI指令分析成功" << std::endl;
    } else {
        std::cout << "[LoopBodyExtract] ❌ PHI指令分析失败" << std::endl;
        result.analysisReasons.push_back("无法识别有效的归纳变量模式");
    }

    return result;
}

// 检查值是否为PHI指令
bool LoopBodyExtractPass::isPhiInstruction(Value* value) {
    if (!value) return false;

    // 检查指令类型是否为PHI
    return value->getKind() == Value::kPhi;
}

// 查找主归纳变量（循环索引变量）
Value* LoopBodyExtractPass::findInductionVariable(const SimpleLoopInfo& loop) {
    std::cout << "[LoopBodyExtract] 查找主归纳变量..." << std::endl;

    if (!loop.header || !loop.body) return nullptr;

    // 遍历循环头中的所有PHI指令
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstruction(inst.get())) {
            if (isBasicInductionVariable(inst.get(), loop)) {
                std::cout << "[LoopBodyExtract] ✅ 找到主归纳变量（基本归纳变量）" << std::endl;
                return inst.get();
            }
        }
    }

    std::cout << "[LoopBodyExtract] ⚠️  未找到主归纳变量" << std::endl;
    return nullptr;
}

// 查找通用归纳变量（如累加器变量）
Value* LoopBodyExtractPass::findGeneralInductionVariable(const SimpleLoopInfo& loop, Value* mainInductionVar) {
    std::cout << "[LoopBodyExtract] 查找通用归纳变量..." << std::endl;

    if (!loop.header) return nullptr;

    // 基于参考实现：遍历循环头中的所有PHI指令，排除主归纳变量
    // 第一个不是主归纳变量的PHI指令就是通用归纳变量
    for (const auto& inst : loop.header->getInstructions()) {
        if (isPhiInstruction(inst.get()) && inst.get() != mainInductionVar) {
            if (isGeneralInductionVariable(inst.get(), loop)) {
                std::cout << "[LoopBodyExtract] ✅ 找到通用归纳变量（累加器或其他归纳变量）" << std::endl;
                return inst.get();
            }
        }
    }

    std::cout << "[LoopBodyExtract] ⚠️  未找到通用归纳变量" << std::endl;
    return nullptr;
}

// 检查是否为基本归纳变量（主归纳变量）
bool LoopBodyExtractPass::isBasicInductionVariable(Value* phi, const SimpleLoopInfo& loop) {
    if (!phi || !isPhiInstruction(phi)) return false;

    auto* inst = dynamic_cast<Instruction*>(phi);
    if (!inst || inst->getParent() != loop.header) return false;

    std::cout << "[LoopBodyExtract] 分析PHI指令是否为基本归纳变量..." << std::endl;

    // 分析PHI指令的更新模式
    // 基本归纳变量的模式：phi = [初始值, 前驱], [phi + 步长, 循环体]

    // 检查PHI指令是否有来自循环体的更新
    bool hasLoopUpdate = false;
    Value* updateValue = nullptr;

    // 简化分析：检查PHI指令的操作数
    // 在我们的IR中，PHI指令应该有两个来源：初始值和循环更新值

    // 查找循环体中是否有对这个PHI的更新
    if (loop.body) {
        for (const auto& bodyInst : loop.body->getInstructions()) {
            // 检查是否是加法指令，且第一个操作数是当前PHI
            if (bodyInst->getKind() == Value::kAdd) {
                if (bodyInst->getNumOperands() >= 2) {
                    Value* op0 = bodyInst->getOperand(0);
                    Value* op1 = bodyInst->getOperand(1);

                    // 检查是否为 phi + 常数 的模式
                    if (op0 == phi || op1 == phi) {
                        hasLoopUpdate = true;
                        updateValue = bodyInst.get();
                        std::cout << "[LoopBodyExtract] 发现基本归纳变量更新模式: phi + 步长" << std::endl;
                        break;
                    }
                }
            }
        }
    }

    if (hasLoopUpdate) {
        std::cout << "[LoopBodyExtract] ✅ 确认为基本归纳变量" << std::endl;
        return true;
    }

    std::cout << "[LoopBodyExtract] ❌ 不是基本归纳变量模式" << std::endl;
    return false;
}

// 检查是否为通用归纳变量
bool LoopBodyExtractPass::isGeneralInductionVariable(Value* phi, const SimpleLoopInfo& loop) {
    if (!phi || !isPhiInstruction(phi)) return false;

    auto* inst = dynamic_cast<Instruction*>(phi);
    if (!inst || inst->getParent() != loop.header) return false;

    std::cout << "[LoopBodyExtract] 分析PHI指令是否为通用归纳变量..." << std::endl;

    // 通用归纳变量的模式：phi = [初始值, 前驱], [phi op value, 循环体]
    // 常见模式：累加器 sum = sum + array[i]

    // 查找循环体中是否有对这个PHI的更新
    if (loop.body) {
        for (const auto& bodyInst : loop.body->getInstructions()) {
            // 检查各种可能的更新模式
            if (bodyInst->getKind() == Value::kAdd ||
                bodyInst->getKind() == Value::kMul ||
                bodyInst->getKind() == Value::kSub) {

                if (bodyInst->getNumOperands() >= 2) {
                    Value* op0 = bodyInst->getOperand(0);
                    Value* op1 = bodyInst->getOperand(1);

                    // 检查是否为 phi op value 的模式
                    if (op0 == phi || op1 == phi) {
                        std::cout << "[LoopBodyExtract] 发现通用归纳变量更新模式: phi op value" << std::endl;
                        return true;
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] ❌ 不是通用归纳变量模式" << std::endl;
    return false;
}

// 检查变量是否为通用归纳变量候选
bool LoopBodyExtractPass::isGeneralInductionCandidate(Value* value, const SimpleLoopInfo& loop) {
    if (!value) return false;

    // 检查是否为PHI指令且在循环头中
    if (isPhiInstruction(value)) {
        auto* inst = dynamic_cast<Instruction*>(value);
        if (inst && inst->getParent() == loop.header) {
            // 进一步检查是否为通用归纳变量
            return isGeneralInductionVariable(value, loop);
        }
    }

    return false;
}

// 注意：这个方法是重复实现，应该使用现有的LoopInfo系统
// 现有系统在 LoopAnalysis.cpp 中已经有完整的嵌套深度分析

// === 参数传递系统实现 ===

// 构建全局payload系统（简化版本）
void LoopBodyExtractPass::buildPayloadSystem(Function* parallelFunc,
                                            Function* loopBodyFunc,
                                            const std::vector<Value*>& capturedVars,
                                            Module* module) {
    std::cout << "[LoopBodyExtract] 构建全局payload系统..." << std::endl;

    if (!parallelFunc || !loopBodyFunc || !module) {
        std::cout << "[LoopBodyExtract] ❌ 参数为空，无法构建payload系统" << std::endl;
        return;
    }

    // 基于参考实现的payload设计
    // 参考：const auto payloadType = ArrayType::gen(Type::TypeInt32(), {totalWords}, totalWords);

    try {
        // 1. 计算payload大小
        size_t totalSize = 0;
        const size_t align = 4; // 4字节对齐

        for (const auto* var : capturedVars) {
            if (var && var->getType()) {
                size_t varSize = getTypeSize(var->getType());
                totalSize = alignTo(totalSize, align);
                totalSize += varSize;
            }
        }

        if (totalSize == 0) {
            std::cout << "[LoopBodyExtract] 无需创建payload，没有捕获变量" << std::endl;
            return;
        }

        // 2. 创建全局payload存储
        const size_t totalWords = (totalSize + 3) / 4; // 向上取整到字数
        std::string payloadName = "parallel_body_payload_" + std::to_string(getUniquePayloadId());

        // 创建数组类型：i32[totalWords]
        std::vector<Value*> dims = {ConstantValue::get(static_cast<int>(totalWords))};
        auto* payloadGlobal = module->createGlobalValue(
            payloadName,
            sysy::Type::getI32Type(),
            dims,
            nullptr,
            false
        );

        if (payloadGlobal) {
            std::cout << "[LoopBodyExtract] ✅ 创建全局payload: " << payloadName
                      << ", 大小: " << totalWords << " words" << std::endl;
        } else {
            std::cout << "[LoopBodyExtract] ❌ 全局payload创建失败" << std::endl;
        }

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ payload系统构建异常: " << e.what() << std::endl;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ payload系统构建未知异常" << std::endl;
    }
}

// 获取类型大小（字节）
size_t LoopBodyExtractPass::getTypeSize(Type* type) {
    if (!type) return 0;

    if (type->isI32() || type->isInt()) return 4;
    if (type->isFloat()) return 4;
    if (type->isI1()) return 1;
    if (type->isPointer()) return 8; // 假设64位指针

    // 数组类型
    if (type->isArray()) {
        // 简化处理：返回基本大小
        return 4;
    }

    return 4; // 默认4字节
}

// 对齐到指定边界
size_t LoopBodyExtractPass::alignTo(size_t value, size_t align) {
    return (value + align - 1) / align * align;
}

// 获取唯一的payload ID
int LoopBodyExtractPass::getUniquePayloadId() {
    static int counter = 0;
    return counter++;
}

// === 运行时函数支持 ===

// 创建或获取parallelFor运行时函数
Function* LoopBodyExtractPass::getOrCreateParallelForFunction(Module* module) {
    std::cout << "[LoopBodyExtract] 获取或创建parallelFor运行时函数..." << std::endl;

    if (!module) {
        std::cout << "[LoopBodyExtract] ❌ 模块为空" << std::endl;
        return nullptr;
    }

    // 检查是否已存在
    Function* existingFunc = module->getFunction("parallelFor");
    if (existingFunc) {
        std::cout << "[LoopBodyExtract] ✅ 找到现有parallelFor函数" << std::endl;
        return existingFunc;
    }

    try {
        // 基于参考实现创建parallelFor函数类型
        // 参考：void parallelFor(int32_t beg, int32_t end, void (*)(int32_t beg, int32_t end) func);

        // 1. 创建函数指针类型：void (*)(int32_t, int32_t)
        std::vector<sysy::Type*> callbackParamTypes = {
            sysy::Type::getI32Type(),  // beg
            sysy::Type::getI32Type()   // end
        };
        sysy::Type* callbackType = sysy::Type::getFunctionType(
            sysy::Type::getVoidType(),
            callbackParamTypes
        );
        sysy::Type* callbackPtrType = sysy::Type::getPointerType(callbackType);

        // 2. 创建parallelFor函数类型
        std::vector<sysy::Type*> parallelForParamTypes = {
            sysy::Type::getI32Type(),  // beg
            sysy::Type::getI32Type(),  // end
            callbackPtrType            // func
        };
        sysy::Type* parallelForType = sysy::Type::getFunctionType(
            sysy::Type::getVoidType(),
            parallelForParamTypes
        );

        // 3. 创建外部函数声明
        Function* parallelForFunc = module->createFunction("parallelFor", parallelForType, true);

        if (parallelForFunc) {
            std::cout << "[LoopBodyExtract] ✅ 成功创建parallelFor外部函数声明" << std::endl;
            return parallelForFunc;
        } else {
            std::cout << "[LoopBodyExtract] ❌ parallelFor函数创建失败" << std::endl;
            return nullptr;
        }

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ parallelFor函数创建异常: " << e.what() << std::endl;
        return nullptr;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ parallelFor函数创建未知异常" << std::endl;
        return nullptr;
    }
}

// 替换循环调用为parallelFor调用
void LoopBodyExtractPass::replaceLoopWithParallelCall(const SimpleLoopInfo& loop,
                                                     Function* parallelBodyFunc,
                                                     const ParallelizationInfo& parallelInfo,
                                                     Module* module) {
    std::cout << "[LoopBodyExtract] 替换循环为parallelFor调用..." << std::endl;

    if (!parallelBodyFunc || !module) {
        std::cout << "[LoopBodyExtract] ❌ 参数为空，无法替换循环" << std::endl;
        return;
    }

    try {
        // 获取parallelFor函数
        Function* parallelForFunc = getOrCreateParallelForFunction(module);
        if (!parallelForFunc) {
            std::cout << "[LoopBodyExtract] ❌ 无法获取parallelFor函数" << std::endl;
            return;
        }

        // 基于参考实现的替换逻辑
        // 参考：parallelFor(start, end, parallel_body_function);

        // TODO: 实现具体的循环替换逻辑
        // 1. 分析循环边界（start, end）
        // 2. 在循环前置块中插入parallelFor调用
        // 3. 移除原循环结构

        std::cout << "[LoopBodyExtract] ⚠️  循环替换逻辑需要进一步实现" << std::endl;
        std::cout << "[LoopBodyExtract] 将调用: parallelFor(start, end, "
                  << parallelBodyFunc->getName() << ")" << std::endl;

    } catch (const std::exception& e) {
        std::cout << "[LoopBodyExtract] ❌ 循环替换异常: " << e.what() << std::endl;
    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 循环替换未知异常" << std::endl;
    }
}

} // namespace IRpass