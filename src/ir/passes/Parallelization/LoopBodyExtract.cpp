#include "Parallelization/LoopBodyExtract.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "ir/analysis/LoopAnalysis.h"
#include "ir/analysis/ParallelizabilityAnalysis.h"
#include "IRUtils.h"

#include <iostream>
#include <memory>
#include <map>
#include <unordered_set>
#include <set>
#include <unordered_set>
using namespace std;
using namespace sysy;
namespace IRpass {

// 全局计数器，用于生成唯一的全局变量名
static int globalPayloadCounter = 0;
static std::map<Function*, GlobalValue*> functionToPayload;

bool LoopBodyExtractPass::runOnTarget(Function* function) {
    std::cout << "[LoopBodyExtract] 处理函数: " << function->getName() << std::endl;

    bool changed = false;
    

    // 清空之前的结果
    extractedLoops.clear();

    // 1. 获取已经标准化的循环信息
    auto loopsinfo = findParallelizableLoops(function);

    for (const auto& parallelInfo : loopsinfo) {
        if (parallelInfo.isParallelizable) {
            // 2. 提取循环体到新函数
            Function* extractedFunc = extractLoopToNewFunction(parallelInfo, function);

            if (extractedFunc) {
                std::cout << "[LoopBodyExtract] 成功提取循环体到新函数: " << extractedFunc->getName() << std::endl;

                // 3. 从映射中获取已计算的inputs、outputs和preheader
                auto inputsIt = extractedFunctionInputs.find(extractedFunc);
                auto outputsIt = extractedFunctionOutputs.find(extractedFunc);
                auto preheaderIt = extractedFunctionPreheaders.find(extractedFunc);
                auto exitIt=  extractedFunctionexits.find(extractedFunc);
                if (inputsIt != extractedFunctionInputs.end() &&
                    outputsIt != extractedFunctionOutputs.end() &&
                    preheaderIt != extractedFunctionPreheaders.end() &&
                    exitIt != extractedFunctionexits.end()) {
                    const std::vector<Value*>& inputs = inputsIt->second;
                    const std::vector<Value*>& outputs = outputsIt->second;
                    BasicBlock* preheader = preheaderIt->second;

                    // 4. 替换原循环为函数调用
                    BasicBlock* exitBlock = exitIt->second;
                    replaceLoopWithCall(parallelInfo, extractedFunc, inputs, outputs, preheader, exitBlock);
                } else {
                    std::cout << "[LoopBodyExtract] 错误: 找不到函数对应的输入输出或preheader信息" << std::endl;
                }

                // 4. 记录提取的循环信息
                ExtractedParallelLoopInfo extractedInfo;
                extractedInfo.extractedFunc = extractedFunc;
                extractedInfo.originalLoopHeader = parallelInfo.loop.header;
                extractedInfo.originalFunction = function;
                extractedLoops.push_back(extractedInfo);

                changed = true;
                std::cout << "[LoopBodyExtract] 成功提取循环到函数: "
                         << extractedFunc->getName() << std::endl;
            }
        }
    }

    return changed;
}

std::vector<ParallelizationInfo> LoopBodyExtractPass::findParallelizableLoops(Function* function) {
    std::vector<ParallelizationInfo> parallelLoops;

    // 检查是否有 passInfo
    if (!passInfo) {
        std::cout << "[LoopBodyExtract] 警告: 没有可用的分析信息管理器" << std::endl;
        return parallelLoops;
    }

    // 获取已有的并行化分析结果
    ParallelizabilityInfo* analysis = passInfo->getParallelizabilityInfo(function);
    if (!analysis) {
        std::cout << "[LoopBodyExtract] 没有并行化分析信息，创建临时分析..." << std::endl;
        // 创建临时的并行化分析
        analysis = new ParallelizabilityInfo(function, passInfo);
        std::cout << "[LoopBodyExtract] 临时并行化分析创建完成" << std::endl;
    }

    std::cout << "\n========== [LoopBodyExtract] 并行化分析结果测试 ==========" << std::endl;
    std::cout << "[LoopBodyExtract] 成功获取并行化分析信息" << std::endl;
    std::cout << "[LoopBodyExtract] 分析对象地址: " << analysis << std::endl;

    // 获取所有分析结果进行测试
    const auto& allResults = analysis->getAllResults();
    std::cout << "[LoopBodyExtract] 总共分析了 " << allResults.size() << " 个循环" << std::endl;

    // 获取函数中的所有循环
    LoopInfo* loopInfo = passInfo->getLoopInfo(function);
    if (!loopInfo) {
        std::cout << "[LoopBodyExtract] 警告: 无法获取循环分析信息" << std::endl;
        return parallelLoops;
    }

    // 分析每个循环
    std::cout << "[LoopBodyExtract] 找到 " << loopInfo->loops.size() << " 个循环" << std::endl;
    for (Loop* loop : loopInfo->loops) {
        auto loopHeader = loop->header;
        std::cout << "[LoopBodyExtract] 分析循环头: " << (loopHeader ? loopHeader->getName() : "null") << std::endl;

        // 正确处理 optional 返回值
        std::optional<ParallelizationInfo> optParallelInfo = analysis->getLoopParallelizationInfo(loopHeader);

        if (optParallelInfo.has_value()) {
            const ParallelizationInfo& parallelInfo = optParallelInfo.value();
            std::cout << "[LoopBodyExtract] 循环 " << loopHeader->getName() << " 可并行化: "
                      << (parallelInfo.isParallelizable ? "是" : "否") << std::endl;

            // 只添加可并行化的循环
            if (parallelInfo.isParallelizable) {
                parallelLoops.push_back(parallelInfo);  // 使用 push_back
                std::cout << "[LoopBodyExtract] 添加可并行化循环: " << loopHeader->getName() << std::endl;
            }
        } else {
            std::cout << "[LoopBodyExtract] 循环 " << loopHeader->getName() << " 没有并行化信息" << std::endl;
        }
    }

    return parallelLoops;
}

// 分析循环内定义但循环外使用的值（输出值）
std::vector<Value*> LoopBodyExtractPass::analyzeOutputValues(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> outputs;
    std::set<Value*> visited;

    if (!parallelInfo.loop.header) {
        return outputs;
    }

    // 遍历循环中的所有指令
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            // 检查这个指令的结果是否在循环外被使用
            for (auto* use : inst->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    BasicBlock* userBlock = userInst->getParent();
                    // 如果使用者在循环外
                    if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                        if (visited.find(inst.get()) == visited.end()) {
                            outputs.push_back(inst.get());
                            visited.insert(inst.get());
                            break; // 找到一个外部使用就够了
                        }
                    }
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << outputs.size() << " 个输出值" << std::endl;
    return outputs;
}

// 修复：改用i8*而不是void*，避免void*运算问题
GlobalValue* LoopBodyExtractPass::createGlobalPayload(Module* module,
                                                     const std::vector<Value*>& inputs,
                                                     const std::vector<Value*>& outputs) {
    // 计算需要的存储空间
    size_t totalValues = inputs.size() + outputs.size();
    if (totalValues == 0) totalValues = 1; // 至少分配1个元素

    // 修复：使用 i8* 指针数组类型而不是 void*
    Type* i8PtrType = Type::getPointerType(Type::getI8Type());
    Type* arrayType = Type::getArrayType(i8PtrType, {totalValues});
    Type* arrayPtrType = Type::getPointerType(arrayType);  // 指向数组的指针类型

    // 创建全局变量（必须是指针类型）
    std::string globalName = "loop_payload_" + std::to_string(globalPayloadCounter++);

    // 创建维度信息
    std::vector<Value*> dims;
    dims.push_back(ConstantValue::get(static_cast<int>(totalValues)));

    // 创建全局变量，参数：名称、类型、维度、初始值、是否常量
    std::cout << "[LoopBodyExtract] 准备创建全局变量: " << globalName << std::endl;
    std::cout << "[LoopBodyExtract] 数组指针类型是否有效: " << (arrayPtrType ? "是" : "否") << std::endl;
    std::cout << "[LoopBodyExtract] 维度数量: " << dims.size() << std::endl;

    GlobalValue* globalVar = module->createGlobalValue(globalName, arrayPtrType, dims, nullptr, false);

    std::cout << "[LoopBodyExtract] 全局变量创建成功: " << (globalVar ? "是" : "否") << std::endl;

    std::cout << "[LoopBodyExtract] 创建全局payload: " << globalName
              << " 大小: " << totalValues << " 个i8*指针" << std::endl;

    return globalVar;
}

Function* LoopBodyExtractPass::extractLoopToNewFunction(const ParallelizationInfo& parallelInfo,
                                                       Function* function) {
    if (!parallelInfo.isParallelizable || !function) {
        return nullptr;
    }

    Module* module = function->getParent();

    // 0. 在移动循环体之前记录preheader
    std::cout << "[LoopBodyExtract] 查找循环的preheader..." << std::endl;
    BasicBlock* loopHeader = parallelInfo.loop.header;
    BasicBlock* preheader = nullptr;

    for (BasicBlock* pred : loopHeader->getPredecessors()) {
        // 检查这个前驱是否在循环外部
        bool isExternal = true;
        for (BasicBlock* loopBlock : parallelInfo.loop.blocks) {
            if (pred == loopBlock) {
                isExternal = false;
                break;
            }
        }
        if (isExternal) {
            preheader = pred;
            break;
        }
    }

    if (!preheader) {
        std::cout << "[LoopBodyExtract] 错误: 找不到循环的preheader" << std::endl;
        return nullptr;
    }

    std::cout << "[LoopBodyExtract] 找到preheader: " << preheader->getName() << std::endl;

    // 0.5. 查找循环的出口块
    std::cout << "[LoopBodyExtract] 查找循环的出口块..." << std::endl;
    BasicBlock* exitBlock = nullptr;

    // 查找循环的出口块（循环外部的后继块）
    for (BasicBlock* loopBlock : parallelInfo.loop.blocks) {
        for (BasicBlock* successor : loopBlock->getSuccessors()) {
            // 检查后继是否在循环外部
            bool isExternal = true;
            for (BasicBlock* innerBlock : parallelInfo.loop.blocks) {
                if (successor == innerBlock) {
                    isExternal = false;
                    break;
                }
            }
            if (isExternal) {
                exitBlock = successor;
                break;
            }
        }
        if (exitBlock) break;
    }

    if (!exitBlock) {
        std::cout << "[LoopBodyExtract] 警告: 找不到循环出口块，使用默认处理" << std::endl;
        // 可以创建一个临时的出口块或使用其他默认处理
    } else {
        std::cout << "[LoopBodyExtract] 找到出口块: " << exitBlock->getName() << std::endl;
    }

    // 1. 分析输入和输出（只计算一次，避免重复）
    std::cout << "[LoopBodyExtract] 分析输入和输出参数..." << std::endl;
    std::vector<Value*> inputs = analyzeRequiredParameters(parallelInfo);
    std::vector<Value*> outputs = analyzeOutputValues(parallelInfo);
    std::cout << "[LoopBodyExtract] 输入参数数量: " << inputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << outputs.size() << std::endl;

    // 2. 创建全局 payload
    GlobalValue* payload = createGlobalPayload(module, inputs, outputs);

    // 3. 创建符合 CmmcForLoop 接口的函数: void func(int32_t beg, int32_t end)
    std::vector<Type*> paramTypes = {Type::getI32Type(), Type::getI32Type()};
    Type* returnType = Type::getVoidType();
    FunctionType* funcType = FunctionType::get(returnType, paramTypes);
    Function* newFunc = module->createFunction(generateExtractedFunctionName(), funcType);

    // 4. 在入口块中创建参数
    BasicBlock* entryBlock = newFunc->getEntryBlock();
    entryBlock->createArgument(Type::getI32Type(), "induc_start");
    entryBlock->createArgument(Type::getI32Type(), "induc_end");

    // 5. 存储输入输出、preheader和出口块信息到映射中（避免重复计算）
    extractedFunctionInputs[newFunc] = inputs;
    extractedFunctionOutputs[newFunc] = outputs;
    extractedFunctionPreheaders[newFunc] = preheader;
    extractedFunctionexits[newFunc] = exitBlock;  // 添加出口块映射

    // 保存输出参数的类型信息，避免后续访问已释放的指令
    std::vector<Type*> outputTypes;
    for (Value* output : outputs) {
        outputTypes.push_back(output->getType());
    }
    extractedFunctionOutputTypes[newFunc] = outputTypes;
    std::cout << "[LoopBodyExtract] 输入输出、preheader、出口块和输出类型信息已存储到映射中" << std::endl;

    // 6. 存储 payload 映射关系
    functionToPayload[newFunc] = payload;

    // 7. 复制循环体到新函数
    copyLoopBodyToFunction(parallelInfo, newFunc, payload, inputs, outputs);

    std::cout << "[LoopBodyExtract] 创建提取函数: " << newFunc->getName() << std::endl;
    return newFunc;
}

std::vector<Value*> LoopBodyExtractPass::analyzeRequiredParameters(const ParallelizationInfo& parallelInfo) {
    std::cout << "[LoopBodyExtract] 开始分析所需参数..." << std::endl;
    std::vector<Value*> parameters;

    if (!parallelInfo.loop.header) {
        std::cout << "[LoopBodyExtract] 错误: 循环头为空" << std::endl;
        return parameters;
    }
    std::cout << "[LoopBodyExtract] 循环头: " << parallelInfo.loop.header->getName() << std::endl;

    // 1. 不再将循环内部的phi（归纳变量）加入参数
    //    归纳变量通过提取后的函数形参(induc_start/induc_end)传递，
    //    若把phi纳入inputs，会在移动并删除原循环块后留下悬挂引用
    std::cout << "[LoopBodyExtract] 跳过将归纳变量phi加入参数" << std::endl;

    // 2. 分析循环体中使用的外部变量
    std::cout << "[LoopBodyExtract] 分析循环体中的外部变量..." << std::endl;
    std::set<Value*> visited; // 避免重复
    auto loopBlocks = parallelInfo.loop.getBlocks();
    std::cout << "[LoopBodyExtract] 循环块数量: " << loopBlocks.size() << std::endl;

    for (BasicBlock* block : loopBlocks) {
        std::cout << "[LoopBodyExtract] 分析块: " << (block ? block->getName() : "null") << std::endl;
        if (!block) continue;

        auto& instructions = block->getInstructions();
        std::cout << "[LoopBodyExtract] 块中指令数量: " << instructions.size() << std::endl;

        for (const auto& inst : instructions) {
            if (!inst) continue;

            int numOperands = inst->getNumOperands();
            for (int i = 0; i < numOperands; ++i) {
                Value* operand = inst->getOperand(i);
                if (!operand) continue;

                if (isExternalToLoop(operand, parallelInfo) &&
                    visited.find(operand) == visited.end()) {
                    std::cout << "[LoopBodyExtract] 找到外部变量，添加到参数列表" << std::endl;
                    parameters.push_back(operand);
                    visited.insert(operand);
                }
            }
        }
    }

    std::cout << "[LoopBodyExtract] 分析到 " << parameters.size() << " 个参数" << std::endl;

    // 输出每个参数的详细信息
    for (size_t i = 0; i < parameters.size(); ++i) {
        Value* param = parameters[i];
        std::cout << "[LoopBodyExtract] 参数 " << i << ": " << (param ? "有效" : "无效") << std::endl;
        if (param && param->hasName()) {
            std::cout << "[LoopBodyExtract] 参数 " << i << " 名称: " << param->getName() << std::endl;
        }
    }

    return parameters;
}

bool LoopBodyExtractPass::isExternalToLoop(Value* value, const ParallelizationInfo& parallelInfo) {
    if (!value) return false;
    
    // 常量不需要作为参数传递
    if (value->getKind() == Value::kConstant) {
        return false;
    }
    
    // 全局变量不需要作为参数传递
    if (value->getKind() == Value::kGlobal) {
        return false;
    }
    
    // 如果是指令，检查是否在循环外定义
    if (auto* inst = dynamic_cast<Instruction*>(value)) {
        BasicBlock* defBlock = inst->getParent();
        // 检查定义指令的基本块是否在循环中
        const auto& loopBlocks = parallelInfo.loop.getBlocks();
        return loopBlocks.find(defBlock) == loopBlocks.end();
    }
    
    return false;
}

// 分析循环中定义但在循环外使用的值
std::vector<Value*> analyzeLoopOutputs(const ParallelizationInfo& parallelInfo) {
    std::vector<Value*> outputs;
    
    // 遍历循环中的所有指令
    for (BasicBlock* block : parallelInfo.loop.getBlocks()) {
        for (const auto& inst : block->getInstructions()) {
            // 检查这个指令的结果是否在循环外被使用
            for (auto* use : inst->getUses()) {
                if (auto* userInst = dynamic_cast<Instruction*>(use->getUser())) {
                    BasicBlock* userBlock = userInst->getParent();
                    // 如果使用者在循环外
                    if (parallelInfo.loop.getBlocks().find(userBlock) == parallelInfo.loop.getBlocks().end()) {
                        outputs.push_back(inst.get());
                        break; // 找到一个外部使用就够了
                    }
                }
            }
        }
    }
    
    return outputs;
}

void LoopBodyExtractPass::copyLoopBodyToFunction(const ParallelizationInfo& parallelInfo,
                                                Function* targetFunc,
                                                GlobalValue* payload,
                                                const std::vector<Value*>& inputs,
                                                const std::vector<Value*>& outputs) {
    std::cout << "[LoopBodyExtract] 开始复制循环体到函数" << std::endl;
    std::cout << "[LoopBodyExtract] 目标函数: " << (targetFunc ? targetFunc->getName() : "null") << std::endl;
    std::cout << "[LoopBodyExtract] payload: " << (payload ? "有效" : "null") << std::endl;
    std::cout << "[LoopBodyExtract] 输入参数数量: " << inputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << outputs.size() << std::endl;

    if (!targetFunc || !payload) {
        std::cout << "[LoopBodyExtract] 错误: targetFunc或payload为空，退出" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 获取entry块..." << std::endl;
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 无法获取entry块" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 创建IRBuilder..." << std::endl;
    IRBuilder builder(entryBlock);

    // 1. 修复：生成从payload加载输入参数的IR指令（使用i8*）
    std::cout << "[LoopBodyExtract] 生成从payload加载输入参数的IR指令..." << std::endl;
    std::map<Value*, Value*> valueMap;

    for (size_t i = 0; i < inputs.size(); ++i) {
        std::cout << "[LoopBodyExtract] 生成加载指令 " << i << ": " << (inputs[i] ? "有效" : "无效") << std::endl;
        if (!inputs[i]) {
            std::cout << "[LoopBodyExtract] 跳过无效输入参数 " << i << std::endl;
            continue;
        }

        // 创建常量索引
        Value* elementIndex = ConstantValue::get(static_cast<int>(i));

        // 修复：创建 i8** 类型的 GEP 指令
        std::vector<Value*> indices = {elementIndex};
        Type* i8PtrType = Type::getPointerType(Type::getI8Type());
        Type* i8PtrPtrType = Type::getPointerType(i8PtrType);  // i8** - 指向i8*的指针

        // 创建维度信息（payload是一维数组）
        std::vector<size_t> dimensions = {inputs.size() + outputs.size()};
        std::vector<size_t> offsets = {0};

        std::cout << "[LoopBodyExtract] 生成GEP指令..." << std::endl;
        // GEP返回指向数组元素的指针，即i8**
        Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, dimensions, offsets, "payload_gep_" + std::to_string(i));
        std::cout << "[LoopBodyExtract] GEP指令生成成功: " << (gep ? "是" : "否") << std::endl;

        // 生成从payload加载i8*指针的指令
        std::cout << "[LoopBodyExtract] 生成load指令..." << std::endl;
        Value* i8Ptr = builder.createLoadInst(gep, {}, "payload_load_" + std::to_string(i));
        std::cout << "[LoopBodyExtract] i8*指针load指令生成成功: " << (i8Ptr ? "是" : "否") << std::endl;

        // 根据原始类型生成相应的转换和加载指令
        Type* originalType = inputs[i]->getType();
        std::cout << "[LoopBodyExtract] 原始类型种类: " << originalType->getKind() << std::endl;

        if (originalType->getKind() == Type::kPointer) {
            // 修复：如果原始值是指针类型，bitcast i8* -> 原始指针类型
            std::cout << "[LoopBodyExtract] bitcast i8* 到原始指针类型..." << std::endl;
            // 直接使用加载的指针，假设类型兼容
            valueMap[inputs[i]] = i8Ptr;
        } else {
            // 修复：如果原始值是值类型，bitcast i8* -> T* 然后 load T
            std::cout << "[LoopBodyExtract] bitcast i8* 到 T* 然后 load..." << std::endl;
            Type* originalPtrType = Type::getPointerType(originalType);
            // 直接从i8Ptr加载值
            Value* actualValue = builder.createLoadInst(i8Ptr, {}, "actual_value_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] 实际值load指令生成成功: " << (actualValue ? "是" : "否") << std::endl;
            valueMap[inputs[i]] = actualValue;
        }

        std::cout << "[LoopBodyExtract] 输入参数 " << i << " 加载指令生成完成" << std::endl;
    }
    std::cout << "[LoopBodyExtract] 所有输入参数加载指令生成完成" << std::endl;

    // 2. 获取循环参数（loop_start, loop_end）
    auto args = entryBlock->getArguments();
    Value* loopStart = nullptr;
    Value* loopEnd = nullptr;

    // 正确访问参数
    auto argIt = args.begin();
    if (argIt != args.end()) {
        loopStart = argIt->get();
        ++argIt;
        if (argIt != args.end()) {
            loopEnd = argIt->get();
        }
    }

    std::cout << "[LoopBodyExtract] 循环参数准备完成，loopStart: " << (loopStart ? "有效" : "null")
              << ", loopEnd: " << (loopEnd ? "有效" : "null") << std::endl;

    // 3. 在移动循环体前缓存输出值的类型，避免访问已释放的指令
    std::vector<Type*> outputTypes;
    for (Value* output : outputs) {
        outputTypes.push_back(output->getType());
    }

    // 4. 使用改进的基本块移动功能复制循环体
    std::vector<Value*> preInputs = analyzeRequiredParameters(parallelInfo);
    std::vector<Value*> preOutputs = analyzeOutputValues(parallelInfo);

    std::cout << "[LoopBodyExtract] 移动前分析完成，输入参数: " << preInputs.size()
              << "，输出参数: " << preOutputs.size() << std::endl;

    // 准备要移动的基本块列表
    std::vector<BasicBlock*> blocksToMove;
    Function* sourceFunc = parallelInfo.loop.header->getParent();

    for (BasicBlock* block : parallelInfo.loop.blocks) {
        // 移动所有循环块，包括循环头
        blocksToMove.push_back(block);
        std::cout << "[LoopBodyExtract] 准备移动循环块: " << block->getName() << std::endl;
    }

    std::cout << "[LoopBodyExtract] 出口块将保留在原函数中，不进行复制" << std::endl;

    // 如果有基本块需要移动，使用基本块移动功能
    if (!blocksToMove.empty() && sourceFunc != targetFunc) {
        std::cout << "[LoopBodyExtract] 使用基本块移动功能..." << std::endl;

        BasicBlockMoveRequest moveRequest;
        moveRequest.sourceFunc = sourceFunc;
        moveRequest.targetFunc = targetFunc;
        moveRequest.blocksToMove = blocksToMove;
        moveRequest.insertAfter = nullptr; // 插入到目标函数末尾
        moveRequest.preserveOrder = true;

        BasicBlockMoveResult moveResult = moveBasicBlocks(moveRequest);

        if (moveResult.success) {
            std::cout << "[LoopBodyExtract] 基本块移动成功，移动了 "
                      << moveResult.blockMap.size() << " 个基本块" << std::endl;

            // 合并值映射
            for (const auto& pair : moveResult.valueMap) {
                valueMap[pair.first] = pair.second;
            }

            // 修复1：修复entry块，添加跳转到循环头（使用blockMap而不是valueMap）
            fixEntryBlockJump(targetFunc, parallelInfo, moveResult.blockMap);

            // 修复2：修复循环头的出口跳转（使用blockMap而不是valueMap）
            fixLoopExitJumps(targetFunc, parallelInfo, moveResult.blockMap);

            // 4. 更新输出参数：将原输出参数映射到新函数中的指令
            std::vector<Value*> newOutputs;
            for (Value* oldOutput : outputs) {
                auto it = valueMap.find(oldOutput);
                if (it != valueMap.end()) {
                    newOutputs.push_back(it->second);
                } else {
                    // 如果没有找到映射，可能这个输出值没有被移动（比如是常量或全局变量），则使用原值
                    newOutputs.push_back(oldOutput);
                }
            }
            
            // 5. 生成将输出值存储到payload的IR指令（在返回块之前）
            std::cout << "[LoopBodyExtract] 生成输出值存储到payload的IR指令..." << std::endl;
            for (size_t i = 0; i < newOutputs.size(); ++i) {
                std::cout << "[LoopBodyExtract] 生成输出存储指令 " << i << ": " << (newOutputs[i] ? "有效" : "无效") << std::endl;
                if (!newOutputs[i]) {
                    std::cout << "[LoopBodyExtract] 跳过无效输出值 " << i << std::endl;
                    continue;
                }

                size_t outputOffset = inputs.size() + i;
                Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));

                // 修复：创建 i8** 类型的 GEP 指令
                std::vector<Value*> indices = {elementIndex};
                Type* i8PtrType = Type::getPointerType(Type::getI8Type());
                Type* i8PtrPtrType = Type::getPointerType(i8PtrType);

                // 创建维度信息（payload是一维数组）
                std::vector<size_t> dimensions = {inputs.size() + outputs.size()};
                std::vector<size_t> offsets = {0};

                std::cout << "[LoopBodyExtract] 生成输出GEP指令..." << std::endl;
                Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, dimensions, offsets, "payload_output_gep_" + std::to_string(i));

                // 使用更新后的输出值（新函数中的指令）
                Value* outputValue = newOutputs[i];
                if (outputValue) {
                    std::cout << "[LoopBodyExtract] 生成输出存储指令..." << std::endl;
                    
                    // 使用缓存的类型而非访问已被释放的对象
                    Type* outputType = outputTypes[i];
                    if (outputType->getKind() == Type::kPointer) {
                        // 修复：指针类型，bitcast 到 i8* 后存储
                        // 直接存储指针值
                        builder.createStoreInst(outputValue, gep);
                    } else {
                        // 修复：值类型，alloca -> store -> bitcast T* -> i8* 后存储
                        Type *pointerType = Type::getPointerType(outputType);
                        Value* allocaInst = builder.createAllocaInst(pointerType, {}, "output_alloca_" + std::to_string(i));
                        builder.createStoreInst(outputValue, allocaInst);
                        // 直接存储alloca的地址
                        builder.createStoreInst(allocaInst, gep);
                    }
                    
                    std::cout << "[LoopBodyExtract] 输出值 " << i << " 存储指令生成完成" << std::endl;
                } else {
                    std::cout << "[LoopBodyExtract] 警告: 找不到输出值 " << i << " 在valueMap中" << std::endl;
                }
            }
            std::cout << "[LoopBodyExtract] 所有输出值存储指令生成完成" << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] 循环体复制完成" << std::endl;
}

// 修复1：使用blockMap而不是valueMap
void LoopBodyExtractPass::fixEntryBlockJump(Function* targetFunc,
                                           const ParallelizationInfo& parallelInfo,
                                           const std::map<BasicBlock*, BasicBlock*>& blockMap) {
    BasicBlock* entryBlock = targetFunc->getEntryBlock();
    if (!entryBlock) {
        std::cout << "[LoopBodyExtract] 错误: 找不到entry块" << std::endl;
        return;
    }

    // 修复：使用blockMap查找移动后的循环头
    BasicBlock* movedLoopHeader = nullptr;
    BasicBlock* originalHeader = parallelInfo.loop.header;

    auto it = blockMap.find(originalHeader);
    if (it != blockMap.end()) {
        movedLoopHeader = it->second;
        std::cout << "[LoopBodyExtract] 通过blockMap找到移动后的循环头: " << (movedLoopHeader ? movedLoopHeader->getName() : "null") << std::endl;
    }

    if (!movedLoopHeader) {
        std::cout << "[LoopBodyExtract] 错误: 在blockMap中找不到移动后的循环头" << std::endl;
        return;
    }

    // 修复2：不要清空entry块，只替换终止指令
    auto* terminator = entryBlock->getTerminator();
    IRBuilder builder(entryBlock);

    // 获取函数参数
    auto args = entryBlock->getArguments();
    Value* inductStart = nullptr;
    Value* inductEnd = nullptr;

    auto argIt = args.begin();
    if (argIt != args.end()) {
        inductStart = argIt->get();
        ++argIt;
        if (argIt != args.end()) {
            inductEnd = argIt->get();
        }
    }

    // 为循环头的PHI节点准备参数
    std::vector<Value*> jumpArgs;
    if (inductStart) {
        jumpArgs.push_back(inductStart);  // 传递起始值作为归纳变量的初值
    }
    
    // 修复：更智能的PHI参数处理 - 遍历移动后循环头的PHI节点
    if (movedLoopHeader) {
        for (const auto& inst : movedLoopHeader->getInstructions()) {
            if (auto* phi = dynamic_cast<PhiInst*>(inst.get())) {
                // 查找来自entry的incoming value
                for (int i = 0; i < phi->getNumIncomings(); ++i) {
                    BasicBlock* incomingBlock = phi->getIncomingBlock(i);
                    // 如果incoming来自entry或者来自原始的preheader
                    if (incomingBlock == entryBlock || 
                        std::find(parallelInfo.loop.blocks.begin(), parallelInfo.loop.blocks.end(), incomingBlock) == parallelInfo.loop.blocks.end()) {
                        Value* incomingValue = phi->getIncomingValue(i);
                        if (incomingValue && std::find(jumpArgs.begin(), jumpArgs.end(), incomingValue) == jumpArgs.end()) {
                            jumpArgs.push_back(incomingValue);
                        }
                    }
                }
            }
        }
    }

    // 创建跳转指令
    Value* newBrInst = builder.createUncondBrInst(movedLoopHeader, jumpArgs);

    // 如果有旧的终止指令，安全删除它
    if (terminator) {
        entryBlock->removeInstructionSafe(terminator);
    }

    std::cout << "[LoopBodyExtract] 修复entry块跳转: " << entryBlock->getName()
              << " -> " << movedLoopHeader->getName() << " (传递 " << jumpArgs.size() << " 个参数)" << std::endl;
}

// 修复3：使用blockMap并正确处理循环出口
void LoopBodyExtractPass::fixLoopExitJumps(Function* targetFunc,
                                          const ParallelizationInfo& parallelInfo,
                                          const std::map<BasicBlock*, BasicBlock*>& blockMap) {
    std::cout << "[LoopBodyExtract] 修复循环出口跳转..." << std::endl;

    // 创建一个统一的返回块，用于替换所有跳转到出口块的分支
    BasicBlock* returnBlock = targetFunc->addBasicBlock("loop_exit_return");
    IRBuilder returnBuilder(returnBlock);
    returnBuilder.createReturnInst();

    // 修复：构建移动后块的集合，用于O(1)查找
    std::unordered_set<BasicBlock*> movedSet;
    for (const auto& [orig, moved] : blockMap) {
        movedSet.insert(moved);
    }

    // 修复：只遍历blockMap中的移动后的基本块
    for (const auto& [originalBlock, movedBlock] : blockMap) {
        if (!originalBlock || !movedBlock) {
            std::cout << "[LoopBodyExtract] 警告: 发现空指针，跳过" << std::endl;
            continue;
        }

        std::cout << "[LoopBodyExtract] 检查基本块: " << movedBlock->getName() << std::endl;

        // 检查这个块的终止指令
        auto* terminator = movedBlock->getTerminator();
        if (!terminator) {
            std::cout << "[LoopBodyExtract] 警告: 基本块 " << movedBlock->getName()
                      << " 没有终止指令" << std::endl;
            continue;
        }

        if (auto* condBr = dynamic_cast<CondBrInst*>(terminator)) {
            BasicBlock* thenBlock = condBr->getThenBlock();
            BasicBlock* elseBlock = condBr->getElseBlock();

            // 修复：检查分支目标是否在移动的块集合中
            if (!movedSet.count(thenBlock)) {
                condBr->setOperand(1, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的then分支目标改为返回块" << std::endl;
            }
            if (!movedSet.count(elseBlock)) {
                condBr->setOperand(2, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的else分支目标改为返回块" << std::endl;
            }
        } else if (auto* uncondBr = dynamic_cast<UncondBrInst*>(terminator)) {
            BasicBlock* targetBlock = uncondBr->getBlock();

            // 修复：检查跳转目标是否在移动的块集合中
            if (!movedSet.count(targetBlock)) {
                uncondBr->setOperand(0, returnBlock);
                std::cout << "[LoopBodyExtract] 将 " << movedBlock->getName()
                          << " 的无条件分支目标改为返回块" << std::endl;
            }
        }
    }

    std::cout << "[LoopBodyExtract] 循环出口跳转修复完成" << std::endl;
}

void LoopBodyExtractPass::replaceLoopWithCall(const ParallelizationInfo& parallelInfo,
                                             Function* extractedFunc,
                                             const std::vector<Value*>& inputs,
                                             const std::vector<Value*>& outputs,
                                             BasicBlock* preheader, BasicBlock* exitBlock) {
    std::cout << "[LoopBodyExtract] 开始替换循环为函数调用" << std::endl;
    std::cout << "[LoopBodyExtract] 循环头: " << (parallelInfo.loop.header ? parallelInfo.loop.header->getName() : "null") << std::endl;
    std::cout << "[LoopBodyExtract] 提取的函数: " << (extractedFunc ? extractedFunc->getName() : "null") << std::endl;

    if (!parallelInfo.loop.header || !extractedFunc) {
        std::cout << "[LoopBodyExtract] 错误: 循环头或提取函数为空，退出" << std::endl;
        return;
    }

    // 获取对应的 payload
    std::cout << "[LoopBodyExtract] 查找函数对应的payload..." << std::endl;
    std::cout << "[LoopBodyExtract] functionToPayload映射大小: " << functionToPayload.size() << std::endl;

    auto payloadIt = functionToPayload.find(extractedFunc);
    if (payloadIt == functionToPayload.end()) {
        std::cout << "[LoopBodyExtract] 错误: 找不到函数对应的payload" << std::endl;
        return;
    }
    GlobalValue* payload = payloadIt->second;
    std::cout << "[LoopBodyExtract] 找到payload: " << (payload ? "有效" : "无效") << std::endl;

    // 使用传入的preheader
    std::cout << "[LoopBodyExtract] 使用传入的preheader: " << (preheader ? preheader->getName() : "null") << std::endl;

    if (!preheader) {
        std::cout << "[LoopBodyExtract] 错误: preheader为空" << std::endl;
        return;
    }
    std::cout << "[LoopBodyExtract] 在preheader中插入调用代码..." << std::endl;

    // 在preheader的末尾插入代码（在终止指令之前）
    IRBuilder builder(preheader);
    // 设置插入点在preheader的末尾（终止指令之前）
    auto& instructions = preheader->getInstructions();
    if (!instructions.empty()) {
        auto lastInst = std::prev(instructions.end());
        builder.setPosition(lastInst);  // 使用setPosition设置在最后一条指令之前
    }
    std::cout << "[LoopBodyExtract] IRBuilder设置完成" << std::endl;

    // 1. 使用传入的输入和输出参数（避免重复计算）
    std::cout << "[LoopBodyExtract] 使用传入的输入和输出参数" << std::endl;
    std::cout << "[LoopBodyExtract] 输入参数数量: " << inputs.size() << std::endl;
    std::cout << "[LoopBodyExtract] 输出参数数量: " << outputs.size() << std::endl;

    // 2. 修复：生成存储输入参数到payload的IR指令（使用i8*）
    std::cout << "[LoopBodyExtract] 生成存储输入参数到payload的IR指令..." << std::endl;
    for (size_t i = 0; i < inputs.size(); ++i) {
        std::cout << "[LoopBodyExtract] 生成存储指令 " << i << "/" << inputs.size() << std::endl;
        std::cout << "[LoopBodyExtract] 输入参数有效性: " << (inputs[i] ? "有效" : "无效") << std::endl;

        if (!inputs[i]) {
            std::cout << "[LoopBodyExtract] 跳过无效输入参数 " << i << std::endl;
            continue;
        }

        // 对于一维数组，只需要一个索引
        Value* elementIndex = ConstantValue::get(static_cast<int>(i));
        std::cout << "[LoopBodyExtract] 创建索引: [" << elementIndex << "]" << std::endl;

        // 修复：创建 i8** 类型的 GEP 指令
        std::vector<Value*> indices = {elementIndex};
        Type* i8PtrType = Type::getPointerType(Type::getI8Type());
        Type* i8PtrPtrType = Type::getPointerType(i8PtrType);  // i8** - 指向i8*的指针

        // 创建维度信息（payload是一维数组）
        std::vector<size_t> dimensions = {inputs.size() + outputs.size()};
        std::vector<size_t> offsets = {0};

        std::cout << "[LoopBodyExtract] 生成GEP指令..." << std::endl;
        // GEP返回指向数组元素的指针，即i8**
        Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, dimensions, offsets, "payload_input_gep_" + std::to_string(i));
        std::cout << "[LoopBodyExtract] GEP指令生成成功: " << (gep ? "是" : "否") << std::endl;

        // 生成存储参数值的指令
        Value* inputValue = inputs[i];
        Type* inputType = inputValue->getType();
        std::cout << "[LoopBodyExtract] 输入值类型: " << inputType->getKind() << std::endl;

        if (inputType->getKind() == Type::kPointer) {
            // 修复：如果是指针类型，bitcast 到 i8* 后存储
            std::cout << "[LoopBodyExtract] 生成指针存储指令..." << std::endl;
            // 直接存储指针，假设类型兼容
            builder.createStoreInst(inputValue, gep);
            std::cout << "[LoopBodyExtract] 指针存储指令生成完成" << std::endl;
        } else {
            // 修复：如果是值类型，alloca -> store -> bitcast T* -> i8* 后存储
            std::cout << "[LoopBodyExtract] 生成值类型存储指令..." << std::endl;
            Type *pointerType = Type::getPointerType(inputType);
            Value* allocaInst = builder.createAllocaInst(pointerType, {}, "input_alloca_" + std::to_string(i));
            std::cout << "[LoopBodyExtract] alloca指令生成完成: " << (allocaInst ? "是" : "否") << std::endl;

            builder.createStoreInst(inputValue, allocaInst);
            // 直接存储alloca的地址
            builder.createStoreInst(allocaInst, gep);
            std::cout << "[LoopBodyExtract] 值类型存储指令生成完成" << std::endl;
        }

        std::cout << "[LoopBodyExtract] 输入参数 " << i << " 存储指令生成完成" << std::endl;
    }
    std::cout << "[LoopBodyExtract] 所有输入参数存储指令生成完成" << std::endl;

    // 3. 准备循环边界参数
    std::cout << "[LoopBodyExtract] 准备循环边界参数..." << std::endl;
    std::cout << "[LoopBodyExtract] 归纳变量数量: " << parallelInfo.detailedInductionVars.size() << std::endl;

    if (parallelInfo.detailedInductionVars.empty()) {
        std::cout << "[LoopBodyExtract] 错误: 没有归纳变量信息" << std::endl;
        return;
    }

    auto incudtionInfo = parallelInfo.detailedInductionVars[0];
    Value* loopStart = incudtionInfo.initValue;
    Value* loopEnd = incudtionInfo.boundValue;
    std::cout << "[LoopBodyExtract] 循环起始值: " << (loopStart ? "有效" : "无效") << std::endl;
    std::cout << "[LoopBodyExtract] 循环结束值: " << (loopEnd ? "有效" : "无效") << std::endl;

    // 4. 创建函数调用
    std::cout << "[LoopBodyExtract] 创建函数调用..." << std::endl;
    std::vector<Value*> callArgs = {loopStart, loopEnd};
    std::cout << "[LoopBodyExtract] 调用参数数量: " << callArgs.size() << std::endl;

    CallInst* callInst = builder.createCallInst(extractedFunc, callArgs);
    std::cout << "[LoopBodyExtract] 函数调用创建成功: " << (callInst ? "是" : "否") << std::endl;
    (void)callInst; // 避免未使用变量警告

    // 5. 修复：从 payload 读取输出值（使用i8*和正确的bitcast）
    // 使用保存的类型信息而不是直接访问已删除的指令
    auto outputTypesIt = extractedFunctionOutputTypes.find(extractedFunc);
    if (outputTypesIt == extractedFunctionOutputTypes.end()) {
        std::cout << "[LoopBodyExtract] 警告: 找不到输出类型信息" << std::endl;
        return;
    }
    const std::vector<Type*>& outputTypes = outputTypesIt->second;
    
    // 准备旧输出到新值的替换映射
    std::vector<std::pair<Value*, Value*>> outputReplacements;
    for (size_t i = 0; i < outputTypes.size(); ++i) {
        size_t outputOffset = inputs.size() + i;
        Value* elementIndex = ConstantValue::get(static_cast<int>(outputOffset));

        // 修复：创建 i8** 类型的 GEP 指令
        std::vector<Value*> indices = {elementIndex};
        Type* i8PtrType = Type::getPointerType(Type::getI8Type());
        Type* i8PtrPtrType = Type::getPointerType(i8PtrType);

        // 创建维度信息（payload是一维数组）
        std::vector<size_t> dimensions = {inputs.size() + outputs.size()};
        std::vector<size_t> offsets = {0};

        // GEP返回指向数组元素的指针，即i8**
        Value* gep = builder.createGetElementPtrInst(i8PtrPtrType, payload, indices, dimensions, offsets, "payload_output_load_gep_" + std::to_string(i));

        // 从 payload 加载i8*指针
        Value* loadedI8Ptr = builder.createLoadInst(gep, {}, "output_load_" + std::to_string(i));

        // 修复：根据输出值类型进行正确的转换
        Type* outputType = outputTypes[i];
        Value* finalValue;
        if (outputType->getKind() == Type::kPointer) {
            // 指针类型：直接使用加载的指针
            finalValue = loadedI8Ptr;
        } else {
            // 值类型：从指针加载值
            finalValue = builder.createLoadInst(loadedI8Ptr, {}, "final_value_" + std::to_string(i));
        }

        // 记录替换映射：用新值替换原循环输出在循环外的使用
        if (i < outputs.size() && outputs[i]) {
            outputReplacements.emplace_back(outputs[i], finalValue);
        }

        std::cout << "[LoopBodyExtract] 从 payload[" << outputOffset << "] 读取输出值" << std::endl;
    }

    // 先执行外部使用替换，再修改preheader跳转，最后安全删除原循环体
    for (auto& pair : outputReplacements) {
        Value* oldOutput = pair.first;
        Value* newValue  = pair.second;
        if (!oldOutput || !newValue) continue;
        // 仅替换循环外部的使用，避免破坏循环内部的SSA结构
        const auto& usesList = oldOutput->getUses();
        std::vector<Use*> usesCopy(usesList.begin(), usesList.end());
        for (Use* use : usesCopy) {
            if (!use) continue;
            User* user = use->getUser();
            auto* userInst = dynamic_cast<Instruction*>(user);
            if (!userInst) continue;
            BasicBlock* userBlock = userInst->getParent();
            const auto& blocks = parallelInfo.loop.getBlocks();
            if (!blocks.count(userBlock)) {
                userInst->setOperand(use->getIndex(), newValue);
            }
        }
    }

    // 修改preheader的跳转：从跳转到循环头改为跳转到循环出口
    fixPreheaderJump(parallelInfo, preheader);

    // 在完成替换与CFG修复后，删除原函数中的循环体基本块
    if (!parallelInfo.loop.blocks.empty()) {
        Function* sourceFunc = preheader ? preheader->getParent() : (parallelInfo.loop.header ? parallelInfo.loop.header->getParent() : nullptr);
        if (sourceFunc) {
            std::vector<BasicBlock*> blocksVec;
            blocksVec.reserve(parallelInfo.loop.blocks.size());
            for (BasicBlock* b : parallelInfo.loop.blocks) blocksVec.push_back(b);
            removeMovedBlocksFromSource(blocksVec, sourceFunc);
        }
    }

    std::cout << "[LoopBodyExtract] 循环替换为函数调用完成" << std::endl;
}

void LoopBodyExtractPass::fixPreheaderJump(const ParallelizationInfo& parallelInfo, BasicBlock* preheader) {
    std::cout << "[LoopBodyExtract] 修复preheader跳转..." << std::endl;

    if (!preheader) {
        std::cout << "[LoopBodyExtract] 错误: preheader为空" << std::endl;
        return;
    }

    // 找到循环的出口块
    BasicBlock* exitBlock = nullptr;

    // 查找循环的出口块（循环外部的后继块）
    for (BasicBlock* loopBlock : parallelInfo.loop.blocks) {
        for (BasicBlock* successor : loopBlock->getSuccessors()) {
            // 检查后继是否在循环外部
            bool isExternal = true;
            for (BasicBlock* innerBlock : parallelInfo.loop.blocks) {
                if (successor == innerBlock) {
                    isExternal = false;
                    break;
                }
            }
            if (isExternal) {
                exitBlock = successor;
                break;
            }
        }
        if (exitBlock) break;
    }

    if (!exitBlock) {
        std::cout << "[LoopBodyExtract] 警告: 找不到循环出口块" << std::endl;
        return;
    }

    std::cout << "[LoopBodyExtract] 找到循环出口块: " << exitBlock->getName() << std::endl;

    // 修改preheader的终止指令，使用setOperand方法
    auto& instructions = preheader->getInstructions();
    if (!instructions.empty()) {
        auto lastInst = std::prev(instructions.end());
        Instruction* terminator = lastInst->get();

        std::cout << "[LoopBodyExtract] 修改终止指令的跳转目标" << std::endl;

        bool termUpdated = false;
        if (auto* br = dynamic_cast<UncondBrInst*>(terminator)) {
            if (br->getBlock() == parallelInfo.loop.header) {
                br->setOperand(0, exitBlock);
                termUpdated = true;
                std::cout << "[LoopBodyExtract] 无条件分支目标已修改为: " << exitBlock->getName() << std::endl;
            }
        } else if (auto* condbr = dynamic_cast<CondBrInst*>(terminator)) {
            if (condbr->getThenBlock() == parallelInfo.loop.header) {
                condbr->setOperand(1, exitBlock);
                termUpdated = true;
                std::cout << "[LoopBodyExtract] 条件分支then目标已修改为: " << exitBlock->getName() << std::endl;
            }
            if (condbr->getElseBlock() == parallelInfo.loop.header) {
                condbr->setOperand(2, exitBlock);
                termUpdated = true;
                std::cout << "[LoopBodyExtract] 条件分支else目标已修改为: " << exitBlock->getName() << std::endl;
            }
        }

        if (!termUpdated) {
            std::cout << "[LoopBodyExtract] 警告: 未找到指向循环头的分支" << std::endl;
        }
    }

    std::cout << "[LoopBodyExtract] preheader跳转修复完成" << std::endl;
}

std::string LoopBodyExtractPass::generateExtractedFunctionName() {
    static int counter = 0;
    return "extracted_loop_" + std::to_string(counter++);
}

} // namespace IRpass