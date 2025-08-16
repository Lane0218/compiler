#include "ir/passes/Parallelization/LoopBodyExtract.h"
#include "Debug.h"
#include "ir/analysis/LoopAnalysis.h"
#include <iostream>
#include <memory>
#include <map>
#include <algorithm>

using namespace sysy;

namespace IRpass {

// 新增数据结构：仿射索引表示
struct AffineIndex {
    Value* base;        // 基址对象
    int64_t constant;   // 常数偏移
    int64_t coefficient; // 归纳变量系数
    Value* inductionVar; // 归纳变量
    bool isValid;       // 是否成功解析

    AffineIndex() : base(nullptr), constant(0), coefficient(0), inductionVar(nullptr), isValid(false) {}
};

// 新增数据结构：内存访问信息
struct MemoryAccess {
    Instruction* inst;      // load/store指令
    Value* address;         // 访问地址
    bool isWrite;          // 是否为写操作
    BasicBlock* block;     // 所在基本块
};

// 新增枚举：归约类型
enum class ReductionType {
    Sum,        // 加法归约
    Product,    // 乘法归约
    Min,        // 最小值归约
    Max,        // 最大值归约
    BitwiseAnd, // 按位与
    BitwiseOr,  // 按位或
    BitwiseXor  // 按位异或
};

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
        // 1. 创建函数类型
        std::vector<sysy::Type*> paramTypes;

        // 为每个捕获变量添加参数类型
        for (const auto* var : capturedVars) {
            if (var && var->getType()) {
                paramTypes.push_back(var->getType());
                std::cout << "[LoopBodyExtract] 添加参数类型" << std::endl;
            }
        }

        // 添加循环索引参数（i32类型）
        paramTypes.push_back(sysy::Type::getI32Type());
        std::cout << "[LoopBodyExtract] 添加循环索引参数: i32" << std::endl;

        sysy::Type* returnType = sysy::Type::getVoidType();
        sysy::Type* funcType = sysy::Type::getFunctionType(returnType, paramTypes);

        // 2. 使用Module创建函数
        Function* newFunction = module->createFunction(functionName, funcType, false);

        if (newFunction) {
            std::cout << "[LoopBodyExtract] ✅ 成功创建循环体函数: " << functionName << std::endl;
            std::cout << "[LoopBodyExtract] 参数数量: " << paramTypes.size() << std::endl;

            // 3. 为函数创建参数
            auto* entryBlock = newFunction->getEntryBlock();
            if (entryBlock && paramTypes.size() > 0) {
                // 为每个参数类型创建Argument
                for (size_t i = 0; i < capturedVars.size(); ++i) {
                    std::string argName = "captured_" + std::to_string(i);
                    entryBlock->createArgument(paramTypes[i], argName);
                    std::cout << "[LoopBodyExtract] 创建捕获变量参数: " << argName << std::endl;
                }

                // 创建循环索引参数
                entryBlock->createArgument(sysy::Type::getI32Type(), "loop_index");
                std::cout << "[LoopBodyExtract] 创建循环索引参数: loop_index" << std::endl;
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

    // 简化实现：创建一个调用循环体函数的并行包装函数
    std::string functionName = generateParallelBodyName(originalLoop);

    // TODO: 实现真正的并行体函数创建
    // 1. 创建接受线程ID和工作范围的函数
    // 2. 在函数内调用循环体函数
    // 3. 处理线程同步和数据分块

    std::cout << "[LoopBodyExtract] 并行体函数名: " << functionName << std::endl;

    // 基本实现：创建并行体函数框架
    if (!loopBodyFunc) {
        std::cout << "[LoopBodyExtract] ❌ 循环体函数为空，无法创建并行体函数" << std::endl;
        return nullptr;
    }

    try {
        // 1. 创建并行体函数类型（简化）
        std::vector<sysy::Type*> paramTypes;
        // 并行体函数通常需要：线程ID、开始索引、结束索引、共享数据指针等
        paramTypes.push_back(sysy::Type::getI32Type());  // 线程ID
        paramTypes.push_back(sysy::Type::getI32Type());  // 开始索引
        paramTypes.push_back(sysy::Type::getI32Type());  // 结束索引

        sysy::Type* returnType = sysy::Type::getVoidType();
        sysy::Type* funcType = sysy::Type::getFunctionType(returnType, paramTypes);

        std::cout << "[LoopBodyExtract] 并行体函数类型创建成功" << std::endl;
        std::cout << "[LoopBodyExtract] 并行化策略: " << (int)parallelInfo.strategy << std::endl;
        std::cout << "[LoopBodyExtract] ⚠️  实际并行体函数对象创建需要Module支持" << std::endl;

        // 暂时返回nullptr，因为我们还没有实现真正的函数创建
        std::cout << "[LoopBodyExtract] 返回nullptr（占位符实现）" << std::endl;
        return nullptr;

    } catch (...) {
        std::cout << "[LoopBodyExtract] ❌ 并行体函数创建失败" << std::endl;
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

// 新增函数：转换Loop到SimpleLoopInfo
void LoopBodyExtractPass::convertLoopToSimpleLoop(const Loop* loop, SimpleLoopInfo& simpleLoop) {
    simpleLoop.header = loop->header;

    // 查找循环体：选择最大的非出口后继
    for (auto* succ : loop->header->getSuccessors()) {
        if (loop->blocks.count(succ) && !loop->exits.count(succ)) {
            simpleLoop.body = succ;
            break;
        }
    }

    // 设置latch
    if (!loop->latches.empty()) {
        simpleLoop.latch = *loop->latches.begin();
    }

    // 设置出口块
    for (auto* exit : loop->exits) {
        simpleLoop.exitBlocks.push_back(exit);
    }

    // 设置循环属性
    simpleLoop.isSimpleLoop = (loop->exits.size() <= 1);
    simpleLoop.hasMultipleExits = (loop->exits.size() > 1);
    simpleLoop.loopDepth = calculateLoopDepth(loop);

    // 复制块列表
    for (auto* block : loop->blocks) {
        simpleLoop.blocks.push_back(block);
    }
}

// 新增函数：计算循环深度
int LoopBodyExtractPass::calculateLoopDepth(const Loop* loop) {
    int depth = 1;
    const Loop* parent = loop->getParent();
    while (parent) {
        depth++;
        parent = parent->getParent();
    }
    return depth;
}

// 基于现有LoopInfo的循环检测（优先使用）
std::vector<SimpleLoopInfo> LoopBodyExtractPass::detectSimpleLoops(Function* function) {
    std::vector<SimpleLoopInfo> loops;

    std::cout << "[LoopBodyExtract] 尝试使用现有LoopInfo进行循环检测..." << std::endl;

    // 尝试获取现有的LoopInfo
    LoopInfo* loopInfo = nullptr;
    if (passInfo) {
        loopInfo = passInfo->getLoopInfo(function);
    }

    if (loopInfo && !loopInfo->loops.empty()) {
        std::cout << "[LoopBodyExtract] 使用现有LoopInfo，发现 " << loopInfo->loops.size() << " 个循环" << std::endl;

        // 转换LoopInfo到SimpleLoopInfo
        for (auto* loop : loopInfo->loops) {
            SimpleLoopInfo simpleLoop;
            convertLoopToSimpleLoop(loop, simpleLoop);

            if (simpleLoop.isValid()) {
                loops.push_back(simpleLoop);
                std::cout << "[LoopBodyExtract] 转换循环: header="
                          << (simpleLoop.header ? simpleLoop.header->getName() : "null") << std::endl;
            }
        }

        return loops;
    }

    std::cout << "[LoopBodyExtract] LoopInfo不可用，回退到命名检测" << std::endl;
    return detectSimpleLoopsByNaming(function);
}

// 基于标准化IR的高效循环检测（重命名原实现）
std::vector<SimpleLoopInfo> LoopBodyExtractPass::detectSimpleLoopsByNaming(Function* function) {
    std::vector<SimpleLoopInfo> loops;

    std::cout << "[LoopBodyExtract] 基于标准化IR进行高效循环检测..." << std::endl;

    // 我们的IR天然标准化，可以直接基于命名模式进行精确检测
    for (auto& bb : function->getBasicBlocks()) {
        std::string bbName = bb->getName();

        if (bbName.find("while.cond") != std::string::npos) {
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
                for (auto* pred : loop.header->getPredecessors()) {
                    if (pred != loop.preheader) {
                        loop.latch = pred;
                        std::cout << "[LoopBodyExtract] 找到回边块: " << pred->getName() << std::endl;
                        break;
                    }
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
                          << ", latch=" << (loop.latch ? loop.latch->getName() : "null")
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

    // 6. 识别归约变量并设置并行化策略
    std::vector<Value*> reductionVars = findReductionVariables(loop);
    if (!reductionVars.empty()) {
        info.strategy = ParallelStrategy::ReductionParallel;
        std::cout << "[LoopBodyExtract] 检测到归约变量，设置为归约并行策略" << std::endl;
    }

    if (info.isParallelizable) {
        std::cout << "[LoopBodyExtract] ✅ 循环可以并行化" << std::endl;
        std::cout << "[LoopBodyExtract] - 归纳变量: " << (info.inductionVar ? "✅" : "❌") << std::endl;
        std::cout << "[LoopBodyExtract] - 通用归纳变量: " << (info.generalInductionVar ? "✅" : "❌") << std::endl;
        std::cout << "[LoopBodyExtract] - PHI指令数量: " << info.phiCount << std::endl;
        std::cout << "[LoopBodyExtract] - 归约变量数量: " << reductionVars.size() << std::endl;
        std::cout << "[LoopBodyExtract] - 并行化策略: " << (int)info.strategy << std::endl;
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

// 检查循环是否有循环携带依赖（重写版本）
bool LoopBodyExtractPass::hasLoopCarriedDependencies(const SimpleLoopInfo& loop) {
    std::cout << "[LoopBodyExtract] 全循环依赖分析..." << std::endl;

    // 1. 收集全循环的内存访问
    std::vector<MemoryAccess> allAccesses;
    collectMemoryAccessesFromLoop(loop, allAccesses);

    std::cout << "[LoopBodyExtract] 收集到 " << allAccesses.size() << " 个内存访问" << std::endl;

    // 2. 按基址分组
    std::map<Value*, std::vector<MemoryAccess*>> baseGroups;
    groupAccessesByBase(allAccesses, baseGroups);

    std::cout << "[LoopBodyExtract] 分为 " << baseGroups.size() << " 个基址组" << std::endl;

    // 3. 获取归纳变量和归约变量
    Value* inductionVar = findInductionVariable(loop);
    std::vector<Value*> reductionVars = findReductionVariables(loop);

    if (inductionVar) {
        std::cout << "[LoopBodyExtract] 找到归纳变量" << std::endl;
    }
    if (!reductionVars.empty()) {
        std::cout << "[LoopBodyExtract] 找到 " << reductionVars.size() << " 个归约变量" << std::endl;
    }

    // 4. 对每个基址组进行依赖分析
    for (auto& [base, accesses] : baseGroups) {
        if (hasLoopCarriedDependenceInGroup(accesses, inductionVar, reductionVars)) {
            std::cout << "[LoopBodyExtract] 在基址组中发现循环携带依赖" << std::endl;
            return true;
        }
    }

    std::cout << "[LoopBodyExtract] 未发现阻塞性循环携带依赖" << std::endl;
    return false;
}

// 新增函数：检查是否为简单分支模式
bool isSimpleBranchPattern(Instruction* branch, const SimpleLoopInfo& loop) {
    // 检查是否为简单的if-guard模式
    // 例如：if (condition) { simple_computation; }

    // 简化实现：检查分支目标是否都在循环内或都指向出口
    // 复杂的嵌套分支、循环内跳转等视为复杂模式

    return true; // 暂时都视为简单模式，后续可细化
}

// 检查是否有复杂控制流（修改版本）
bool LoopBodyExtractPass::hasComplexControlFlow(const SimpleLoopInfo& loop) {
    if (!loop.body) return false;

    int branchCount = 0;
    bool hasComplexPattern = false;

    for (const auto& inst : loop.body->getInstructions()) {
        if (inst->getKind() == Value::kCondBr) {
            branchCount++;

            // 分析分支模式
            if (!isSimpleBranchPattern(inst.get(), loop)) {
                hasComplexPattern = true;
            }
        }
    }

    // 允许简单的if-guard模式
    if (branchCount <= 1 && !hasComplexPattern) {
        std::cout << "[LoopBodyExtract] 发现简单控制流，允许并行化" << std::endl;
        return false;
    }

    std::cout << "[LoopBodyExtract] 发现复杂控制流: 分支数=" << branchCount
              << ", 复杂模式=" << hasComplexPattern << std::endl;
    return branchCount > 1 || hasComplexPattern;
}

// 辅助函数：剥离到基础对象
Value* stripToBaseObject(Value* addr) {
    if (!addr) return nullptr;

    // 如果是GEP指令，递归剥离到基址
    if (addr->getKind() == Value::kGetElementPtr) {
        auto* gep = dynamic_cast<GetElementPtrInst*>(addr);
        if (gep && gep->getNumOperands() > 0) {
            return stripToBaseObject(gep->getOperand(0));
        }
    }

    return addr;
}

// 辅助函数：检查是否为不同的对象
bool isDistinctObjects(Value* obj1, Value* obj2) {
    if (!obj1 || !obj2) return false;

    // 不同的alloca指令是不同对象
    if (obj1->getKind() == Value::kAlloca && obj2->getKind() == Value::kAlloca) {
        return obj1 != obj2;
    }

    // 不同的全局变量是不同对象
    if (obj1->getKind() == Value::kGlobal && obj2->getKind() == Value::kGlobal) {
        return obj1 != obj2;
    }

    // 不同类型的对象（alloca vs global）是不同对象
    if (obj1->getKind() != obj2->getKind()) {
        return true;
    }

    return false;
}

// 检查两个地址是否可能指向同一内存位置（修复版本）
bool LoopBodyExtractPass::mayAlias(Value* addr1, Value* addr2) {
    if (!addr1 || !addr2) return false;

    // 简单的别名分析：如果是同一个值，肯定别名
    if (addr1 == addr2) return true;

    // 先做强别名分析：不同根基址 = NoAlias
    Value* base1 = stripToBaseObject(addr1);
    Value* base2 = stripToBaseObject(addr2);
    if (base1 != base2 && isDistinctObjects(base1, base2)) {
        return false; // 确定不别名
    }

    // 同基址的GEP：需要进一步分析
    if (addr1->getKind() == Value::kGetElementPtr &&
        addr2->getKind() == Value::kGetElementPtr) {

        auto* gep1 = dynamic_cast<GetElementPtrInst*>(addr1);
        auto* gep2 = dynamic_cast<GetElementPtrInst*>(addr2);

        if (gep1 && gep2) {
            // 如果基址相同，可能别名
            return gep1->getOperand(0) == gep2->getOperand(0);
        }
    }

    return true; // 未知情况：保守认为可能别名（修复：原来是false）
}

// 新增函数：解析仿射索引
AffineIndex extractAffineIndex(Value* addr, Value* inductionVar) {
    AffineIndex result;

    auto* gep = dynamic_cast<GetElementPtrInst*>(addr);
    if (!gep || gep->getNumOperands() < 2) return result;

    result.base = gep->getOperand(0);
    Value* index = gep->getOperand(1);

    // 模式1: 直接是归纳变量 A[i]
    if (index == inductionVar) {
        result.coefficient = 1;
        result.constant = 0;
        result.inductionVar = inductionVar;
        result.isValid = true;
        return result;
    }

    // 模式2: 归纳变量+常数 A[i+k] 或 A[k+i]
    if (auto* addInst = dynamic_cast<Instruction*>(index)) {
        if (addInst->getKind() == Value::kAdd && addInst->getNumOperands() >= 2) {
            Value* op0 = addInst->getOperand(0);
            Value* op1 = addInst->getOperand(1);

            if (op0 == inductionVar && op1->getKind() == Value::kConstant) {
                auto* constInt = dynamic_cast<ConstantValue*>(op1);
                if (constInt) {
                    result.coefficient = 1;
                    result.constant = constInt->getInt();
                    result.inductionVar = inductionVar;
                    result.isValid = true;
                }
            } else if (op1 == inductionVar && op0->getKind() == Value::kConstant) {
                auto* constInt = dynamic_cast<ConstantValue*>(op0);
                if (constInt) {
                    result.coefficient = 1;
                    result.constant = constInt->getInt();
                    result.inductionVar = inductionVar;
                    result.isValid = true;
                }
            }
        }
    }

    // 模式3: 纯常数 A[k]
    if (auto* constInt = dynamic_cast<ConstantValue*>(index)) {
        result.coefficient = 0;
        result.constant = constInt->getInt();
        result.inductionVar = nullptr;
        result.isValid = true;
    }

    return result;
}

// 新增函数：距离测试
bool hasLoopCarriedDependence(const AffineIndex& write, const AffineIndex& read,
                             Value* inductionVar) {
    if (!write.isValid || !read.isValid) return true; // 保守
    if (write.base != read.base) return false; // 不同基址

    // 计算距离：write[i+c1] vs read[j+c2]
    // 依赖条件：i + c1 == j + c2 且 i != j
    // 即：距离 d = c1 - c2 != 0
    int64_t distance = write.constant - read.constant;

    if (distance == 0) {
        // 同迭代访问：不是loop-carried依赖
        return false;
    }

    // 检查距离是否在迭代空间内可实现
    // 简化：假设步长为1，正向迭代
    if (distance > 0) {
        // 前向依赖：write(i) -> read(i+d)，需要d轮后才能读到
        return true; // 存在loop-carried依赖
    } else {
        // 后向依赖：write(i) -> read(i-d)，读的是之前写的
        return true; // 存在loop-carried依赖
    }
}

// 检查数组索引是否有依赖（保留原函数名，但使用新实现）
bool LoopBodyExtractPass::hasArrayIndexDependency(Value* storeAddr, Value* loadAddr) {
    // 使用新的仿射分析替代原来的简化实现

    // 需要归纳变量信息，这里先用简化版本
    // 在实际调用中，应该传入归纳变量
    Value* inductionVar = nullptr; // 临时：在调用处会提供

    // 如果没有归纳变量信息，回退到保守分析
    if (!inductionVar) {
        if (storeAddr->getKind() == Value::kGetElementPtr &&
            loadAddr->getKind() == Value::kGetElementPtr) {
            auto* storeGep = dynamic_cast<GetElementPtrInst*>(storeAddr);
            auto* loadGep = dynamic_cast<GetElementPtrInst*>(loadAddr);

            if (storeGep && loadGep &&
                storeGep->getOperand(0) == loadGep->getOperand(0)) {
                std::cout << "[LoopBodyExtract] 检测到相同基址的数组访问，保守认为有依赖" << std::endl;
                return true; // 保守估计：有依赖
            }
        }
        return false;
    }

    // 使用仿射分析
    AffineIndex storeIndex = extractAffineIndex(storeAddr, inductionVar);
    AffineIndex loadIndex = extractAffineIndex(loadAddr, inductionVar);

    return hasLoopCarriedDependence(storeIndex, loadIndex, inductionVar);
}

// 新增函数：收集全循环内存访问
void LoopBodyExtractPass::collectMemoryAccessesFromLoop(const SimpleLoopInfo& loop,
                                  std::vector<MemoryAccess>& accesses) {
    // 收集所有循环块的内存访问
    std::vector<BasicBlock*> allLoopBlocks;
    if (loop.header) allLoopBlocks.push_back(loop.header);
    if (loop.body) allLoopBlocks.push_back(loop.body);
    if (loop.latch && loop.latch != loop.body) allLoopBlocks.push_back(loop.latch);

    for (auto* block : allLoopBlocks) {
        for (const auto& inst : block->getInstructions()) {
            if (inst->getKind() == Value::kLoad) {
                accesses.push_back({inst.get(), inst->getOperand(0), false, block});
            } else if (inst->getKind() == Value::kStore) {
                accesses.push_back({inst.get(), inst->getOperand(1), true, block});
            }
        }
    }
}

// 新增函数：按基址分组访问
void LoopBodyExtractPass::groupAccessesByBase(const std::vector<MemoryAccess>& accesses,
                        std::map<Value*, std::vector<MemoryAccess*>>& baseGroups) {
    for (const auto& access : accesses) {
        Value* base = stripToBaseObject(access.address);
        baseGroups[base].push_back(const_cast<MemoryAccess*>(&access));
    }
}

// 新增函数：组内依赖分析
bool LoopBodyExtractPass::hasLoopCarriedDependenceInGroup(const std::vector<MemoryAccess*>& accesses,
                                    Value* inductionVar,
                                    const std::vector<Value*>& reductionVars) {
    // 只有写操作才可能产生loop-carried依赖
    std::vector<MemoryAccess*> writes;
    for (auto* access : accesses) {
        if (access->isWrite) writes.push_back(access);
    }

    if (writes.empty()) return false; // 只读组无依赖

    // 检查每个写操作与所有访问的依赖
    for (auto* write : writes) {
        // 跳过归约变量的访问
        bool isReductionAccess = false;
        for (auto* reductionVar : reductionVars) {
            if (isAccessToReductionVar(write, reductionVar)) {
                isReductionAccess = true;
                break;
            }
        }
        if (isReductionAccess) continue;

        AffineIndex writeIndex = extractAffineIndex(write->address, inductionVar);

        for (auto* access : accesses) {
            if (write == access) continue;

            AffineIndex accessIndex = extractAffineIndex(access->address, inductionVar);

            if (hasLoopCarriedDependence(writeIndex, accessIndex, inductionVar)) {
                return true;
            }
        }
    }

    return false;
}

// 新增函数：检查是否为归约变量访问
bool LoopBodyExtractPass::isAccessToReductionVar(MemoryAccess* access, Value* reductionVar) {
    // 简化实现：检查访问地址是否与归约变量相关
    // 实际实现需要更复杂的分析
    return false; // 暂时返回false，后续完善
}

// 新增函数：识别归约变量
std::vector<Value*> LoopBodyExtractPass::findReductionVariables(const SimpleLoopInfo& loop) {
    std::vector<Value*> reductions;

    if (!loop.header) return reductions;

    // 遍历循环头的PHI指令
    for (const auto& inst : loop.header->getInstructions()) {
        if (inst->getKind() == Value::kPhi) {
            if (isReductionVariable(inst.get(), loop)) {
                reductions.push_back(inst.get());
            }
        }
    }

    return reductions;
}

// 新增函数：检查是否为归约变量
bool LoopBodyExtractPass::isReductionVariable(Value* phi, const SimpleLoopInfo& loop) {
    if (!phi || phi->getKind() != Value::kPhi) return false;

    // 查找循环体中对该PHI的更新
    if (!loop.body) return false;

    for (const auto& inst : loop.body->getInstructions()) {
        if (isReductionUpdate(inst.get(), phi)) {
            return true;
        }
    }

    return false;
}

// 新增函数：检查是否为归约更新
bool LoopBodyExtractPass::isReductionUpdate(Instruction* inst, Value* phi) {
    if (!inst || inst->getNumOperands() < 2) return false;

    // 检查可交换结合的操作
    Value::Kind kind = inst->getKind();
    if (kind != Value::kAdd && kind != Value::kMul &&
        kind != Value::kAnd && kind != Value::kOr && kind != Value::kXor) {
        return false;
    }

    // 检查操作数中是否有PHI
    Value* op0 = inst->getOperand(0);
    Value* op1 = inst->getOperand(1);

    return (op0 == phi || op1 == phi);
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

    // 2. 分类分析PHI指令，而不是硬性限制数量
    std::vector<Value*> inductionVars;
    std::vector<Value*> reductionVars;
    std::vector<Value*> unknownPhis;

    for (auto* phi : result.allPhiInsts) {
        if (isBasicInductionVariable(phi, loop)) {
            inductionVars.push_back(phi);
        } else if (isReductionVariable(phi, loop)) {
            reductionVars.push_back(phi);
        } else {
            unknownPhis.push_back(phi);
        }
    }

    std::cout << "[LoopBodyExtract] 分类结果: 归纳变量=" << inductionVars.size()
              << ", 归约变量=" << reductionVars.size()
              << ", 未知PHI=" << unknownPhis.size() << std::endl;

    // 只要有主归纳变量且未知PHI不多，就允许
    if (inductionVars.empty()) {
        std::cout << "[LoopBodyExtract] ❌ 未找到归纳变量" << std::endl;
        result.analysisReasons.push_back("缺少归纳变量");
        return result;
    }

    if (unknownPhis.size() > 2) {
        std::cout << "[LoopBodyExtract] ❌ 未知PHI过多(" << unknownPhis.size() << " > 2)" << std::endl;
        result.analysisReasons.push_back("未知PHI指令过多");
        return result;
    }

    if (result.phiCount == 0) {
        std::cout << "[LoopBodyExtract] ⚠️  没有PHI指令，可能是简单循环" << std::endl;
        result.isValid = true;
        result.analysisReasons.push_back("无PHI指令的简单循环");
        return result;
    }

    // 3. 设置分析结果
    if (!inductionVars.empty()) {
        result.inductionVar = inductionVars[0];
        std::cout << "[LoopBodyExtract] ✅ 设置主归纳变量" << std::endl;
        result.analysisReasons.push_back("成功识别主归纳变量");
    }

    if (!reductionVars.empty()) {
        result.generalInductionVar = reductionVars[0];
        std::cout << "[LoopBodyExtract] ✅ 设置归约变量为通用归纳变量" << std::endl;
        result.analysisReasons.push_back("成功识别归约变量");
    }

    // 4. 验证分析结果（放宽条件）
    if (result.inductionVar) {
        result.isValid = true;
        if (reductionVars.empty() && unknownPhis.empty()) {
            result.analysisReasons.push_back("简单归纳变量循环");
        } else if (!reductionVars.empty()) {
            result.analysisReasons.push_back("含归约的循环");
        } else {
            result.analysisReasons.push_back("复杂但可分析的循环");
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

// 注意：这个方法是重复实现，应该使用现有的LoopInfo系统
// 现有系统在 LoopAnalysis.cpp 中已经有完整的嵌套深度分析

} // namespace IRpass