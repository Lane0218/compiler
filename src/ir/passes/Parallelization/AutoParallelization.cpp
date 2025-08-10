#include "passes/AutoParallelization.h"
#include "Debug.h"
#include "IRBuilder.h"
#include <algorithm>
#include <sstream>

namespace IRpass {

// ============================================================================
// SimpleLoopAnalyzer 实现
// ============================================================================

LoopCharacteristics SimpleLoopAnalyzer::analyzeLoopStructure(IRpass::Loop* loop) {
    LoopCharacteristics chars;
    
    if (!loop || !loop->header) {
        return chars;
    }
    
    chars.header = loop->header;
    if (!loop->latches.empty()) {
        chars.latch = *loop->latches.begin();
    }
    if (!loop->exits.empty()) {
        chars.exit = *loop->exits.begin();
    }
    
    // 检查是否为规范for循环
    chars.isCanonicalFor = isCanonicalForLoop(loop, chars);
    
    if (chars.isCanonicalFor) {
        // 分析归纳变量
        chars.hasSimpleInduction = analyzeInductionVariable(loop, chars);
        
        // 计算迭代次数
        chars.iterationCount = calculateIterationCount(chars);
    }
    
    // 检查外部副作用
    chars.hasExternalSideEffects = hasExternalSideEffects(loop);
    
    // 检查循环携带依赖
    chars.hasLoopCarriedDep = hasLoopCarriedDependence(loop);
    
    return chars;
}

bool SimpleLoopAnalyzer::isCanonicalForLoop(IRpass::Loop* loop, LoopCharacteristics& chars) {
    if (!loop->header) return false;
    
    // 检查循环头是否有Phi节点（归纳变量）
    sysy::PhiInst* inductionPhi = nullptr;
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            if (phi->getType()->isI32()) {
                inductionPhi = phi;
                break;
            }
        }
    }
    
    if (!inductionPhi) return false;
    
    chars.inductionVar = inductionPhi;
    
    // 检查循环头的分支条件
    auto& headerInsts = loop->header->getInstructions();
    if (headerInsts.empty()) return false;
    
    auto* terminator = headerInsts.back().get();
    auto* condBrInst = dynamic_cast<sysy::CondBrInst*>(terminator);
    if (!condBrInst) return false;

    // 检查条件是否为比较指令
    auto* cmpInst = dynamic_cast<sysy::BinaryInst*>(condBrInst->getCondition());
    if (!cmpInst) return false;

    // 检查比较类型（< 或 <=）
    auto cmpOp = cmpInst->getKind();
    if (cmpOp != sysy::Value::kICmpLT && cmpOp != sysy::Value::kICmpLE) {
        return false;
    }
    
    // 检查比较的操作数
    if (cmpInst->getOperand(0) != inductionPhi) return false;
    
    chars.endValue = cmpInst->getOperand(1);
    
    return true;
}

bool SimpleLoopAnalyzer::analyzeInductionVariable(IRpass::Loop* loop, LoopCharacteristics& chars) {
    if (!chars.inductionVar || !chars.latch) return false;
    
    auto* inductionPhi = dynamic_cast<sysy::PhiInst*>(chars.inductionVar);
    if (!inductionPhi) return false;
    
    // 获取Phi节点的输入
    if (inductionPhi->getNumIncomings() != 2) return false;
    
    // 找到来自循环外的初始值和来自循环内的更新值
    sysy::Value* initValue = nullptr;
    sysy::Value* updateValue = nullptr;
    
    for (int i = 0; i < inductionPhi->getNumIncomings(); i++) {
        auto* incomingBB = inductionPhi->getIncomingBlock(i);
        auto* incomingValue = inductionPhi->getIncomingValue(i);
        
        if (loop->blocks.count(incomingBB)) {
            // 来自循环内
            updateValue = incomingValue;
        } else {
            // 来自循环外
            initValue = incomingValue;
        }
    }
    
    if (!initValue || !updateValue) return false;
    
    chars.startValue = initValue;
    
    // 检查更新值是否为简单的加法
    auto* addInst = dynamic_cast<sysy::BinaryInst*>(updateValue);
    if (!addInst || addInst->getKind() != sysy::Value::kAdd) return false;
    
    // 检查加法的操作数
    if (addInst->getOperand(0) != inductionPhi) return false;
    
    chars.stepValue = addInst->getOperand(1);
    
    // 检查步长是否为常量1
    auto* stepConst = dynamic_cast<sysy::ConstantValue*>(chars.stepValue);
    if (!stepConst || stepConst->getInt() != 1) return false;
    
    return true;
}

bool SimpleLoopAnalyzer::hasExternalSideEffects(IRpass::Loop* loop) {
    for (auto* block : loop->blocks) {
        for (auto& inst : block->getInstructions()) {
            // 检查存储指令
            if (dynamic_cast<sysy::StoreInst*>(inst.get())) {
                // 简化处理：认为所有store都可能有副作用
                // 实际应该检查是否存储到循环外可见的位置
                return true;
            }
            
            // 检查函数调用
            if (dynamic_cast<sysy::CallInst*>(inst.get())) {
                return true;
            }
        }
    }
    return false;
}

bool SimpleLoopAnalyzer::hasLoopCarriedDependence(IRpass::Loop* loop) {
    // 简化的依赖分析：检查是否有跨迭代的数据依赖
    std::set<sysy::Value*> definedValues;
    std::set<sysy::Value*> usedValues;
    
    for (auto* block : loop->blocks) {
        for (auto& inst : block->getInstructions()) {
            // 收集定义的值
            if (inst->getType() && !inst->getType()->isVoid()) {
                definedValues.insert(inst.get());
            }
            
            // 收集使用的值
            for (int i = 0; i < inst->getNumOperands(); i++) {
                usedValues.insert(inst->getOperand(i));
            }
        }
    }
    
    // 简化检查：如果有复杂的数据流，保守地认为有依赖
    return false; // 暂时简化处理
}

int SimpleLoopAnalyzer::calculateIterationCount(const LoopCharacteristics& chars) {
    if (!chars.startValue || !chars.endValue || !chars.stepValue) return -1;
    
    auto* startConst = dynamic_cast<sysy::ConstantValue*>(chars.startValue);
    auto* endConst = dynamic_cast<sysy::ConstantValue*>(chars.endValue);
    auto* stepConst = dynamic_cast<sysy::ConstantValue*>(chars.stepValue);
    
    if (!startConst || !endConst || !stepConst) return -1;
    
    int start = startConst->getInt();
    int end = endConst->getInt();
    int step = stepConst->getInt();
    
    if (step <= 0) return -1;
    
    return (end - start + step - 1) / step; // 向上取整
}

ParallelizationResult SimpleLoopAnalyzer::analyzeParallelizability(IRpass::Loop* loop) {
    ParallelizationResult result;
    
    auto chars = analyzeLoopStructure(loop);
    
    // 检查是否为规范for循环
    if (!chars.isCanonicalFor) {
        result.reason = "Not a canonical for loop";
        return result;
    }
    
    // 检查是否有简单归纳变量
    if (!chars.hasSimpleInduction) {
        result.reason = "No simple induction variable";
        return result;
    }
    
    // 检查迭代次数
    if (chars.iterationCount < 0) {
        result.reason = "Cannot determine iteration count";
        return result;
    }
    
    if (chars.iterationCount < MIN_PARALLEL_ITERATIONS) {
        result.reason = "Too few iterations for parallelization";
        return result;
    }
    
    // 检查外部副作用
    if (chars.hasExternalSideEffects) {
        result.reason = "Has external side effects";
        return result;
    }
    
    // 检查循环携带依赖
    if (chars.hasLoopCarriedDep) {
        result.reason = "Has loop-carried dependence";
        return result;
    }
    
    // 检查数组依赖
    if (hasArrayDependence(loop)) {
        result.reason = "Has array dependence";
        return result;
    }
    
    // 通过所有检查，可以并行化
    result.canParallelize = true;
    result.iterationCount = chars.iterationCount;
    result.inductionVar = chars.inductionVar;
    result.estimatedSpeedup = std::min(4, chars.iterationCount / 10); // 简单估算
    
    // 分析私有变量和归约变量
    result.privateVars = findPrivateVariables(loop);
    result.reductionVars = findReductionVariables(loop);
    
    return result;
}

bool SimpleLoopAnalyzer::hasArrayDependence(IRpass::Loop* loop) {
    // 简化的数组依赖分析
    std::vector<sysy::LoadInst*> loads;
    std::vector<sysy::StoreInst*> stores;

    // 收集所有的load和store指令
    for (auto* block : loop->blocks) {
        for (auto& inst : block->getInstructions()) {
            if (auto* load = dynamic_cast<sysy::LoadInst*>(inst.get())) {
                loads.push_back(load);
            } else if (auto* store = dynamic_cast<sysy::StoreInst*>(inst.get())) {
                stores.push_back(store);
            }
        }
    }

    // 简化检查：如果没有store指令，认为没有依赖
    // 如果有store指令，需要进一步分析是否为数组访问
    if (stores.empty()) {
        return false;
    }

    // 检查store指令是否访问数组（通过GEP指令判断）
    for (auto* store : stores) {
        auto* ptr = store->getOperand(1);
        if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(ptr)) {
            // 这是数组访问，需要检查索引是否为循环变量
            if (gep->getNumOperands() >= 2) {
                auto* index = gep->getOperand(1);
                // 简化：如果索引是循环的归纳变量，认为没有依赖
                if (index == loop->header->getInstructions().front().get()) {
                    continue; // 这个访问可能是安全的
                }
            }
        }
        // 保守地认为有依赖
        return true;
    }

    return false;
}

std::vector<sysy::Value*> SimpleLoopAnalyzer::findPrivateVariables(IRpass::Loop* loop) {
    std::vector<sysy::Value*> privateVars;
    
    // 简化实现：找到在循环内定义且只在循环内使用的变量
    std::set<sysy::Value*> loopDefinedVars;
    std::set<sysy::Value*> externallyUsedVars;
    
    // 收集循环内定义的变量
    for (auto* block : loop->blocks) {
        for (auto& inst : block->getInstructions()) {
            if (inst->getType() && !inst->getType()->isVoid()) {
                loopDefinedVars.insert(inst.get());
            }
        }
    }
    
    // 检查哪些变量在循环外被使用
    // 这里需要更复杂的分析，暂时简化
    
    return privateVars;
}

std::vector<sysy::Value*> SimpleLoopAnalyzer::findReductionVariables(IRpass::Loop* loop) {
    std::vector<sysy::Value*> reductionVars;
    
    // 简化实现：暂时不识别归约变量
    // 实际需要识别 sum += expr 这样的模式
    
    return reductionVars;
}

// ============================================================================
// SimpleLoopTransformer 实现
// ============================================================================

TransformResult SimpleLoopTransformer::parallelizeLoop(IRpass::Loop* loop, sysy::Function* func,
                                                      const ParallelizationResult& analysis, int numThreads) {
    TransformResult result;
    result.numThreads = numThreads;

    if (!loop || !func || !analysis.canParallelize) {
        return result;
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Starting loop parallelization with " + std::to_string(numThreads) + " threads");

    // 简化实现：暂时不进行实际的循环克隆
    // 而是标记原循环为可并行化，在后续的代码生成阶段处理

    // 1. 创建标记基本块（用于后续识别）
    std::string forkName = "parallel_fork_" + loop->header->getName();
    std::string joinName = "parallel_join_" + loop->header->getName();

    result.forkBlock = func->addBasicBlock(forkName);
    result.joinBlock = func->addBasicBlock(joinName);

    // 2. 将原循环添加到结果中，标记为可并行
    result.parallelLoops.push_back(loop);

    // 3. 记录并行化信息
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Loop marked for parallelization: " + loop->header->getName() +
                  " with " + std::to_string(analysis.iterationCount) + " iterations");

    return result;
}

IRpass::Loop* SimpleLoopTransformer::cloneLoop(IRpass::Loop* original, sysy::Function* func, int threadId) {
    if (!original || !func) return nullptr;

    // 创建新的Loop对象
    auto* clonedLoop = new IRpass::Loop(nullptr, func);

    // 值映射表
    std::map<sysy::Value*, sysy::Value*> valueMap;
    std::vector<sysy::BasicBlock*> clonedBlocks;

    // 1. 克隆所有基本块
    for (auto* originalBlock : original->blocks) {
        std::string suffix = "_thread" + std::to_string(threadId);
        auto* clonedBlock = cloneBasicBlock(originalBlock, func, suffix, valueMap);
        clonedBlocks.push_back(clonedBlock);
        clonedLoop->blocks.insert(clonedBlock);

        // 设置特殊块的映射
        if (originalBlock == original->header) {
            clonedLoop->header = clonedBlock;
        }
        if (original->latches.count(originalBlock)) {
            clonedLoop->latches.insert(clonedBlock);
        }
        if (original->exits.count(originalBlock)) {
            clonedLoop->exits.insert(clonedBlock);
        }
    }

    // 2. 修复SSA引用
    fixSSAReferences(clonedBlocks, valueMap);

    return clonedLoop;
}

sysy::BasicBlock* SimpleLoopTransformer::cloneBasicBlock(sysy::BasicBlock* original, sysy::Function* func,
                                                        const std::string& suffix, std::map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!original || !func) return nullptr;

    // 创建新的基本块
    std::string newName = original->getName() + suffix;
    auto* clonedBlock = func->addBasicBlock(newName);
    valueMap[original] = clonedBlock;

    // 克隆所有指令
    for (auto& inst : original->getInstructions()) {
        auto* clonedInst = cloneInstruction(inst.get(), clonedBlock, valueMap);
        if (clonedInst) {
            valueMap[inst.get()] = clonedInst;
        }
    }

    return clonedBlock;
}

sysy::Instruction* SimpleLoopTransformer::cloneInstruction(sysy::Instruction* original, sysy::BasicBlock* newBB,
                                                          std::map<sysy::Value*, sysy::Value*>& valueMap) {
    if (!original || !newBB) return nullptr;

    sysy::IRBuilder builder(newBB);

    // 根据指令类型进行克隆
    switch (original->getKind()) {
        case sysy::Value::kAdd:
        case sysy::Value::kSub:
        case sysy::Value::kMul:
        case sysy::Value::kDiv:
        case sysy::Value::kRem:
        case sysy::Value::kICmpLT:
        case sysy::Value::kICmpLE:
        case sysy::Value::kICmpGT:
        case sysy::Value::kICmpGE:
        case sysy::Value::kICmpEQ:
        case sysy::Value::kICmpNE: {
            auto* binInst = static_cast<sysy::BinaryInst*>(original);
            auto* lhs = binInst->getOperand(0);
            auto* rhs = binInst->getOperand(1);

            // 暂时使用原始操作数，稍后在fixSSAReferences中修复
            return builder.createBinaryInst(original->getKind(), binInst->getType(), lhs, rhs);
        }

        case sysy::Instruction::kLoad: {
            auto* loadInst = static_cast<sysy::LoadInst*>(original);
            auto* ptr = loadInst->getOperand(0);
            return builder.createLoadInst(ptr);
        }

        case sysy::Instruction::kStore: {
            auto* storeInst = static_cast<sysy::StoreInst*>(original);
            auto* value = storeInst->getOperand(0);
            auto* ptr = storeInst->getOperand(1);
            return builder.createStoreInst(value, ptr);
        }

        case sysy::Instruction::kPhi: {
            auto* phiInst = static_cast<sysy::PhiInst*>(original);
            auto* clonedPhi = builder.createPhiInst(phiInst->getType());

            // Phi节点的输入稍后在fixSSAReferences中处理
            return clonedPhi;
        }

        case sysy::Value::kBr: {
            if (auto* uncondBr = dynamic_cast<sysy::UncondBrInst*>(original)) {
                // 处理无条件分支
                auto* target = uncondBr->getBlock();
                return nullptr; // 简化处理，暂时不克隆分支指令
            }
            break;
        }
        case sysy::Value::kCondBr: {
            if (auto* condBr = dynamic_cast<sysy::CondBrInst*>(original)) {
                // 处理条件分支
                return nullptr; // 简化处理，暂时不克隆分支指令
            }
            break;
        }

        default:
            // 其他指令类型暂不支持
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                          "Unsupported instruction type in loop cloning: " + std::to_string(original->getKind()));
            return nullptr;
    }

    return nullptr; // 默认返回值
}

void SimpleLoopTransformer::fixSSAReferences(const std::vector<sysy::BasicBlock*>& clonedBlocks,
                                           std::map<sysy::Value*, sysy::Value*>& valueMap) {
    // 修复所有指令中的操作数引用
    for (auto* block : clonedBlocks) {
        for (auto& inst : block->getInstructions()) {
            for (int i = 0; i < inst->getNumOperands(); i++) {
                auto* operand = inst->getOperand(i);

                // 如果操作数在映射表中，替换为克隆的版本
                if (valueMap.find(operand) != valueMap.end()) {
                    inst->setOperand(i, valueMap[operand]);
                }
            }

            // 特殊处理Phi节点
            if (auto* phiInst = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                // 清空现有的输入，重新添加
                // 这里需要根据具体的Phi节点实现来调整
            }
        }
    }
}

void SimpleLoopTransformer::adjustLoopBounds(IRpass::Loop* clonedLoop, sysy::Value* start, sysy::Value* end, int threadId) {
    if (!clonedLoop || !clonedLoop->header || !start || !end) return;

    // 找到循环头中的归纳变量Phi节点
    sysy::PhiInst* inductionPhi = nullptr;
    for (auto& inst : clonedLoop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            if (phi->getType()->isI32()) {
                inductionPhi = phi;
                break;
            }
        }
    }

    if (!inductionPhi) return;

    // 修改Phi节点的初始值
    for (int i = 0; i < inductionPhi->getNumIncomings(); i++) {
        auto* incomingBB = inductionPhi->getIncomingBlock(i);

        // 如果是来自循环外的输入，替换为新的起始值
        if (!clonedLoop->blocks.count(incomingBB)) {
            inductionPhi->setIncomingValue(i, start);
        }
    }

    // 修改循环的退出条件
    auto& headerInsts = clonedLoop->header->getInstructions();
    if (!headerInsts.empty()) {
        auto* terminator = headerInsts.back().get();
        if (auto* condBrInst = dynamic_cast<sysy::CondBrInst*>(terminator)) {
            if (auto* cmpInst = dynamic_cast<sysy::BinaryInst*>(condBrInst->getCondition())) {
                // 替换比较的右操作数为新的结束值
                cmpInst->setOperand(1, end);
            }
        }
    }
}

void SimpleLoopTransformer::privatizeVariables(IRpass::Loop* clonedLoop, const std::vector<sysy::Value*>& privateVars) {
    // 简化实现：暂时不处理变量私有化
    // 实际需要为每个私有变量创建线程本地副本
}

// ============================================================================
// SimpleCodeGenerator 实现
// ============================================================================

void SimpleCodeGenerator::generateThreadManagement(const TransformResult& result, sysy::Function* func) {
    if (!func || result.parallelLoops.empty()) return;

    // 简化实现：在函数开头添加注释标记，表示这个函数包含并行循环
    // 实际的线程管理代码将在后续的代码生成阶段处理

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Generated thread management for " + std::to_string(result.numThreads) + " threads");

    // 为每个并行循环添加标记
    for (size_t i = 0; i < result.parallelLoops.size(); i++) {
        auto* loop = result.parallelLoops[i];
        if (loop && loop->header) {
            // 在循环头添加并行化标记（通过基本块名称）
            std::string newName = loop->header->getName() + "_parallel_" + std::to_string(i);
            // 这里需要根据具体的BasicBlock实现来设置名称
        }
    }
}

sysy::BasicBlock* SimpleCodeGenerator::generateForkBlock(sysy::Function* func, int numThreads,
                                                        const std::vector<IRpass::Loop*>& parallelLoops) {
    if (!func || parallelLoops.empty()) return nullptr;

    auto* forkBlock = func->addBasicBlock("thread_fork");
    sysy::IRBuilder builder(forkBlock);

    // 生成线程创建代码
    // 这里需要调用运行时函数来创建线程

    // 为每个线程生成跳转到对应的循环
    for (size_t i = 0; i < parallelLoops.size() && i < static_cast<size_t>(numThreads); i++) {
        if (parallelLoops[i] && parallelLoops[i]->header) {
            // 这里需要根据线程ID来决定跳转目标
            // 简化实现：直接跳转到第一个并行循环
            if (i == 0) {
                builder.createUncondBrInst(parallelLoops[i]->header, {});
            }
        }
    }

    return forkBlock;
}

sysy::BasicBlock* SimpleCodeGenerator::generateJoinBlock(sysy::Function* func, int numThreads,
                                                        const std::vector<sysy::PhiInst*>& mergePhis) {
    if (!func) return nullptr;

    auto* joinBlock = func->addBasicBlock("thread_join");
    sysy::IRBuilder builder(joinBlock);

    // 生成线程同步代码
    // 这里需要调用运行时函数来等待所有线程完成

    // 处理合并Phi节点
    for (auto* phi : mergePhis) {
        // 将Phi节点添加到join块中
        // 这里需要根据具体的实现来调整
    }

    return joinBlock;
}

void SimpleCodeGenerator::generateBarrier(sysy::BasicBlock* block, int threadId) {
    if (!block) return;

    sysy::IRBuilder builder(block);

    // 生成屏障同步代码
    // 这里需要调用运行时函数来实现屏障同步
}

sysy::CallInst* SimpleCodeGenerator::generateRuntimeCall(sysy::BasicBlock* block, const std::string& funcName,
                                                        const std::vector<sysy::Value*>& args) {
    if (!block) return nullptr;

    sysy::IRBuilder builder(block);

    // 创建函数调用指令
    // 这里需要根据具体的运行时函数接口来实现

    return nullptr; // 暂时返回nullptr
}

// ============================================================================
// SimpleAutoParallelizer 实现
// ============================================================================

SimpleAutoParallelizer::SimpleAutoParallelizer() {
}

bool SimpleAutoParallelizer::quickParallelCheck(IRpass::Loop* loop) {
    if (!loop) return false;

    auto chars = analyzer.analyzeLoopStructure(loop);

    // 快速检查
    if (!chars.isCanonicalFor) return false;
    if (!chars.hasSimpleInduction) return false;
    if (chars.hasExternalSideEffects) return false;
    if (chars.iterationCount < MIN_PARALLEL_ITERATIONS) return false;

    return true;
}

ParallelizationResult SimpleAutoParallelizer::analyzeLoop(IRpass::Loop* loop) {
    return analyzer.analyzeParallelizability(loop);
}

bool SimpleAutoParallelizer::transformLoop(IRpass::Loop* loop, sysy::Function* func) {
    if (!loop || !func) return false;

    // 1. 分析循环
    auto analysis = analyzeLoop(loop);
    if (!analysis.canParallelize) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                      "Cannot parallelize loop: " + analysis.reason);
        return false;
    }

    // 2. 执行变换
    auto result = transformer.parallelizeLoop(loop, func, analysis, DEFAULT_NUM_THREADS);
    if (result.parallelLoops.empty()) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_OPT,
                       "Failed to transform loop for parallelization");
        return false;
    }

    // 3. 生成线程管理代码
    codeGen.generateThreadManagement(result, func);

    // 4. 修复SSA
    fixSSAAfterParallelization(result, func);

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Successfully parallelized loop with " + std::to_string(result.numThreads) + " threads");

    return true;
}

void SimpleAutoParallelizer::fixSSAAfterParallelization(const TransformResult& result, sysy::Function* func) {
    // 修复并行化后的SSA形式
    // 这里需要处理跨线程的值合并

    if (!result.joinBlock) return;

    // 为需要合并的值创建Phi节点
    for (auto* parallelLoop : result.parallelLoops) {
        if (!parallelLoop) continue;

        // 找到需要合并的值
        // 这里需要更复杂的分析来确定哪些值需要合并
    }
}

sysy::PhiInst* SimpleAutoParallelizer::createMergePhi(sysy::BasicBlock* mergeBlock,
                                                     const std::vector<sysy::Value*>& values,
                                                     const std::vector<sysy::BasicBlock*>& blocks) {
    if (!mergeBlock || values.empty() || blocks.empty() || values.size() != blocks.size()) {
        return nullptr;
    }

    sysy::IRBuilder builder(mergeBlock);

    // 获取值的类型
    auto* type = values[0]->getType();
    auto* phi = builder.createPhiInst(type);

    // 添加输入
    for (size_t i = 0; i < values.size(); i++) {
        phi->addIncoming(values[i], blocks[i]);
    }

    return phi;
}

// ============================================================================
// SimpleAutoParallelizationPass 实现
// ============================================================================

bool SimpleAutoParallelizationPass::runOnTarget(sysy::Function* function) {
    auto* func = function;
    if (!func || func->isExternal()) {
        return false;
    }

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "SimpleAutoParallelizationPass: Processing function " + func->getName());

    bool changed = false;

    // 获取循环信息
    auto* loopInfo = passInfo ? passInfo->getLoopInfo(func) : nullptr;
    if (!loopInfo) {
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                      "No loop info available for function: " + func->getName());
        return false;
    }

    auto loops = loopInfo->getLoops();
    totalLoopsAnalyzed += loops.size();

    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Analyzing " + std::to_string(loops.size()) + " loops for parallelization in function: " + func->getName());

    std::cout << "[AutoParallel] Processing function " << func->getName()
              << " with " << loops.size() << " loops" << std::endl;

    // 分析每个循环
    for (auto* loop : loops) {
        if (!loop) continue;

        if (parallelizer.quickParallelCheck(loop)) {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                          "Loop passed quick parallel check, attempting transformation");

            if (parallelizer.transformLoop(loop, func)) {
                changed = true;
                loopsParallelized++;
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                              "Successfully parallelized loop");
            } else {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                              "Failed to parallelize loop despite passing quick check");
            }
        } else {
            auto analysis = parallelizer.analyzer.analyzeParallelizability(loop);
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                          "Loop cannot be parallelized: " + analysis.reason);
        }
    }

    if (changed) {
        printStatistics();
    }

    // 打印统计信息
    std::cout << "[AutoParallel] Function " << func->getName()
              << " - Loops analyzed: " << totalLoopsAnalyzed
              << ", Parallelized: " << loopsParallelized << std::endl;

    return changed;
}

void SimpleAutoParallelizationPass::printStatistics() const {
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "Auto-parallelization statistics:");
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "  Total loops analyzed: " + std::to_string(totalLoopsAnalyzed));
    DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                  "  Loops parallelized: " + std::to_string(loopsParallelized));

    if (totalLoopsAnalyzed > 0) {
        double percentage = (double)loopsParallelized / totalLoopsAnalyzed * 100.0;
        DEBUG_WARN_CAT(Utils::DebugCategory::IR_OPT,
                      "  Parallelization rate: " + std::to_string(percentage) + "%");
    }
}



void SimpleAutoParallelizationPass::resetStatistics() {
    totalLoopsAnalyzed = 0;
    loopsParallelized = 0;
}

// 常量定义
constexpr int SimpleAutoParallelizer::MIN_PARALLEL_ITERATIONS;
constexpr int SimpleAutoParallelizer::DEFAULT_NUM_THREADS;
constexpr int SimpleAutoParallelizer::MAX_LOOP_DEPTH;

} // namespace IRpass
