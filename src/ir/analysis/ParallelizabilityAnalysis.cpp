#include "ir/passes/Parallelization/ParallelizabilityAnalysis.h"
#include "Debug.h"
#include <iostream>
#include <algorithm>

namespace IRpass {

bool ParallelizabilityAnalysisPass::run() {
    if (!target) return false;
    return runOnTarget(target);
}

bool ParallelizabilityAnalysisPass::runOnTarget(sysy::Function* function) {
    std::cout << "[ParallelizabilityAnalysis] Analyzing function: " << function->getName() << std::endl;

    // 获取LoopSimplify Pass的结果
    auto loopSimplifyPass = getAnalysisPass<LoopSimplifyPass>();
    if (!loopSimplifyPass) {
        std::cout << "[ParallelizabilityAnalysis] Warning: LoopSimplify pass not found, using fallback detection" << std::endl;
        return runFallbackAnalysis(function);
    }

    // 获取规范化的循环信息
    const auto& loops = loopSimplifyPass->getDetectedLoops();
    if (loops.empty()) {
        std::cout << "[ParallelizabilityAnalysis] No loops found in function" << std::endl;
        return false;
    }

    std::cout << "[ParallelizabilityAnalysis] Analyzing " << loops.size() << " loops" << std::endl;

    bool foundParallelizableLoops = false;

    // 分析每个循环的并行化可行性
    for (const auto& loop : loops) {
        auto parallelInfo = analyzeLoop(loop);
        loopInfo[loop.header] = parallelInfo;

        if (parallelInfo.isParallelizable) {
            std::cout << "[ParallelizabilityAnalysis] Loop in block "
                      << loop.header->getName() << " is parallelizable!" << std::endl;
            std::cout << "  Strategy: " << getStrategyName(parallelInfo.strategy) << std::endl;
            std::cout << "  Benefit: " << parallelInfo.parallelizationBenefit << std::endl;
            std::cout << "  Estimated iterations: " << parallelInfo.estimatedIterations << std::endl;
            std::cout << "  Dependencies: " << parallelInfo.dependencies.size() << std::endl;
            std::cout << "  Reduction vars: " << parallelInfo.reductionVars.size() << std::endl;

            foundParallelizableLoops = true;
        } else {
            std::cout << "[ParallelizabilityAnalysis] Loop in block "
                      << loop.header->getName() << " is NOT parallelizable" << std::endl;
            printNonParallelizableReasons(parallelInfo);
        }
    }

    return foundParallelizableLoops;
}

bool ParallelizabilityAnalysisPass::runFallbackAnalysis(sysy::Function* function) {
    // 简化的循环检测作为后备方案
    for (auto& bb : function->getBasicBlocks()) {
        if (isLoopHeader(bb.get())) {
            ParallelLoopInfo loop;
            loop.header = bb.get();

            auto parallelInfo = analyzeLoop(loop);
            loopInfo[bb.get()] = parallelInfo;

            if (parallelInfo.isParallelizable) {
                std::cout << "[ParallelizabilityAnalysis] Found parallelizable loop (fallback)" << std::endl;
                return true;
            }
        }
    }
    return false;
}

ParallelizationInfo ParallelizabilityAnalysisPass::analyzeLoop(const ParallelLoopInfo& loop) {
    ParallelizationInfo info;
    
    // 1. 收集内存访问
    auto memoryAccesses = collectMemoryAccesses(loop);
    
    // 2. 分析依赖关系
    info.dependencies = analyzeDependencies(loop);
    
    // 3. 检测归纳变量
    info.inductionVars = detectInductionVariables(loop);
    
    // 4. 检测归约变量
    info.reductionVars = detectReductionVariables(loop);
    
    // 5. 估算迭代次数
    info.estimatedIterations = estimateIterationCount(loop);
    
    // 6. 判断是否可并行化
    info.isParallelizable = (info.dependencies.empty() || 
                            !info.reductionVars.empty());
    
    // 7. 选择并行化策略
    if (info.isParallelizable) {
        info.strategy = selectParallelizationStrategy(info);
        info.parallelizationBenefit = calculateParallelizationBenefit(loop, info);
    }
    
    return info;
}

std::vector<MemoryAccess> ParallelizabilityAnalysisPass::collectMemoryAccesses(const ParallelLoopInfo& loop) {
    std::vector<MemoryAccess> accesses;
    
    // 遍历循环中的所有指令
    for (auto block : loop.blocks) {
        for (auto& inst : block->getInstructions()) {
            if (isArrayAccess(inst.get())) {
                auto baseAddr = extractBaseAddress(inst.get());
                auto indexExpr = extractIndexExpression(inst.get());
                
                bool isRead = dynamic_cast<sysy::LoadInst*>(inst.get()) != nullptr;
                bool isWrite = dynamic_cast<sysy::StoreInst*>(inst.get()) != nullptr;
                
                accesses.emplace_back(inst.get(), baseAddr, indexExpr, isRead, isWrite);
            }
        }
    }
    
    return accesses;
}

std::set<std::pair<MemoryAccess*, MemoryAccess*>>
ParallelizabilityAnalysisPass::analyzeDependencies(const ParallelLoopInfo& loop) {
    std::set<std::pair<MemoryAccess*, MemoryAccess*>> dependencies;
    
    auto accesses = collectMemoryAccesses(loop);
    
    // 检查每对内存访问之间的依赖关系
    for (size_t i = 0; i < accesses.size(); ++i) {
        for (size_t j = i + 1; j < accesses.size(); ++j) {
            if (hasLoopCarriedDependence(accesses[i], accesses[j], loop)) {
                dependencies.insert({&accesses[i], &accesses[j]});
            }
        }
    }
    
    return dependencies;
}

bool ParallelizabilityAnalysisPass::hasLoopCarriedDependence(
    const MemoryAccess& access1, const MemoryAccess& access2, const ParallelLoopInfo& loop) {
    
    // 简化的依赖分析
    // 如果两个访问使用相同的基地址但不同的索引表达式，可能存在依赖
    if (access1.baseAddress == access2.baseAddress) {
        // 检查索引表达式是否涉及归纳变量
        if (access1.indexExpression != access2.indexExpression) {
            // 如果一个是写操作，另一个是读操作，可能存在依赖
            if ((access1.isWrite && access2.isRead) || 
                (access1.isRead && access2.isWrite) ||
                (access1.isWrite && access2.isWrite)) {
                return true;
            }
        }
    }
    
    return false;
}

std::vector<sysy::Value*> ParallelizabilityAnalysisPass::detectInductionVariables(const ParallelLoopInfo& loop) {
    std::vector<sysy::Value*> inductionVars;
    
    // 在循环头中查找PHI节点
    if (loop.header) {
        for (auto& inst : loop.header->getInstructions()) {
            if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
                // 简单检查：PHI节点的一个操作数来自循环外，另一个来自循环内
                if (isInductionVariable(phi, loop)) {
                    inductionVars.push_back(phi);
                }
            }
        }
    }
    
    return inductionVars;
}

std::vector<sysy::Value*> ParallelizabilityAnalysisPass::detectReductionVariables(const ParallelLoopInfo& loop) {
    std::vector<sysy::Value*> reductionVars;
    
    // 查找归约模式：var = var op expr
    for (auto block : loop.blocks) {
        for (auto& inst : block->getInstructions()) {
            if (isReductionPattern(inst.get(), loop)) {
                reductionVars.push_back(inst.get());
            }
        }
    }
    
    return reductionVars;
}

// 辅助函数实现
bool ParallelizabilityAnalysisPass::isLoopHeader(sysy::BasicBlock* bb) {
    // 简化检测：如果基本块有来自后面基本块的前驱，可能是循环头
    for (auto pred : bb->getPredecessors()) {
        // 这里需要更复杂的控制流分析
        // 暂时简化为检查是否有条件分支指令
        for (auto& inst : pred->getInstructions()) {
            if (dynamic_cast<sysy::CondBranchInst*>(inst.get())) {
                return true;
            }
        }
    }
    return false;
}

bool ParallelizabilityAnalysisPass::isArrayAccess(sysy::Instruction* inst) {
    // 检查是否是数组访问指令
    if (auto* load = dynamic_cast<sysy::LoadInst*>(inst)) {
        // 检查加载的地址是否是数组元素地址
        return dynamic_cast<sysy::GetElementPtrInst*>(load->getPointer()) != nullptr;
    }
    if (auto* store = dynamic_cast<sysy::StoreInst*>(inst)) {
        return dynamic_cast<sysy::GetElementPtrInst*>(store->getPointer()) != nullptr;
    }
    return false;
}

sysy::Value* ParallelizabilityAnalysisPass::extractBaseAddress(sysy::Instruction* inst) {
    if (auto* load = dynamic_cast<sysy::LoadInst*>(inst)) {
        if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(load->getPointer())) {
            return gep->getPointer();
        }
    }
    if (auto* store = dynamic_cast<sysy::StoreInst*>(inst)) {
        if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(store->getPointer())) {
            return gep->getPointer();
        }
    }
    return nullptr;
}

sysy::Value* ParallelizabilityAnalysisPass::extractIndexExpression(sysy::Instruction* inst) {
    if (auto* load = dynamic_cast<sysy::LoadInst*>(inst)) {
        if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(load->getPointer())) {
            if (gep->getNumIndices() > 0) {
                return gep->getIndex(0);
            }
        }
    }
    if (auto* store = dynamic_cast<sysy::StoreInst*>(inst)) {
        if (auto* gep = dynamic_cast<sysy::GetElementPtrInst*>(store->getPointer())) {
            if (gep->getNumIndices() > 0) {
                return gep->getIndex(0);
            }
        }
    }
    return nullptr;
}

int ParallelizabilityAnalysisPass::estimateIterationCount(const ParallelLoopInfo& loop) {
    // 简化实现：返回固定值
    return 1000; // 假设1000次迭代
}

double ParallelizabilityAnalysisPass::calculateParallelizationBenefit(const ParallelLoopInfo& loop, const ParallelizationInfo& info) {
    // 简化的收益计算
    if (info.estimatedIterations > 100) {
        return 0.8; // 高收益
    } else if (info.estimatedIterations > 10) {
        return 0.5; // 中等收益
    } else {
        return 0.1; // 低收益
    }
}

ParallelizationInfo::Strategy ParallelizabilityAnalysisPass::selectParallelizationStrategy(const ParallelizationInfo& info) {
    if (!info.reductionVars.empty()) {
        return ParallelizationInfo::Strategy::REDUCTION_PARALLEL;
    } else {
        return ParallelizationInfo::Strategy::SIMPLE_PARALLEL;
    }
}

bool ParallelizabilityAnalysisPass::isInductionVariable(sysy::Value* value, const ParallelLoopInfo& loop) {
    // 简化实现
    return true;
}

bool ParallelizabilityAnalysisPass::isReductionPattern(sysy::Value* value, const ParallelLoopInfo& loop) {
    // 检测归约模式：var = var op expr
    if (auto* binOp = dynamic_cast<sysy::BinaryInst*>(value)) {
        auto opcode = binOp->getOpcode();

        // 检查是否是归约操作
        if (opcode == sysy::BinaryInst::Add || opcode == sysy::BinaryInst::Mul ||
            opcode == sysy::BinaryInst::And || opcode == sysy::BinaryInst::Or ||
            opcode == sysy::BinaryInst::Xor) {

            // 检查是否有一个操作数是循环不变量
            auto lhs = binOp->getOperand(0);
            auto rhs = binOp->getOperand(1);

            return isLoopInvariant(lhs, loop) || isLoopInvariant(rhs, loop);
        }
    }
    return false;
}

bool ParallelizabilityAnalysisPass::isLoopInvariant(sysy::Value* value, const ParallelLoopInfo& loop) {
    // 检查值是否是循环不变量
    if (auto* inst = dynamic_cast<sysy::Instruction*>(value)) {
        auto parentBlock = inst->getParent();
        return loop.blocks.find(parentBlock) == loop.blocks.end();
    }

    // 常量总是循环不变量
    return dynamic_cast<sysy::Constant*>(value) != nullptr;
}

std::string ParallelizabilityAnalysisPass::getStrategyName(ParallelizationInfo::Strategy strategy) {
    switch (strategy) {
        case ParallelizationInfo::Strategy::SIMPLE_PARALLEL:
            return "Simple Parallel";
        case ParallelizationInfo::Strategy::REDUCTION_PARALLEL:
            return "Reduction Parallel";
        case ParallelizationInfo::Strategy::PIPELINE_PARALLEL:
            return "Pipeline Parallel";
        default:
            return "Unknown";
    }
}

void ParallelizabilityAnalysisPass::printNonParallelizableReasons(const ParallelizationInfo& info) {
    std::cout << "  Reasons for non-parallelizability:" << std::endl;

    if (!info.dependencies.empty()) {
        std::cout << "    - Has " << info.dependencies.size() << " loop-carried dependencies" << std::endl;
    }

    if (info.estimatedIterations < 10) {
        std::cout << "    - Too few iterations (" << info.estimatedIterations << ")" << std::endl;
    }

    if (info.parallelizationBenefit < 0.1) {
        std::cout << "    - Low parallelization benefit (" << info.parallelizationBenefit << ")" << std::endl;
    }
}

template<typename PassType>
PassType* ParallelizabilityAnalysisPass::getAnalysisPass() {
    // 这里需要实现从Pass管理器获取其他Pass的机制
    // 暂时返回nullptr，需要与Pass管理器集成
    return nullptr;
}

} // namespace IRpass
