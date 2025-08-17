#include "ir/analysis/DependenceAnalysis.h"
#include "utils/Debug.h"
#include <algorithm>

namespace IRpass {

// 辅助函数实现
bool DependenceAnalyzer::isLoadInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kLoad;
}

bool DependenceAnalyzer::isStoreInst(const sysy::Instruction* inst) {
    return inst && inst->getKind() == sysy::Value::kStore;
}

bool DependenceAnalyzer::isBinaryInst(const sysy::Instruction* inst) {
    return inst && inst->isBinary();
}

// 获取内存操作的地址操作数
const sysy::Value* DependenceAnalyzer::getAddressOperand(const sysy::Instruction* inst) {
    if (isLoadInst(inst)) return inst->getOperand(0);
    if (isStoreInst(inst)) return inst->getOperand(1);
    return nullptr;
}

// 提取基址
const sysy::Value* DependenceAnalyzer::extractBase(const sysy::Value* addr) {
    if (!addr) return nullptr;

    // 处理GEP指令
    if (addr->getKind() == sysy::Value::kGetElementPtr) {
        if (const auto* gep = dynamic_cast<const sysy::GetElementPtrInst*>(addr)) {
            return gep->getOperand(0);
        }
    }

    // 检查是否为数组基址（全局变量、alloca、函数参数）
    if (addr->getKind() == sysy::Value::kGlobal ||
        addr->getKind() == sysy::Value::kAlloca ||
        addr->getKind() == sysy::Value::kArgument) {
        return addr;
    }

    return addr;
}

bool DependenceAnalyzer::isConstant(const sysy::Value* value) {
    return value && value->getKind() == sysy::Value::kConstant;
}

int DependenceAnalyzer::getConstantValue(const sysy::Value* value) {
    if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(value)) {
        return constVal->getInt();
    }
    return 0;
}

// ============================主要分析函数=============================

std::vector<MemoryAccess> DependenceAnalyzer::collectMemoryAccesses(const Loop* loop) {
    std::vector<MemoryAccess> accesses;
    int accessId = 0;

    // 直接使用Loop对象的blocks集合，避免重新遍历
    for (auto* bb : loop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (isLoadInst(inst.get()) || isStoreInst(inst.get())) {
                MemoryAccess access;
                access.id = accessId++;
                access.inst = inst.get();
                access.isRead = isLoadInst(inst.get());
                access.isWrite = isStoreInst(inst.get());
                access.base = extractBase(getAddressOperand(inst.get()));
                access.index = getAddressOperand(inst.get());
                accesses.push_back(access);
            }
        }
    }

    return accesses;
}

std::set<DepEdge> DependenceAnalyzer::analyzeDependencies(const std::vector<MemoryAccess>& accesses,
                                                          const Loop* loop) {
    std::set<DepEdge> deps;

    for (size_t i = 0; i < accesses.size(); ++i) {
        for (size_t j = i + 1; j < accesses.size(); ++j) {
            const auto& a = accesses[i];
            const auto& b = accesses[j];

            if (hasLoopCarriedDep(a, b, loop)) {
                DepEdge edge;
                edge.from_id = a.id;
                edge.to_id = b.id;

                // 确定依赖类型
                if (a.isWrite && b.isRead) {
                    edge.type = DependenceType::Flow;
                } else if (a.isRead && b.isWrite) {
                    edge.type = DependenceType::Anti;
                } else if (a.isWrite && b.isWrite) {
                    edge.type = DependenceType::Output;
                }

                // 检查是否为归约模式
                if (edge.type != DependenceType::None) {
                    if (a.base == b.base &&
                        (isReductionVar(a.inst, loop) || isReductionVar(b.inst, loop))) {
                        edge.type = DependenceType::Reduction;
                    }
                    deps.insert(edge);
                }
            }
        }
    }

    return deps;
}

bool DependenceAnalyzer::hasLoopCarriedDep(const MemoryAccess& a,
                                           const MemoryAccess& b,
                                           const Loop* loop) {
    // 1. 基本检查
    if (a.base != b.base) return false;        // 不同基址，无依赖
    if (!a.isWrite && !b.isWrite) return false; // 都是读，无依赖
    
    // 2. 获取循环归纳变量 - 简化版本，从循环头的PHI中找
    sysy::Value* inductionVar = nullptr;
    for (auto& inst : loop->header->getInstructions()) {
        if (auto* phi = dynamic_cast<sysy::PhiInst*>(inst.get())) {
            // 简单检查：PHI在循环头中，且有来自循环内外的incoming
            bool hasExternalIncoming = false;
            bool hasInternalIncoming = false;
            for (int i = 0; i < phi->getNumIncomings(); ++i) {
                sysy::BasicBlock* incomingBlock = phi->getIncomingBlock(i);
                if (loop->blocks.find(incomingBlock) == loop->blocks.end()) {
                    hasExternalIncoming = true;
                } else {
                    hasInternalIncoming = true;
                }
            }
            if (hasExternalIncoming && hasInternalIncoming) {
                inductionVar = phi;
                break;
            }
        }
    }
    
    if (!inductionVar) {
        return true; // 找不到归纳变量，保守返回有依赖
    }
    
    // 3. 分析两个内存访问的索引模式
    return hasIndexConflict(a.index, b.index, inductionVar);
}

bool DependenceAnalyzer::hasIndexConflict(const sysy::Value* indexA, 
                                          const sysy::Value* indexB, 
                                          const sysy::Value* inductionVar) {
    // 简化的索引模式识别和冲突检查
    
    // 情况1：两个索引完全相同
    if (indexA == indexB) {
        return true; // 同一位置，有依赖
    }
    
    // 情况2：都是简单的归纳变量访问 (如 a[i])
    if (indexA == inductionVar && indexB == inductionVar) {
        return true; // 同一位置，有依赖
    }
    
    // 情况3：一个是归纳变量，一个是常数
    if ((indexA == inductionVar && isConstant(indexB)) ||
        (indexB == inductionVar && isConstant(indexA))) {
        return false; // 不同位置，无依赖
    }
    
    // 情况4：分析线性表达式 (如 i+1, i-1, 2*i)
    int coeffA, constA, coeffB, constB;
    bool linearA = extractLinearPattern(indexA, inductionVar, coeffA, constA);
    bool linearB = extractLinearPattern(indexB, inductionVar, coeffB, constB);
    
    if (linearA && linearB) {
        // 两个都是线性表达式：A = coeffA * i + constA, B = coeffB * i + constB
        // 检查是否存在跨迭代冲突
        
        if (coeffA == coeffB) {
            // 系数相同，检查常数项
            return constA == constB; // 常数项相同才有冲突
        } else {
            // 系数不同，检查是否存在整数解
            int coeffDiff = coeffA - coeffB;
            int constDiff = constB - constA;
            
            if (constDiff % coeffDiff == 0) {
                int iterDiff = constDiff / coeffDiff;
                return iterDiff > 0 && iterDiff < 1000; // 合理范围内的跨迭代依赖
            }
            return false;
        }
    }
    
    // 情况5：复杂表达式，保守处理
    return true; // 无法分析，保守返回有依赖
}

bool DependenceAnalyzer::extractLinearPattern(const sysy::Value* index, 
                                              const sysy::Value* inductionVar,
                                              int& coefficient, int& constant) {
    coefficient = 0;
    constant = 0;
    
    if (!index) return false;
    
    // 直接是归纳变量：i
    if (index == inductionVar) {
        coefficient = 1;
        constant = 0;
        return true;
    }
    
    // 常数
    if (auto* constVal = dynamic_cast<const sysy::ConstantValue*>(index)) {
        coefficient = 0;
        constant = constVal->getInt();
        return true;
    }
    
    // 二元运算
    if (auto* binOp = dynamic_cast<const sysy::BinaryInst*>(index)) {
        sysy::Value* left = binOp->getOperand(0);
        sysy::Value* right = binOp->getOperand(1);
        
        switch (binOp->getKind()) {
            case sysy::Value::kAdd:
                // i + c 或 c + i
                if (left == inductionVar && isConstant(right)) {
                    coefficient = 1;
                    constant = getConstantValue(right);
                    return true;
                } else if (right == inductionVar && isConstant(left)) {
                    coefficient = 1;
                    constant = getConstantValue(left);
                    return true;
                }
                break;
                
            case sysy::Value::kSub:
                // i - c
                if (left == inductionVar && isConstant(right)) {
                    coefficient = 1;
                    constant = -getConstantValue(right);
                    return true;
                }
                break;
                
            case sysy::Value::kMul:
                // c * i 或 i * c
                if (left == inductionVar && isConstant(right)) {
                    coefficient = getConstantValue(right);
                    constant = 0;
                    return true;
                } else if (right == inductionVar && isConstant(left)) {
                    coefficient = getConstantValue(left);
                    constant = 0;
                    return true;
                }
                break;
        }
    }
    
    // GEP 指令：分析最后一个索引
    if (auto* gep = dynamic_cast<const sysy::GetElementPtrInst*>(index)) {
        if (gep->getNumOperands() > 1) {
            return extractLinearPattern(gep->getOperand(gep->getNumOperands() - 1), 
                                       inductionVar, coefficient, constant);
        }
    }
    
    return false; // 非线性模式
}

std::vector<const sysy::Value*> DependenceAnalyzer::findReductionVars(const Loop* loop) {
    std::vector<const sysy::Value*> redVars;

    // 遍历Loop对象已识别的blocks
    for (auto* bb : loop->blocks) {
        for (auto& inst : bb->getInstructions()) {
            if (isBinaryInst(inst.get()) && isReductionVar(inst.get(), loop)) {
                redVars.push_back(inst.get());
            }
        }
    }

    return redVars;
}

bool DependenceAnalyzer::isReductionVar(const sysy::Value* v, const Loop* loop) {
    const auto* inst = dynamic_cast<const sysy::Instruction*>(v);
    if (!inst || !isBinaryInst(inst)) return false;

    // 检查二元运算的操作数是否在Loop的blocks中定义
    for (int i = 0; i < inst->getNumOperands(); ++i) {
        auto* op = inst->getOperand(i);
        if (const auto* opInst = dynamic_cast<const sysy::Instruction*>(op)) {
            if (loop->blocks.count(opInst->getParent())) {
                return true;
            }
        }
    }

    return false;
}

} // namespace IRpass
