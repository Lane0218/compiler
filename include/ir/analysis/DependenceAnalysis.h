//DependenceAnalysis.h
#pragma once
#include "ir/IR.h"
#include "ir/analysis/LoopAnalysis.h"
#include <vector>
#include <set>
#include <optional>

using namespace sysy;

namespace IRpass {

// 依赖类型
enum class DependenceType {
    None,       // 无依赖
    Flow,       // RAW (Read After Write)
    Anti,       // WAR (Write After Read)
    Output,     // WAW (Write After Write)
    Reduction   // 归约依赖
};

// 内存访问信息
struct MemoryAccess {
    int id = -1;                              // 访问的唯一ID
    const sysy::Instruction* inst = nullptr;  // 对应的指令
    const sysy::Value* base = nullptr;        // 数组基址
    const sysy::Value* index = nullptr;       // 索引表达式
    bool isRead = false;
    bool isWrite = false;
};

// 依赖边
struct DepEdge {
    int from_id = -1;
    int to_id = -1;
    DependenceType type = DependenceType::None;
    std::optional<int> distance;  // 依赖距离，未知时为nullopt

    bool operator<(const DepEdge& other) const {
        if (from_id != other.from_id) return from_id < other.from_id;
        if (to_id != other.to_id) return to_id < other.to_id;
        return static_cast<int>(type) < static_cast<int>(other.type);
    }
};

// 依赖分析器类
class DependenceAnalyzer {
public:
    /// 分析循环中的依赖关系
    std::set<DepEdge> analyzeDependencies(const std::vector<MemoryAccess>& accesses, const Loop* loop);
    
    /// 收集循环中的内存访问
    std::vector<MemoryAccess> collectMemoryAccesses(const Loop* loop);
    
    /// 检查两个内存访问是否存在循环携带依赖
    bool hasLoopCarriedDep(const MemoryAccess& a, const MemoryAccess& b, const Loop* loop);
    
    /// 检查两个索引是否存在冲突
    bool hasIndexConflict(const sysy::Value* indexA, const sysy::Value* indexB, const sysy::Value* inductionVar);
    
    /// 提取线性索引模式 (如 i, i+1, 2*i)
    bool extractLinearPattern(const sysy::Value* index, const sysy::Value* inductionVar, int& coefficient, int& constant);
    
    /// 查找归约变量
    std::vector<const sysy::Value*> findReductionVars(const Loop* loop);
    
    /// 检查是否为归约变量
    bool isReductionVar(const sysy::Value* v, const Loop* loop);

private:
    // 辅助函数
    bool isConstant(const sysy::Value* value);
    int getConstantValue(const sysy::Value* value);
    const sysy::Value* getAddressOperand(const sysy::Instruction* inst);
    const sysy::Value* extractBase(const sysy::Value* addr);
    
    // 指令类型检查
    bool isLoadInst(const sysy::Instruction* inst);
    bool isStoreInst(const sysy::Instruction* inst);
    bool isBinaryInst(const sysy::Instruction* inst);
};

} // namespace IRpass
