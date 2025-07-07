#ifndef IR_PASSES_SCCP_H
#define IR_PASSES_SCCP_H

#include "ir/IR.h"
#include "utils/Debug.h"
#include "ir/IRBuilder.h"
#include "ir/IRPassManager.h"
#include <cmath>
#include <map>
#include <vector>
#include <memory>
#include <unordered_map>
#include <unordered_set>
#include <queue>
#include <sstream>
#include <iostream>
#include <cassert>
#include <queue>
#include <unordered_set>
#include <unordered_map>
#include "ir/analysis/IRLivenessAnalysis.h"

namespace sysy {
    class Function;
    class Instruction;
    class BinaryInst;
    class UnaryInst;
    class PhiInst;
    class StoreInst;
    class LoadInst;
    class Value;
    class BasicBlock;
    class GlobalValue;
    class ConstantValue;
    class UncondBrInst;
    class CondBrInst;
}

namespace IRpass {

// 自定义hash函数用于std::pair
struct PairHash {
    template <class T1, class T2>
    std::size_t operator() (const std::pair<T1, T2>& p) const {
        auto h1 = std::hash<T1>{}(p.first);
        auto h2 = std::hash<T2>{}(p.second);
        return h1 ^ (h2 << 1);
    }
};

// SCCP 数据流分析中的值状态
enum class SCCPValueState {
    TOP,        // 未初始化/未知
    CONSTANT,   // 常量值
    BOTTOM      // 不确定/多个可能值
};

// SCCP 数据流分析中的值信息
struct SCCPValueInfo {
    SCCPValueState state;
    sysy::Value* constantValue;
    
    SCCPValueInfo() : state(SCCPValueState::TOP), constantValue(nullptr) {}
    SCCPValueInfo(sysy::Value* value) : state(SCCPValueState::CONSTANT), constantValue(value) {}
    
    bool isTop() const { return state == SCCPValueState::TOP; }
    bool isConstant() const { return state == SCCPValueState::CONSTANT; }
    bool isBottom() const { return state == SCCPValueState::BOTTOM; }
    
    void markBottom() { state = SCCPValueState::BOTTOM; constantValue = nullptr; }
    void setConstant(sysy::Value* value) { state = SCCPValueState::CONSTANT; constantValue = value; }
};

// SCCP 分析类完整定义
class SCCPAnalysis {
private:
    sysy::Function* function;
    
    // 数据流分析状态
    std::unordered_map<sysy::Value*, SCCPValueInfo> valueState;
    std::unordered_set<sysy::BasicBlock*> executableBlocks;
    std::unordered_set<std::pair<sysy::BasicBlock*, sysy::BasicBlock*>, PairHash> executableEdges;
    // 工作列表
    std::queue<sysy::Instruction*> instWorkList;
    std::queue<std::pair<sysy::BasicBlock*, sysy::BasicBlock*>> edgeWorkList;
    
    // 辅助函数
    bool isExecutable(sysy::BasicBlock* bb) const;
    bool isExecutable(sysy::BasicBlock* from, sysy::BasicBlock* to) const;
    SCCPValueInfo getValueInfo(sysy::Value* value);
    SCCPValueInfo meetValues(const SCCPValueInfo& a, const SCCPValueInfo& b);
    void processInstruction(sysy::Instruction* inst);
    void processPhiInstruction(sysy::PhiInst* phi);
    void processBranchInstruction(sysy::Instruction* branch);
    void addInstructionToWorkList(sysy::Instruction* inst);
    void addEdgeToWorkList(sysy::BasicBlock* from, sysy::BasicBlock* to);
    
    // 新增：用于指令简化的辅助函数
    SCCPValueInfo foldBinaryInst(sysy::BinaryInst* inst);
    SCCPValueInfo foldUnaryInst(sysy::UnaryInst* inst);
    SCCPValueInfo foldCmpInst(sysy::Instruction* inst);
    SCCPValueInfo foldCastInst(sysy::Instruction* inst);

public:
    SCCPAnalysis(sysy::Function* func) : function(func) {}
    
    void analyze();
    bool isConstant(sysy::Value* value) const;
    sysy::Value* getConstantValue(sysy::Value* value) const;
    const std::unordered_set<sysy::BasicBlock*>& getExecutableBlocks() const { return executableBlocks; }
};

// SCCP Pass 类声明
class SCCP : public FunctionPass {
private:
    std::unique_ptr<SCCPAnalysis> sccpAnalysis;
    std::vector<std::pair<sysy::Instruction*, sysy::Value*>> toReplace;
    
public:
    SCCP() : FunctionPass("SCCP") {}
    bool runonfunction(sysy::Function* function);
    void removeBasicBlockSafe(sysy::BasicBlock *block);
    bool runOnTarget(sysy::Function* function) override;
    void replaceInstructionWithConstant(sysy::Instruction* inst, sysy::Value* constant);
    void removePhiIncomingFrom(sysy::BasicBlock* block, sysy::BasicBlock* pred);
    std::string getNameOrPtr(sysy::Value* v) {
        std::string name = v->getName();
        if (!name.empty()) return name;
        // 指针地址转为字符串，取后5位
        std::ostringstream oss;
        oss << v;
        std::string addr = oss.str();
        if (addr.size() > 5) {
            return addr.substr(addr.size() - 5);
        } else {
            return addr;
        }
    };
};

} // namespace IRpass

#endif // IR_PASSES_SCCP_H