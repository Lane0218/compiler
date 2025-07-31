#ifndef MIR_MIRBUILDER_H
#define MIR_MIRBUILDER_H

#include "MIR.h"
#include "MIRUtils.h"
#include "IR.h"
#include <memory>
#include <unordered_map>
#include <unordered_set>

namespace MIR
{

// Phi指令处理相关的数据结构
struct PhiIncoming {
    sysy::Value* value;
    sysy::BasicBlock* block;
};

struct PhiInfo {
    sysy::PhiInst* phiInst;
    int resultReg;
    std::vector<PhiIncoming> incomings;
};

class MIRBuilder
{
private:
    std::unique_ptr<MachineModule> machineModule;

    // 映射表
    std::unordered_map<sysy::Value *, int>                      valueToVReg;
    std::unordered_map<sysy::BasicBlock *, MachineBasicBlock *> blockMapping;
    std::unordered_map<sysy::Function *, MachineFunction *>     functionMapping;

    // 当前上下文
    MachineFunction                                            *currentMF = nullptr;
    MachineBasicBlock                                          *currentMBB = nullptr;
    std::unordered_map<sysy::BasicBlock *, MachineBasicBlock *> basicBlockMap;
    // std::unordered_map<sysy::Value *, MIR::MachineOperand>      valueMap;

    // Phi指令延迟处理
    std::vector<PhiInfo> pendingPhis;

    // 栈参数加载跟踪
    std::unordered_set<sysy::Value*> loadedStackParams;

    // 统计信息
    int totalInstructionsGenerated;
    int totalBasicBlocksGenerated;
    int totalFunctionsGenerated;

public:
    MIRBuilder();
    ~MIRBuilder() = default;

    // 主要转换接口
    std::unique_ptr<MachineModule> lowerModule(sysy::Module *irModule);

    // 统计信息
    int getTotalInstructionsGenerated() const
    {
        return totalInstructionsGenerated;
    }
    int getTotalBasicBlocksGenerated() const
    {
        return totalBasicBlocksGenerated;
    }
    int getTotalFunctionsGenerated() const
    {
        return totalFunctionsGenerated;
    }

    // 调试接口
    void printStatistics() const;
    void validateGeneratedMIR() const;

private:
    // 模块级转换
    void lowerGlobalVariables(sysy::Module *irModule);
    void lowerFunctions(sysy::Module *irModule);

    // 函数级转换
    std::unique_ptr<MachineFunction> lowerFunction(sysy::Function *irFunc);
    void                             lowerBasicBlocks(sysy::Function *irFunc);
    void                             buildControlFlowGraph(sysy::Function *irFunc);

    // 基本块级转换
    void lowerInstructions(sysy::BasicBlock *irBB);

    // 指令级转换
    void lowerInstruction(sysy::Instruction *irInst);

    // 具体指令转换方法 - 修正为实际存在的类
    MachineOperand materializeImmediateIfNeeded(const MachineOperand &op, sysy::Value *origin);
    void lowerBinaryInst(sysy::Instruction *binInst);
    void lowerUnaryInst(sysy::Instruction *unInst);
    void lowerZextInst(sysy::ZextInst *zextInst);
    void lowerLoadInst(sysy::LoadInst *loadInst);
    void lowerStoreInst(sysy::StoreInst *storeInst);
    void lowerAllocaInst(sysy::AllocaInst *allocaInst);
    void lowerCallInst(sysy::CallInst *callInst);
    void lowerReturnInst(sysy::ReturnInst *retInst);
    // void lowerBranchInst(sysy::BranchInst *brInst);
    void lowerBranchInst(sysy::Instruction *brInst);
    void lowerGetElementPtrInst(sysy::GetElementPtrInst *gepInst);
    void lowerPhiInst(sysy::PhiInst *phiInst);

    // 辅助方法
    int            getOrCreateVirtualRegister(sysy::Value *val);
    MachineOperand createOperandFromValue(sysy::Value *val);
    MachineOperand createOperandFromValueAndDeglobalize(sysy::Value *val);
    // 添加缺少的方法声明
    MIR::MachineOperand getOrCreateOperand(sysy::Value *irValue);
    MachineBasicBlock  *getOrCreateBasicBlock(sysy::BasicBlock *irBB);

    // 类型和常量处理
    bool    isConstant(sysy::Value *val);
    int64_t getConstantValue(sysy::Value *val);
    float   getConstantFloatValue(sysy::Value *val);

    // 控制流处理
    void addControlFlowEdge(MachineBasicBlock *from, MachineBasicBlock *to);
    void finalizeControlFlowGraph();

    // Phi指令延迟处理
    void processPendingPhis();
    void clearPendingPhis();

    // 函数调用处理
    void setupFunctionParameters(sysy::Function *irFunc, MachineFunction *machineFunc);
    void handleFunctionCall(sysy::CallInst *callInst);
    void ensureStackParameterLoaded(sysy::Value *val);

    // 错误处理和验证
    void reportError(const std::string &message);
    void validateInstruction(sysy::Instruction *irInst);

    // 清理和重置
    void reset();

    // 禁用拷贝构造和赋值
    MIRBuilder(const MIRBuilder &) = delete;
    MIRBuilder &operator=(const MIRBuilder &) = delete;
};

} // namespace MIR

#endif // MIR_MIRBUILDER_H
