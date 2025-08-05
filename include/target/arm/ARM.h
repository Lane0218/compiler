/**
 * @file ARM.h
 * @brief ARM后端核心数据结构定义
 * 
 * 本文件定义了ARM后端的核心数据结构，包括ARM模块、函数、基本块和全局变量等。
 * 这些数据结构构成了ARM代码生成的基础，为指令选择、寄存器分配和代码生成提供了
 * 必要的数据表示。主要包含以下关键类：
 * - ARMModule：表示完整的ARM编译单元
 * - ARMFunction：表示ARM函数
 * - ARMBasicBlock：表示ARM基本块
 * - ARMGlobalVariable：表示ARM全局变量
 * 
 * 这些类与MIR中的对应类相似，但包含了ARM特定的信息和功能。
 */

// ARM instruction representation
#ifndef ARM_ARM_H
#define ARM_ARM_H

#include "ARMInstructionSet.h"
#include "ARMRegisterInfo.h"
#include "ARMInstruction.h"
#include "Debug.h" // 添加Debug头文件
#include "Register.h"
#include <iostream>
#include <memory>
#include <sstream>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <queue>
#include <set>

// 前向声明ARMInstruction.h中的类
namespace Target {
namespace ARM {
class ARMInstruction;
class ARMOperand;
}
}

// 定义我们自己的类，使用不同的名称
namespace Target {
namespace ARM {

// Forward declarations
class ARMModule;
class ARMFunction;
class ARMBasicBlock;

// ARM Basic Block class
class ARMBasicBlock {
private:
    std::string name;
    ARMFunction* parent;
    
    // Control flow graph
    std::vector<ARMBasicBlock*> predecessors;
    std::vector<ARMBasicBlock*> successors;
    
public:
    std::vector<std::unique_ptr<ARMInstruction>> instructions;
    ARMBasicBlock(const std::string& name);
    ~ARMBasicBlock() = default;
    
    // Instruction management
    void addInstruction(std::unique_ptr<ARMInstruction> instr);
    void insertInstruction(size_t pos, std::unique_ptr<ARMInstruction> instr);
    void removeInstruction(size_t pos);
    const std::vector<std::unique_ptr<ARMInstruction>>& getInstructions() const { return instructions; }
    std::vector<std::unique_ptr<ARMInstruction>>& getInstructions() { return instructions; }
    size_t getInstructionCount() const { return instructions.size(); }
    
    // Basic information
    const std::string& getName() const { return name; }
    void setParent(ARMFunction* func) { parent = func; }
    ARMFunction* getParent() const { return parent; }
    
    // Control flow
    void addPredecessor(ARMBasicBlock* pred);
    void addSuccessor(ARMBasicBlock* succ);
    void removePredecessor(ARMBasicBlock* pred);
    void removeSuccessor(ARMBasicBlock* succ);
    const std::vector<ARMBasicBlock*>& getPredecessors() const { return predecessors; }
    const std::vector<ARMBasicBlock*>& getSuccessors() const { return successors; }
    
    // 特殊位置指令插入
    void insertInstAfterPrologue(std::unique_ptr<ARMInstruction> instr);
    void insertInstBeforeTerminator(std::unique_ptr<ARMInstruction> instr);
    void insertInstBefore(std::vector<std::unique_ptr<ARMInstruction>>::iterator pos, 
                         std::unique_ptr<ARMInstruction> instr);
    void insertInstAfter(std::vector<std::unique_ptr<ARMInstruction>>::iterator pos, 
                         std::unique_ptr<ARMInstruction> instr);
    
    bool empty() const { return instructions.empty(); }
    
    // No copy constructor or assignment
    ARMBasicBlock(const ARMBasicBlock&) = delete;
    ARMBasicBlock& operator=(const ARMBasicBlock&) = delete;
};

// ARM Function class
class ARMFunction {
private:
    std::string name;
    std::vector<std::unique_ptr<ARMBasicBlock>> basicBlocks;
    ARMModule* parent;
    
    // Function attributes
    bool isExternal;
    
    // Callee-saved 区域信息
    int calleeSavedAreaOffset = 0;  // 相对 FP（x29）的偏移
    int calleeSavedAreaSize   = 0;  // 字节数

    // Caller-saved 区域信息
    int callerSavedAreaOffset = 0;  // 相对 FP（x29）的偏移
    int callerSavedAreaSize   = 0;  // 字节数

    // Spill slot 区域信息
    int spillAreaOffset = 0;  // 相对 FP 的偏移
    int spillAreaSize   = 0;  // 字节数

    // 局部变量区域信息
    int localVarAreaOffset = 0;  // 相对 FP 的偏移
    int localVarAreaSize   = 0;  // 字节数

    // Stack frame information
    int stackFrameSize;
    std::unordered_map<int, int> spillSlots; // Virtual register to stack slot mapping

    struct FrameIndexInfo {
        int vreg;     // 对应的虚拟寄存器
        int size;     // 栈槽大小
        int offset;   // 栈偏移（RA 后计算）
    };

    std::vector<FrameIndexInfo> frameIndices;
    std::unordered_map<int, int> vregToFrameIndex; // vreg → frameIndex
public:
    int currentStackSize;
    int argsNum;
    std::set<int> spilledRegs;
    std::set<int> usedCallersaved;  // 使用物理寄存器ID
    std::set<int> usedCalleesaved;  // 使用物理寄存器ID
    ARMFunction(const std::string& name);
    ~ARMFunction() = default;
    
    // Basic block management
    void addBasicBlock(std::unique_ptr<ARMBasicBlock> block);
    const std::vector<std::unique_ptr<ARMBasicBlock>>& getBasicBlocks() const { return basicBlocks; }
    std::vector<std::unique_ptr<ARMBasicBlock>>& getBasicBlocks() { return basicBlocks; }
    ARMBasicBlock* getBasicBlock(const std::string& name);
    size_t getBasicBlockCount() const { return basicBlocks.size(); }
    
    // Basic information
    const std::string& getName() const { return name; }
    void setParent(ARMModule* module) { parent = module; }
    ARMModule* getParent() const { return parent; }
    
    void setExternal(bool ext) { isExternal = ext; }
    bool getExternal() const { return isExternal; }
    
    // Stack frame management
    void setStackFrameSize(int size) { stackFrameSize = size; }
    int getStackFrameSize() const { return stackFrameSize; }
    void setSpillSlot(int vreg, int slot) { spillSlots[vreg] = slot; }
    int getSpillSlot(int vreg) const;

    // Callee-saved area management
    void setCalleeSavedAreaOffset(int offset) { calleeSavedAreaOffset = offset; }
    int getCalleeSavedAreaOffset() const { return calleeSavedAreaOffset; }
    void setCalleeSavedAreaSize(int size) { calleeSavedAreaSize = size; }
    int getCalleeSavedAreaSize() const { return calleeSavedAreaSize; }

    // Caller-saved area management
    void setCallerSavedAreaOffset(int offset) { callerSavedAreaOffset = offset; }
    int getCallerSavedAreaOffset() const { return callerSavedAreaOffset; }
    void setCallerSavedAreaSize(int size) { callerSavedAreaSize = size; }
    int getCallerSavedAreaSize() const { return callerSavedAreaSize; }

    // Spill area management
    void setSpillAreaOffset(int offset) { spillAreaOffset = offset; }
    int getSpillAreaOffset() const { return spillAreaOffset; }
    void setSpillAreaSize(int size) { spillAreaSize = size; }
    int getSpillAreaSize() const { return spillAreaSize; }

    // Local variable area management
    void setLocalVarAreaOffset(int offset) { localVarAreaOffset = offset; }
    int getLocalVarAreaOffset() const { return localVarAreaOffset; }
    void setLocalVarAreaSize(int size) { localVarAreaSize = size; }
    int getLocalVarAreaSize() const { return localVarAreaSize; }
    
    // 虚拟寄存器管理
    int getNextVirtualRegister() const { return 200; } // 暂时固定值，后续扩展
    
    // Statistics
    size_t getInstructionCount() const;

    // 创建一个 FrameIndex（alloca 的时候用）
    int createFrameIndex(int vreg, int size) {
        frameIndices.push_back({vreg, size, INT32_MIN});
        vregToFrameIndex[vreg] = (int)frameIndices.size() - 1;
        return (int)frameIndices.size() - 1;
    }

    // 设置 FrameIndex 偏移（stack layout 后用）
    void setFrameIndexOffset(int fi, int offset) {
        frameIndices[fi].offset = offset;
    }

    // 获取 FrameIndex 偏移
    int getFrameIndexOffset(int fi) const {
        return frameIndices[fi].offset;
    }

    // 获取 FrameIndex 大小
    int getFrameIndexSize(int fi) const {
        return frameIndices[fi].size;
    }

    int getNumFrameIndices() const {
        return (int)frameIndices.size();
    }

    // 获取FrameIndex对应的vreg
    int getVRegForFrameIndex(int fi) const {
        return frameIndices[fi].vreg;
    }

    bool isAllocaVReg(int vreg) const {
        return vregToFrameIndex.find(vreg) != vregToFrameIndex.end();
    }

    int getFrameIndexForVReg(int vreg) const {
        auto it = vregToFrameIndex.find(vreg);
        if (it != vregToFrameIndex.end())
            return it->second;
        return -1;
    }

    int getFrameIndexOrder(int fi) const {
        // 简化实现：返回frameIndex本身作为顺序
        return fi;
    }
    
    // No copy constructor or assignment
    ARMFunction(const ARMFunction&) = delete;
    ARMFunction& operator=(const ARMFunction&) = delete;
};

// ARM Global Variable class
class ARMGlobalVariable {
private:
    std::string name;
    size_t size;
    size_t alignment;
    bool isConstant;
    RegisterType regType;  // 添加类型字段
    std::vector<uint8_t> initialData;

public:
    ARMGlobalVariable(const std::string& name, size_t size, RegisterType type);
    ~ARMGlobalVariable() = default;

    // Basic information
    const std::string& getName() const { return name; }

    // Type information
    RegisterType getRegType() const { return regType; }
    void setRegType(RegisterType type) { regType = type; }
    
    void setConstant(bool constant) { isConstant = constant; }
    bool getConstant() const { return isConstant; }
    
    void setSize(size_t s) { size = s; }
    size_t getSize() const { return size; }
    
    void setAlignment(size_t align) { alignment = align; }
    size_t getAlignment() const { return alignment; }
    
    void setInitialData(const std::vector<MIR::GlobalVar>& data) 
    { 
        for(int i=0;i<data.size();++i)
        {
            initialData.push_back(data[i].bytes[0]);
            initialData.push_back(data[i].bytes[1]);
            initialData.push_back(data[i].bytes[2]);
            initialData.push_back(data[i].bytes[3]);
        };
    }
    const std::vector<uint8_t>& getInitialData() const { return initialData; }
    
    // No copy constructor or assignment
    ARMGlobalVariable(const ARMGlobalVariable&) = delete;
    ARMGlobalVariable& operator=(const ARMGlobalVariable&) = delete;
};

// ARM Module class - represents the entire compilation unit
class ARMModule {
private:
    std::string name;
    std::vector<std::unique_ptr<ARMFunction>> functions;
    std::vector<std::unique_ptr<ARMGlobalVariable>> globalVariables;
    
    // 栈变量分配信息 - 为了在寄存器分配之后进行栈布局
    struct VarAllocation {
        int regNum;      // 寄存器编号，如19, 20
        int size;        // 变量大小（字节）
        int offset;      // 相对于FP的偏移量（由栈布局计算）
    };
    
    // 寄存器宽度不匹配统计
    struct RegisterWidthStats {
        int totalChecks;        // 总共执行的寄存器宽度检查次数
        int mismatchCount;      // 检测到的宽度不匹配次数
        int fixedCount;         // 成功修复的不匹配次数
        
        RegisterWidthStats() : totalChecks(0), mismatchCount(0), fixedCount(0) {}
    };
    
    // 溢出寄存器信息
    std::unordered_map<ARMFunction*, std::unordered_map<int, int>> spilledRegs; // vreg -> offset
    
    // 寄存器宽度统计信息
    RegisterWidthStats regWidthStats;

public:
    ARMModule(const std::string& name);
    ~ARMModule() = default;
    
    // Function management
    void addFunction(std::unique_ptr<ARMFunction> function);
    const std::vector<std::unique_ptr<ARMFunction>>& getFunctions() const { return functions; }
    std::vector<std::unique_ptr<ARMFunction>>& getFunctions() { return functions; }
    ARMFunction* getFunction(const std::string& name);
    size_t getFunctionCount() const { return functions.size(); }
    
    // Global variable management
    void addGlobalVariable(std::unique_ptr<ARMGlobalVariable> globalVar);
    const std::vector<std::unique_ptr<ARMGlobalVariable>>& getGlobalVariables() const { return globalVariables; }
    std::vector<std::unique_ptr<ARMGlobalVariable>>& getGlobalVariables() { return globalVariables; }
    ARMGlobalVariable* getGlobalVariable(const std::string& name);
    size_t getGlobalVariableCount() const { return globalVariables.size(); }
    
    // Basic information
    const std::string& getName() const { return name; }
    
    // 栈变量分配管理
    void recordSpilledReg(ARMFunction* func, int vreg, int size);
    void ReplaceAllocas(ARMFunction* func);
    void calculateStackLayout(ARMFunction* func);
    ARMOperand getAllocaBaseOperand(ARMFunction* func, const ARMOperand& vregOp);
    void resolveFrameIndices(ARMFunction* func);
    void resolveSpillSlots(ARMFunction* func);
    void handleLargeOffsetSpillInstruction(ARMInstruction* inst, ARMFunction* func,
                                          std::vector<std::unique_ptr<ARMInstruction>>& newInstructions);

    void addCallerSaved(ARMFunction* func);
    int estimateFrameIndexOffset(ARMFunction* func, int frameIndex);
    int computeStackLayout(ARMFunction* func, bool includeSpills);

    // 大立即数加载 - 返回指令序列和目标寄存器操作数
    std::pair<std::vector<std::unique_ptr<ARMInstruction>>, std::shared_ptr<ARMOperand>>
    loadLargeImmediate(int64_t imm, int destReg, ARMRegType regType = ARMRegType::POINTER);
    
    // 寄存器宽度管理
    void recordRegWidthCheck() { regWidthStats.totalChecks++; }
    void recordRegWidthMismatch() { regWidthStats.mismatchCount++; }
    void recordRegWidthFixed() { regWidthStats.fixedCount++; }
    const RegisterWidthStats& getRegWidthStats() const { return regWidthStats; }
    void printRegWidthStats() const {
        Utils::Debug::info("寄存器宽度检查统计: 总检查次数=" + std::to_string(regWidthStats.totalChecks) + 
                         ", 发现不匹配=" + std::to_string(regWidthStats.mismatchCount) + 
                         ", 已修复=" + std::to_string(regWidthStats.fixedCount));
    }
    
    // No copy constructor or assignment
    ARMModule(const ARMModule&) = delete;
    ARMModule& operator=(const ARMModule&) = delete;
};

} // namespace ARM
} // namespace Target

#endif // ARM_ARM_H 