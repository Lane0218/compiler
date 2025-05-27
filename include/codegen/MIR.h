// MIR核心数据结构
/*
#pragma once

#include <memory>
#include <string>
#include <vector>

namespace mir
{

class MachineOperand;
class MachineInstr;
class MachineBasicBlock;
class MachineFunction;
class MachineModule;

// 机器指令操作码
enum class MIROpcode
{
    MOV, // dst = src
    LOAD, // dst = [addr]
    STORE, // [addr] = src
    ADD,
    SUB,
    MUL,
    DIV,
    CMP, // cmp dst = lhs - rhs
    BR, // unconditional branch
    BREQ,
    BRNE,
    BRLT,
    BRGT,
    BRLE,
    BRGE,
    CALL,
    RET,
    // … 可根据架构扩展
};

// 机器指令操作数类型
enum class MIROperandKind
{
    VReg, // 虚拟寄存器
    PhysReg, // 物理寄存器（寄存器分配后）
    Imm, // 立即数
    Label // 跳转标签
};

// 机器指令操作数
class MachineOperand
{
public:
    MIROperandKind kind;
    int            reg; // VReg / PhysReg index
    int            imm; // 如果是立即数
    std::string    label; // 如果是跳转标签

    // 静态工厂方法
    static MachineOperand vreg(int id)
    {
        return { MIROperandKind::VReg, id, 0, "" };
    }
    static MachineOperand phys(int id)
    {
        return { MIROperandKind::PhysReg, id, 0, "" };
    }
    static MachineOperand imm(int val)
    {
        return { MIROperandKind::Imm, 0, val, "" };
    }
    static MachineOperand lbl(const std::string &l)
    {
        return { MIROperandKind::Label, 0, 0, l };
    }

    // 构造函数
    MachineOperand(MIROperandKind k, int r, int i, const std::string &l)
        : kind(k)
        , reg(r)
        , imm(i)
        , label(l)
    {
    }
};

// 机器指令
class MachineInstr
{
public:
    MIROpcode                   opcode;
    std::vector<MachineOperand> operands;

    MachineInstr(MIROpcode op, std::vector<MachineOperand> ops)
        : opcode(op)
        , operands(std::move(ops))
    {
    }
};

// 机器基本块
class MachineBasicBlock
{
public:
    std::string                                label; // eg. ".L0", ".L1"
    std::vector<std::unique_ptr<MachineInstr>> instructions;
    MachineFunction                           *parent;

    MachineBasicBlock(const std::string &l, MachineFunction *p)
        : label(l)
        , parent(p)
    {
    }

    void addInstruction(std::unique_ptr<MachineInstr> inst)
    {
        instructions.push_back(std::move(inst));
    }
};

// 机器函数
class MachineFunction
{
public:
    std::string                                     name;
    std::vector<std::unique_ptr<MachineBasicBlock>> blocks;
    MachineModule                                  *parent;
    int                                             nextVirtualRegId;

    MachineFunction(const std::string &n, MachineModule *p)
        : name(n)
        , parent(p)
        , nextVirtualRegId(0)
    {
    }

    int newVReg()
    {
        return nextVirtualRegId++;
    }

    MachineBasicBlock *addBasicBlock(const std::string &label)
    {
        auto block = std::make_unique<MachineBasicBlock>(label, this);
        auto ptr = block.get();
        blocks.push_back(std::move(block));
        return ptr;
    }
};

// 机器模块
class MachineModule
{
public:
    std::vector<std::unique_ptr<MachineFunction>> functions;

    MachineFunction *addFunction(const std::string &name)
    {
        auto func = std::make_unique<MachineFunction>(name, this);
        auto ptr = func.get();
        functions.push_back(std::move(func));
        return ptr;
    }
};

} // namespace mir

*/

#ifndef CODEGEN_MIR_H
#define CODEGEN_MIR_H

#include <iostream>
#include <memory>
#include <sstream>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace MIR
{

// 前向声明
class MachineModule;
class MachineFunction;
class MachineBasicBlock;
class MachineInstruction;
class MachineOperand;

// 虚拟寄存器类型
enum class VRegType
{
    Integer, // 整数寄存器
    Float, // 浮点寄存器
    Pointer // 指针寄存器
};

// 操作数类型
enum class OperandType
{
    VirtualRegister, // 虚拟寄存器
    PhysicalRegister, // 物理寄存器
    Immediate, // 立即数
    MemoryAddress, // 内存地址
    BasicBlockLabel, // 基本块标签
    GlobalSymbol // 全局符号
};

// 机器操作数
class MachineOperand
{
private:
    OperandType type;
    VRegType    regType;

    union
    {
        int     virtualRegId; // 虚拟寄存器ID
        int     physicalRegId; // 物理寄存器ID
        int64_t immediate; // 立即数值
        int     memoryOffset; // 内存偏移
    } value;

    std::string        symbolName; // 符号名称
    MachineBasicBlock *targetBlock; // 目标基本块

public:
    // 构造函数
    MachineOperand();

    // 静态工厂方法
    static MachineOperand createVReg(int regId, VRegType type);
    static MachineOperand createPhysReg(int regId, VRegType type);
    static MachineOperand createImmediate(int64_t imm);
    static MachineOperand createMemory(int offset);
    static MachineOperand createLabel(MachineBasicBlock *block);
    static MachineOperand createSymbol(const std::string &name);

    // 访问器
    OperandType getType() const
    {
        return type;
    }
    VRegType getRegType() const
    {
        return regType;
    }
    int                getVirtualReg() const;
    int                getPhysicalReg() const;
    int64_t            getImmediate() const;
    int                getMemoryOffset() const;
    const std::string &getSymbolName() const
    {
        return symbolName;
    }
    MachineBasicBlock *getTargetBlock() const
    {
        return targetBlock;
    }

    // 工具方法
    bool isRegister() const;
    bool isVirtualRegister() const;
    bool isPhysicalRegister() const;
    bool isImmediate() const;
    bool isMemory() const;
    bool isLabel() const;
    bool isSymbol() const;

    std::string toString() const;

    // 拷贝和赋值
    MachineOperand(const MachineOperand &other);
    MachineOperand &operator=(const MachineOperand &other);
};

// 机器指令操作码（通用）
enum class MachineOpcode
{
    // 算术运算
    ADD,
    SUB,
    MUL,
    DIV,
    MOD,
    FADD,
    FSUB,
    FMUL,
    FDIV,

    // 逻辑运算
    AND,
    OR,
    XOR,
    NOT,
    SHL,
    SHR,

    // 比较运算
    CMP,
    FCMP,

    // 数据移动
    MOVE,
    COPY,
    LOAD,
    STORE,

    // 控制流
    JUMP,
    BRANCH,
    CALL,
    RETURN,

    // 类型转换
    ITOF,
    FTOI,
    SEXT,
    ZEXT,
    TRUNC,

    // 特殊指令
    PHI,
    SELECT,
    ALLOCA,

    // 条件分支
    BRANCH_EQ,
    BRANCH_NE,
    BRANCH_LT,
    BRANCH_LE,
    BRANCH_GT,
    BRANCH_GE
};

// 机器指令
class MachineInstruction
{
private:
    MachineOpcode               opcode;
    std::vector<MachineOperand> operands;
    MachineBasicBlock          *parent;
    std::string                 comment; // 调试注释

    // 指令属性
    bool isTerminator; // 是否为终结指令
    bool hasSideEffect; // 是否有副作用
    bool isCommutative; // 是否可交换

public:
    MachineInstruction(MachineOpcode op);
    ~MachineInstruction() = default;

    // 操作数管理
    void                               addOperand(const MachineOperand &operand);
    void                               setOperand(size_t index, const MachineOperand &operand);
    const std::vector<MachineOperand> &getOperands() const
    {
        return operands;
    }
    MachineOperand &getOperand(size_t index)
    {
        return operands[index];
    }
    const MachineOperand &getOperand(size_t index) const
    {
        return operands[index];
    }
    size_t getNumOperands() const
    {
        return operands.size();
    }

    // 基本信息
    MachineOpcode getOpcode() const
    {
        return opcode;
    }
    void setParent(MachineBasicBlock *bb)
    {
        parent = bb;
    }
    MachineBasicBlock *getParent() const
    {
        return parent;
    }

    // 属性设置
    void setTerminator(bool term)
    {
        isTerminator = term;
    }
    void setSideEffect(bool effect)
    {
        hasSideEffect = effect;
    }
    void setCommutative(bool comm)
    {
        isCommutative = comm;
    }

    bool getTerminator() const
    {
        return isTerminator;
    }
    bool getSideEffect() const
    {
        return hasSideEffect;
    }
    bool getCommutative() const
    {
        return isCommutative;
    }

    // 调试
    void setComment(const std::string &c)
    {
        comment = c;
    }
    const std::string &getComment() const
    {
        return comment;
    }

    std::string toString() const;
    std::string getOpcodeName() const;

    // 禁用拷贝构造和赋值
    MachineInstruction(const MachineInstruction &) = delete;
    MachineInstruction &operator=(const MachineInstruction &) = delete;
};

// 机器基本块
class MachineBasicBlock
{
private:
    std::string                                      name;
    std::vector<std::unique_ptr<MachineInstruction>> instructions;
    MachineFunction                                 *parent;

    // 控制流图
    std::vector<MachineBasicBlock *> predecessors;
    std::vector<MachineBasicBlock *> successors;

    // 活跃性分析相关
    std::unordered_set<int> liveIn; // 块入口活跃变量
    std::unordered_set<int> liveOut; // 块出口活跃变量
    std::unordered_set<int> def; // 块内定义的变量
    std::unordered_set<int> use; // 块内使用的变量

public:
    MachineBasicBlock(const std::string &name);
    ~MachineBasicBlock() = default;

    // 指令管理
    void                                                    addInstruction(std::unique_ptr<MachineInstruction> instr);
    void                                                    insertInstruction(size_t pos, std::unique_ptr<MachineInstruction> instr);
    void                                                    removeInstruction(size_t pos);
    const std::vector<std::unique_ptr<MachineInstruction>> &getInstructions() const;
    std::vector<std::unique_ptr<MachineInstruction>>       &getInstructions();
    size_t                                                  getInstructionCount() const
    {
        return instructions.size();
    }

    // 基本信息
    const std::string &getName() const
    {
        return name;
    }
    void setParent(MachineFunction *func)
    {
        parent = func;
    }
    MachineFunction *getParent() const
    {
        return parent;
    }

    // 控制流
    void                                    addPredecessor(MachineBasicBlock *pred);
    void                                    addSuccessor(MachineBasicBlock *succ);
    void                                    removePredecessor(MachineBasicBlock *pred);
    void                                    removeSuccessor(MachineBasicBlock *succ);
    const std::vector<MachineBasicBlock *> &getPredecessors() const
    {
        return predecessors;
    }
    const std::vector<MachineBasicBlock *> &getSuccessors() const
    {
        return successors;
    }

    // 活跃性分析
    const std::unordered_set<int> &getLiveIn() const
    {
        return liveIn;
    }
    const std::unordered_set<int> &getLiveOut() const
    {
        return liveOut;
    }
    const std::unordered_set<int> &getDef() const
    {
        return def;
    }
    const std::unordered_set<int> &getUse() const
    {
        return use;
    }
    void setLiveIn(const std::unordered_set<int> &live)
    {
        liveIn = live;
    }
    void setLiveOut(const std::unordered_set<int> &live)
    {
        liveOut = live;
    }
    void setDef(const std::unordered_set<int> &d)
    {
        def = d;
    }
    void setUse(const std::unordered_set<int> &u)
    {
        use = u;
    }

    bool empty() const
    {
        return instructions.empty();
    }
    std::string toString() const;

    // 禁用拷贝构造和赋值
    MachineBasicBlock(const MachineBasicBlock &) = delete;
    MachineBasicBlock &operator=(const MachineBasicBlock &) = delete;
};

// 机器函数
class MachineFunction
{
private:
    std::string                                     name;
    std::vector<std::unique_ptr<MachineBasicBlock>> basicBlocks;
    MachineModule                                  *parent;

    // 虚拟寄存器管理
    int                               nextVirtualRegId;
    std::unordered_map<int, VRegType> virtualRegTypes;

    // 函数属性
    std::vector<VRegType> parameterTypes;
    VRegType              returnType;
    bool                  isExternal;

    // 栈帧信息
    int                          stackFrameSize;
    std::unordered_map<int, int> spillSlots; // 虚拟寄存器到栈槽的映射

public:
    MachineFunction(const std::string &name);
    ~MachineFunction() = default;

    // 基本块管理
    void                                                   addBasicBlock(std::unique_ptr<MachineBasicBlock> block);
    const std::vector<std::unique_ptr<MachineBasicBlock>> &getBasicBlocks() const;
    std::vector<std::unique_ptr<MachineBasicBlock>>       &getBasicBlocks();
    MachineBasicBlock                                     *getBasicBlock(const std::string &name);
    size_t                                                 getBasicBlockCount() const
    {
        return basicBlocks.size();
    }

    // 虚拟寄存器管理
    int                                      createVirtualRegister(VRegType type);
    VRegType                                 getVirtualRegisterType(int regId) const;
    const std::unordered_map<int, VRegType> &getVirtualRegisters() const;
    int                                      getVirtualRegisterCount() const
    {
        return nextVirtualRegId;
    }

    // 基本信息
    const std::string &getName() const
    {
        return name;
    }
    void setParent(MachineModule *module)
    {
        parent = module;
    }
    MachineModule *getParent() const
    {
        return parent;
    }

    // 函数签名
    void addParameterType(VRegType type)
    {
        parameterTypes.push_back(type);
    }
    void setReturnType(VRegType type)
    {
        returnType = type;
    }
    const std::vector<VRegType> &getParameterTypes() const
    {
        return parameterTypes;
    }
    VRegType getReturnType() const
    {
        return returnType;
    }

    void setExternal(bool ext)
    {
        isExternal = ext;
    }
    bool getExternal() const
    {
        return isExternal;
    }

    // 栈帧管理
    void setStackFrameSize(int size)
    {
        stackFrameSize = size;
    }
    int getStackFrameSize() const
    {
        return stackFrameSize;
    }
    void setSpillSlot(int vreg, int slot)
    {
        spillSlots[vreg] = slot;
    }
    int getSpillSlot(int vreg) const;

    // 统计信息
    size_t getInstructionCount() const;

    std::string toString() const;

    // 禁用拷贝构造和赋值
    MachineFunction(const MachineFunction &) = delete;
    MachineFunction &operator=(const MachineFunction &) = delete;
};

// 全局变量
class MachineGlobalVariable
{
private:
    std::string          name;
    VRegType             type;
    bool                 isConstant;
    std::vector<uint8_t> initialData;
    size_t               size;
    size_t               alignment;

public:
    MachineGlobalVariable(const std::string &name, VRegType type, size_t size = 0);

    const std::string &getName() const
    {
        return name;
    }
    VRegType getType() const
    {
        return type;
    }
    void setConstant(bool constant)
    {
        isConstant = constant;
    }
    bool getConstant() const
    {
        return isConstant;
    }

    void setSize(size_t s)
    {
        size = s;
    }
    size_t getSize() const
    {
        return size;
    }
    void setAlignment(size_t align)
    {
        alignment = align;
    }
    size_t getAlignment() const
    {
        return alignment;
    }

    void setInitialData(const std::vector<uint8_t> &data)
    {
        initialData = data;
    }
    const std::vector<uint8_t> &getInitialData() const
    {
        return initialData;
    }

    std::string toString() const;
};

// 机器模块
class MachineModule
{
private:
    std::string                                         name;
    std::vector<std::unique_ptr<MachineFunction>>       functions;
    std::vector<std::unique_ptr<MachineGlobalVariable>> globalVariables;

public:
    MachineModule(const std::string &name);
    ~MachineModule() = default;

    // 函数管理
    void                                                 addFunction(std::unique_ptr<MachineFunction> function);
    const std::vector<std::unique_ptr<MachineFunction>> &getFunctions() const;
    std::vector<std::unique_ptr<MachineFunction>>       &getFunctions();
    MachineFunction                                     *getFunction(const std::string &name);
    size_t                                               getFunctionCount() const
    {
        return functions.size();
    }

    // 全局变量管理
    void                                                       addGlobalVariable(std::unique_ptr<MachineGlobalVariable> globalVar);
    const std::vector<std::unique_ptr<MachineGlobalVariable>> &getGlobalVariables() const;
    std::vector<std::unique_ptr<MachineGlobalVariable>>       &getGlobalVariables();
    MachineGlobalVariable                                     *getGlobalVariable(const std::string &name);
    size_t                                                     getGlobalVariableCount() const
    {
        return globalVariables.size();
    }

    const std::string &getName() const
    {
        return name;
    }
    std::string toString() const;

    // 统计信息
    size_t getTotalInstructionCount() const;
    size_t getTotalBasicBlockCount() const;
    size_t getTotalVirtualRegisterCount() const;

    // 禁用拷贝构造和赋值
    MachineModule(const MachineModule &) = delete;
    MachineModule &operator=(const MachineModule &) = delete;
};

// 工具函数
std::string vregTypeToString(VRegType type);
std::string operandTypeToString(OperandType type);
std::string opcodeToString(MachineOpcode opcode);

} // namespace MIR

#endif // CODEGEN_MIR_H
