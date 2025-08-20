// MIR核心数据结构
#ifndef MIR_MIR_H
#define MIR_MIR_H

#include <iostream>
#include <memory>
#include <sstream>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <cassert> // 添加缺少的头文件
#include "Register.h"

namespace MIR
{

// 前向声明
class MachineModule;
class MachineFunction;
class MachineBasicBlock;
class MachineInstruction;
class MachineOperand;

// 统一使用一个枚举类型
enum class OperandType
{
    Invalid, // ✅ 添加无效类型
    Register,
    Immediate,
    FloatImmediate,
    BasicBlock, // 添加基本块类型
    MemoryAddress,
    BasicBlockLabel,
    GlobalSymbol
};

// 机器操作数
class MachineOperand
{
public:
    // 使用统一的类型别名，避免冲突
    using Type = OperandType;
    // 重载相等运算符
    bool operator==(const MachineOperand& other) const {
        if (this == &other) {
            return true;
        }
        if (type != other.type) {
            return false;
        }

        switch (type) {
            case OperandType::Register:
                return value.reg.id == other.value.reg.id && 
                       value.reg.regType == other.value.reg.regType;
            
            case OperandType::Immediate:
                return value.immediate == other.value.immediate;
            
            case OperandType::FloatImmediate:
                return value.floatImmediate == other.value.floatImmediate;
            
            case OperandType::MemoryAddress:
                return value.memory.baseReg == other.value.memory.baseReg &&
                       value.memory.Offset == other.value.memory.Offset;
            
            case OperandType::BasicBlock:
            case OperandType::BasicBlockLabel:
                return value.basicBlock == other.value.basicBlock;
            
            case OperandType::GlobalSymbol:
                return symbolName == other.symbolName;
            
            default:
                return false;
        }
    }

    // 重载不等运算符
    bool operator!=(const MachineOperand& other) const {
        return !(*this == other);
        }
private:
    OperandType type;
    VRegType    regType; // 添加寄存器类型成员

    union Value
    {
        struct
        {
            int      id;
            VRegType regType;
        } reg;

        int                physicalReg;
        int64_t            immediate;
        double             floatImmediate;
        MachineBasicBlock *basicBlock;
        void              *globalAddress;
        int                frameIndex;

        // 添加缺失的成员
        int virtualRegId; // 虚拟寄存器ID
        int physicalRegId; // 物理寄存器ID
        struct{
            int baseReg;
            int Offset; // 内存偏移
        } memory;
    } value;

    std::string        symbolName; // 符号名称
    MachineBasicBlock *targetBlock; // 目标基本块

public:
    // 构造函数
    MachineOperand();

    // 静态工厂方法
    static MachineOperand createRegister(int regId, VRegType type);
    static MachineOperand createImmediate(int64_t imm);
    static MachineOperand createFloatImmediate(int64_t imm);
    static MachineOperand createMemory(int offset,int baseReg=-1);
    static MachineOperand createLabel(MachineBasicBlock *block);
    static MachineOperand createSymbol(const std::string &name);
    // 添加创建基本块操作数的静态方法
    static MachineOperand createBasicBlock(MachineBasicBlock *bb);

    // 访问器
    OperandType getType() const
    {
        return type;
    }
    VRegType getRegType() const
    {
        return regType;
    }
    int                getRegister() const;
    int64_t            getImmediate() const;
    int                getMemoryOffset() const;
    int                getMemoryBaseReg() const;
    const std::string &getSymbolName() const
    {
        return symbolName;
    }
    MachineBasicBlock *getTargetBlock() const
    {
        return targetBlock;
    }
    // 添加获取基本块的方法
    MachineBasicBlock *getBasicBlock() const;

    // 工具方法
    bool isRegister() const;
    bool isAllocatedRegister() const;
    bool isImmediate() const;
    bool isMemory() const;
    
    // 添加全局变量辅助方法
    bool isGlobal() const {
        return type == OperandType::GlobalSymbol;
    }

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
    NEG,
    NEGS,   // 取负并设置标志位

    // 位运算
    AND,
    OR,
    XOR,

    // 位移运算
    SHL,    // 逻辑左移 (Shift Left)
    SHR,    // 逻辑右移 (Shift Right)
    SAR,    // 算术右移 (Shift Arithmetic Right)

    // 比较运算 - 整数比较
    CMP_EQ,   // 等于
    CMP_NE,   // 不等于
    CMP_LT,   // 小于
    CMP_GT,   // 大于
    CMP_LE,   // 小于等于
    CMP_GE,   // 大于等于

    // 比较运算 - 浮点比较
    FCMP_EQ,  // 浮点等于
    FCMP_NE,  // 浮点不等于
    FCMP_LT,  // 浮点小于
    FCMP_GT,  // 浮点大于
    FCMP_LE,  // 浮点小于等于
    FCMP_GE,  // 浮点大于等于

    // 数据移动
    MOVE,
    COPY,
    LOAD,
    STORE,
    FMOV,   // 浮点移动指令

    // 控制流
    JUMP,
    BRANCH,
    CALL,
    RETURN,

    // 类型转换
    FCVT,   // 整数转浮点 (替代 ITOF)
    FCVTZS, // 浮点转整数 (替代 FTOI)

    // 浮点特殊操作
    FABS,   // 浮点绝对值
    FNEG,   // 浮点取负

    // 特殊指令
    PHI,
    SELECT,
    ALLOCA,
    ADRP, //加载 页表值
    ADRPL, //add a,a,lo12:XXX（加载页内偏移量）

    // 条件传输指令
    CSNEG,  // 条件选择取负 (Conditional Select Negate)

    // 分支指令
    BRANCH_COND, // 条件分支
    BRANCH_EQ, // 相等分支
    BRANCH_NE, // 不等分支
    BRANCH_LT, // 小于分支
    BRANCH_GT, // 大于分支
    BRANCH_LE, // 小于等于分支
    BRANCH_GE, // 大于等于分支
};

union GlobalVar{
    int int32_t;
    float float_t;
    uint8_t bytes[4];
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

    // 判断操作数是否为定义操作数
    bool isDefOperand(size_t index) const {
        // 根据指令类型和操作数位置判断
        if (index == 0) {
            // 第一个操作数是定义，适用于大多数指令
            switch (opcode) {
                // 数据移动指令
                case MachineOpcode::MOVE:
                case MachineOpcode::COPY:
                case MachineOpcode::LOAD:
                case MachineOpcode::FMOV:
                
                // 算术运算指令
                case MachineOpcode::ADD:
                case MachineOpcode::SUB:
                case MachineOpcode::MUL:
                case MachineOpcode::DIV:
                case MachineOpcode::MOD:
                case MachineOpcode::NEG:

                // 位运算指令
                case MachineOpcode::AND:
                case MachineOpcode::OR:
                case MachineOpcode::XOR:
                
                // 浮点算术运算指令
                case MachineOpcode::FADD:
                case MachineOpcode::FSUB:
                case MachineOpcode::FMUL:
                case MachineOpcode::FDIV:
                
                // 浮点特殊操作
                case MachineOpcode::FABS:
                case MachineOpcode::FNEG:
                
                // 类型转换指令
                case MachineOpcode::FCVT:
                case MachineOpcode::FCVTZS:
                
                // 其他有目标寄存器的指令
                case MachineOpcode::PHI:
                case MachineOpcode::SELECT:
                case MachineOpcode::ALLOCA:
                case MachineOpcode::ADRP:
                case MachineOpcode::ADRPL:
                    return true;
                    
                default:
                    break;
            }
        } else if (index == 1 && opcode == MachineOpcode::STORE) {
            // STORE指令的第二个操作数是定义
            return true;
        }
        
        return false;
    }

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
    void                                                    addInstructionBeforeTerminator(std::unique_ptr<MachineInstruction> instr);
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

    // 函数属性
    std::vector<VRegType> parameterTypes;
    VRegType              returnType;
    bool                  isExternal;

    // 栈帧信息
    int                          stackFrameSize;
    std::unordered_map<int, int> spillSlots; // 虚拟寄存器到栈槽的映射

public:
    std::unordered_map<void*,int> irArgs;
    std::unordered_map<void*,int> stackParamIndex; // 栈参数索引映射

    // *** 新增：有序的参数虚拟寄存器映射表 ***
    std::vector<int> parameterVRegs;  // 按参数顺序存储对应的虚拟寄存器ID（只包含寄存器参数）

    // *** 新增：返回值虚拟寄存器映射表 ***
    std::vector<int> returnValueVRegs;  // 存储函数自身返回值虚拟寄存器ID（return语句）
    std::vector<std::pair<int, VRegType>> callReturnValueVRegs;  // 存储函数调用返回值虚拟寄存器ID及其类型

    // *** 新增：函数调用参数传递虚拟寄存器映射表（按函数调用分组） ***
    struct CallArgumentInfo {
        std::vector<int> argumentVRegs;  // 该函数调用的参数虚拟寄存器
    };
    std::vector<CallArgumentInfo> functionCalls;  // 按函数调用顺序存储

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
    int                                      getVirtualRegisterCount() const
    {
        return RegisterManager::getMIRRegisterCount() + RegisterManager::getMIRTempRegisterCount();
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
    VRegType getReturnType() const
    {
        return returnType;
    }
    void setReturnType(VRegType type)
    {
        returnType = type;
    }

    // *** 新增：参数虚拟寄存器管理函数 ***
    void addParameterVReg(int vreg) {
        parameterVRegs.push_back(vreg);
    }

    const std::vector<int>& getParameterVRegs() const {
        return parameterVRegs;
    }

    const std::vector<VRegType>& getParameterTypes() const {
        return parameterTypes;
    }

    // *** 新增：返回值虚拟寄存器管理函数 ***
    void addReturnValueVReg(int vreg) {
        returnValueVRegs.push_back(vreg);
    }

    const std::vector<int>& getReturnValueVRegs() const {
        return returnValueVRegs;
    }

    // *** 新增：函数调用返回值虚拟寄存器管理函数 ***
    void addCallReturnValueVReg(int vreg, VRegType type) {
        callReturnValueVRegs.push_back({vreg, type});
    }

    const std::vector<std::pair<int, VRegType>>& getCallReturnValueVRegs() const {
        return callReturnValueVRegs;
    }

    // *** 新增：函数调用参数传递虚拟寄存器管理函数（按函数调用分组） ***
    void addFunctionCall(const CallArgumentInfo& callInfo) {
        functionCalls.push_back(callInfo);
    }

    const std::vector<CallArgumentInfo>& getFunctionCalls() const {
        return functionCalls;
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
    VRegType             regType;
    bool                 isConstant;
    bool                 isArray;
    bool                 isftype; //1 for float ; 0 for int
    std::vector<GlobalVar> initialData;
    size_t               size;
    size_t               alignment;

public:
    MachineGlobalVariable(const std::string &name, VRegType type, size_t size = 0);

    const std::string &getName() const
    {
        return name;
    }
    VRegType getRegType() const
    {
        return regType;
    }
    void setConstant(bool constant)
    {
        isConstant = constant;
    }
    bool getConstant() const
    {
        return isConstant;
    }
    void setArray(bool array)
    {
        isArray = array;
    }
    void setftype(bool type)
    {
        isftype = type;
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

    void setInitialData(const std::vector<GlobalVar> &data)
    {
        initialData = data;
    }
    const std::vector<GlobalVar> &getInitialData() const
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

#endif // MIR_MIR_H
