// MIR核心数据结构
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
