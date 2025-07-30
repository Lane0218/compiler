// MIR核心数据结构
#include "MIR.h"
#include "Debug.h"
#include <algorithm>
#include <cassert>

namespace MIR
{

// ============================================================================
// MachineOperand 实现
// ============================================================================

// 构造函数
MachineOperand::MachineOperand()
    : type(OperandType::Immediate)
    , regType(VRegType::Integer)
{
    value.immediate = 0;
}

// 拷贝构造函数
MachineOperand::MachineOperand(const MachineOperand &other)
    : type(other.type)
    , regType(other.regType)
    , value(other.value)
{
    symbolName=other.getSymbolName();
}

// 赋值操作符
MachineOperand &MachineOperand::operator=(const MachineOperand &other)
{
    if (this != &other)
    {
        type = other.type;
        regType = other.regType;
        value = other.value;
        symbolName=other.getSymbolName();
    }
    return *this;
}

MachineOperand MachineOperand::createVReg(int regId, VRegType regType)
{
    MachineOperand operand;
    operand.type = OperandType::VirtualRegister;
    operand.regType = regType;
    operand.value.virtualRegId = regId;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建虚拟寄存器操作数: " + VRegPrinter::formatVReg(regId) + " (" + vregTypeToString(regType) + ")");
    return operand;
}

MachineOperand MachineOperand::createPhysReg(int regId, VRegType regType)
{
    MachineOperand operand;
    operand.type = OperandType::PhysicalRegister;
    operand.regType = regType;
    operand.value.physicalRegId = regId;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建物理寄存器操作数: r" + std::to_string(regId) + " (" + vregTypeToString(regType) + ")");
    return operand;
}

MachineOperand MachineOperand::createImmediate(int64_t imm)
{
    MachineOperand operand;
    operand.type = OperandType::Immediate;
    operand.regType = VRegType::Integer;
    operand.value.immediate = imm;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建立即数操作数: #" + std::to_string(imm));
    return operand;
}

MachineOperand MachineOperand::createFloatImmediate(int64_t imm)
{
    MachineOperand operand;
    operand.type = OperandType::FloatImmediate;
    operand.regType = VRegType::Float;
    operand.value.immediate = imm;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建浮点立即数操作数: #" + std::to_string(imm));
    return operand;
}

MachineOperand MachineOperand::createMemory(int offset,int baseReg)
{
    MachineOperand operand;
    operand.type = OperandType::MemoryAddress;
    operand.regType = VRegType::Pointer;
    operand.value.memory.Offset = offset;
    if(baseReg==32)
        baseReg-=1;
    operand.value.memory.baseReg=baseReg;


    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建内存操作数: [" + std::to_string(offset) + "]");
    return operand;
}

MachineOperand MachineOperand::createLabel(MachineBasicBlock *block)
{
    MachineOperand operand;
    operand.type = OperandType::BasicBlockLabel;
    operand.regType = VRegType::Pointer;
    operand.value.basicBlock = block;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建标签操作数: " + (block ? block->getName() : "null"));
    return operand;
}

MachineOperand MachineOperand::createSymbol(const std::string &name)
{
    MachineOperand operand;
    operand.type = OperandType::GlobalSymbol;
    operand.regType = VRegType::Pointer;
    // 注意：这里需要处理字符串存储
    operand.symbolName=name.c_str();

    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "创建符号操作数: " + operand.symbolName);
    return operand;
}

MachineOperand MachineOperand::createBasicBlock(MachineBasicBlock *bb)
{
    MachineOperand operand;
    operand.type = OperandType::BasicBlock;
    operand.regType = VRegType::Pointer;
    operand.value.basicBlock = bb;

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建基本块操作数: " + (bb ? bb->getName() : "null"));
    return operand;
}

// 访问方法
int MachineOperand::getVirtualReg() const
{
    assert(type == OperandType::VirtualRegister);
    return value.virtualRegId;
}

int MachineOperand::getPhysicalReg() const
{
    assert(type == OperandType::PhysicalRegister);
    return value.physicalRegId;
}

int64_t MachineOperand::getImmediate() const
{
    assert(type == OperandType::Immediate || type == OperandType::FloatImmediate);
    return value.immediate;
}

int MachineOperand::getMemoryOffset() const
{
    assert(type == OperandType::MemoryAddress);
    return value.memory.Offset;
}

int MachineOperand::getMemoryBaseReg() const
{
    assert(type == OperandType::MemoryAddress);
    return value.memory.baseReg;
}

MachineBasicBlock *MachineOperand::getBasicBlock() const
{
    assert(type == OperandType::BasicBlock || type == OperandType::BasicBlockLabel);
    return value.basicBlock;
}

// 类型检查方法
bool MachineOperand::isRegister() const
{
    return type == OperandType::VirtualRegister || type == OperandType::PhysicalRegister;
}

bool MachineOperand::isVirtualRegister() const
{
    return type == OperandType::VirtualRegister;
}

bool MachineOperand::isPhysicalRegister() const
{
    return type == OperandType::PhysicalRegister;
}

bool MachineOperand::isImmediate() const
{
    return type == OperandType::Immediate || type == OperandType::FloatImmediate;
}

bool MachineOperand::isMemory() const
{
    return type == OperandType::MemoryAddress;
}

bool MachineOperand::isLabel() const
{
    return type == OperandType::BasicBlockLabel;
}

bool MachineOperand::isSymbol() const
{
    return type == OperandType::GlobalSymbol;
}

bool MachineOperand::isBasicBlock() const
{
    return type == OperandType::BasicBlock;
}

// toString 方法
std::string MachineOperand::toString() const
{
    switch (type)
    {
    case OperandType::VirtualRegister:
        return VRegPrinter::formatVReg(value.virtualRegId);
    case OperandType::PhysicalRegister:
        return "r" + std::to_string(value.physicalRegId);
    case OperandType::Immediate:
        return "#" + std::to_string(value.immediate);
    case OperandType::FloatImmediate:
        return "#" + std::to_string(value.immediate) + "f";
    case OperandType::BasicBlock:
    case OperandType::BasicBlockLabel:
        return "bb." + (value.basicBlock ? value.basicBlock->getName() : "null");
    case OperandType::MemoryAddress:
        if (value.memory.baseReg >= 100) {
            // 虚拟寄存器，使用新的格式化器
            return "[" + VRegPrinter::formatVReg(value.memory.baseReg) + ",#" + std::to_string(value.memory.Offset) + "]";
        } else {
            // 物理寄存器，使用x前缀
            return "[x" + std::to_string(value.memory.baseReg) + ",#" + std::to_string(value.memory.Offset) + "]";
        }
    case OperandType::GlobalSymbol:
        return ("@"+symbolName);
    default:
        return "unknown";
    }
}

// ============================================================================
// MachineInstruction 实现
// ============================================================================

MachineInstruction::MachineInstruction(MachineOpcode op)
    : opcode(op)
    , parent(nullptr)
    , isTerminator(false)
    , hasSideEffect(false)
    , isCommutative(false)
{

    // 设置指令属性
    switch (op)
    {
    case MachineOpcode::RETURN:
    case MachineOpcode::JUMP:
    case MachineOpcode::BRANCH:
    case MachineOpcode::BRANCH_COND:
    case MachineOpcode::BRANCH_EQ:
    case MachineOpcode::BRANCH_NE:
    case MachineOpcode::BRANCH_LT:
    case MachineOpcode::BRANCH_LE:
    case MachineOpcode::BRANCH_GT:
    case MachineOpcode::BRANCH_GE:
        isTerminator = true;
        break;
    case MachineOpcode::CALL:
    case MachineOpcode::STORE:
        hasSideEffect = true;
        break;
    case MachineOpcode::ADD:
    case MachineOpcode::MUL:
    case MachineOpcode::FADD:
    case MachineOpcode::FMUL:
        isCommutative = true;
        break;
    default:
        break;
    }

    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "创建机器指令: " + getOpcodeName());
}

void MachineInstruction::addOperand(const MachineOperand &operand)
{
    operands.push_back(operand);
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "添加操作数: " + operand.toString());
}

void MachineInstruction::setOperand(size_t index, const MachineOperand &operand)
{
    assert(index < operands.size());
    operands[index] = operand;
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "设置操作数[" + std::to_string(index) + "]: " + operand.toString());
}

std::string MachineInstruction::getOpcodeName() const
{
    return opcodeToString(opcode);
}

std::string MachineInstruction::toString() const
{
    std::ostringstream oss;
    oss << getOpcodeName();

    for (size_t i = 0; i < operands.size(); ++i)
    {
        if (i == 0)
            oss << " ";
        else
            oss << ", ";
        oss << operands[i].toString();
    }

    if (!comment.empty())
    {
        oss << " ; " << comment;
    }

    return oss.str();
}

// ============================================================================
// MachineBasicBlock 实现
// ============================================================================

MachineBasicBlock::MachineBasicBlock(const std::string &name)
    : name(name)
    , parent(nullptr)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "创建机器基本块: " + name);
}

void MachineBasicBlock::addInstruction(std::unique_ptr<MachineInstruction> instr)
{
    instr->setParent(this);
    instructions.push_back(std::move(instr));
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "添加指令到基本块 " + name + ": " + instructions.back()->toString());
}

void MachineBasicBlock::addInstructionBeforeTerminator(std::unique_ptr<MachineInstruction> instr)
{
    instr->setParent(this);

    // 查找最后一条终结指令的位置
    auto insertPos = instructions.end();
    if (!instructions.empty()) {
        // 从后往前查找第一条终结指令
        for (auto it = instructions.rbegin(); it != instructions.rend(); ++it) {
            if ((*it)->getTerminator()) {
                insertPos = it.base() - 1; // 转换为正向迭代器并指向终结指令前
                break;
            }
        }
    }

    instructions.insert(insertPos, std::move(instr));
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "添加指令到基本块 " + name + " 终结指令前");
}

void MachineBasicBlock::insertInstruction(size_t pos, std::unique_ptr<MachineInstruction> instr)
{
    assert(pos <= instructions.size());
    instr->setParent(this);
    instructions.insert(instructions.begin() + pos, std::move(instr));
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "在位置 " + std::to_string(pos) + " 插入指令到基本块 " + name);
}

void MachineBasicBlock::removeInstruction(size_t pos)
{
    assert(pos < instructions.size());
    DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "从基本块 " + name + " 删除位置 " + std::to_string(pos) + " 的指令");
    instructions.erase(instructions.begin() + pos);
}

const std::vector<std::unique_ptr<MachineInstruction>> &MachineBasicBlock::getInstructions() const
{
    return instructions;
}

std::vector<std::unique_ptr<MachineInstruction>> &MachineBasicBlock::getInstructions()
{
    return instructions;
}

void MachineBasicBlock::addPredecessor(MachineBasicBlock *pred)
{
    if (std::find(predecessors.begin(), predecessors.end(), pred) == predecessors.end())
    {
        predecessors.push_back(pred);
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "添加前驱块: " + pred->getName() + " -> " + name);
    }
}

void MachineBasicBlock::addSuccessor(MachineBasicBlock *succ)
{
    if (std::find(successors.begin(), successors.end(), succ) == successors.end())
    {
        successors.push_back(succ);
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "添加后继块: " + name + " -> " + succ->getName());
    }
}

void MachineBasicBlock::removePredecessor(MachineBasicBlock *pred)
{
    auto it = std::find(predecessors.begin(), predecessors.end(), pred);
    if (it != predecessors.end())
    {
        predecessors.erase(it);
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "移除前驱块: " + pred->getName() + " -> " + name);
    }
}

void MachineBasicBlock::removeSuccessor(MachineBasicBlock *succ)
{
    auto it = std::find(successors.begin(), successors.end(), succ);
    if (it != successors.end())
    {
        successors.erase(it);
        DEBUG_VERBOSE_CAT(Utils::DebugCategory::MIR_GEN, "移除后继块: " + name + " -> " + succ->getName());
    }
}

std::string MachineBasicBlock::toString() const
{
    std::ostringstream oss;
    oss << name << ":\n";

    // 输出前驱和后继信息（调试用）
    if (!predecessors.empty())
    {
        oss << "  ; predecessors: ";
        for (size_t i = 0; i < predecessors.size(); ++i)
        {
            if (i > 0)
                oss << ", ";
            oss << predecessors[i]->getName();
        }
        oss << "\n";
    }

    // 输出指令
    for (const auto &instr : instructions)
    {
        oss << "  " << instr->toString() << "\n";
    }

    // 输出后继信息（调试用）
    if (!successors.empty())
    {
        oss << "  ; successors: ";
        for (size_t i = 0; i < successors.size(); ++i)
        {
            if (i > 0)
                oss << ", ";
            oss << successors[i]->getName();
        }
        oss << "\n";
    }

    return oss.str();
}

// ============================================================================
// MachineFunction 实现
// ============================================================================

MachineFunction::MachineFunction(const std::string &name)
    : name(name)
    , parent(nullptr)
    , returnType(VRegType::Integer)
    , isExternal(false)
    , stackFrameSize(0)
{
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "创建机器函数: " + name);
}

void MachineFunction::addBasicBlock(std::unique_ptr<MachineBasicBlock> block)
{
    block->setParent(this);
    basicBlocks.push_back(std::move(block));
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "添加基本块到函数 " + name + ": " + basicBlocks.back()->getName());
}

const std::vector<std::unique_ptr<MachineBasicBlock>> &MachineFunction::getBasicBlocks() const
{
    return basicBlocks;
}

std::vector<std::unique_ptr<MachineBasicBlock>> &MachineFunction::getBasicBlocks()
{
    return basicBlocks;
}

MachineBasicBlock *MachineFunction::getBasicBlock(const std::string &blockName)
{
    for (auto &block : basicBlocks)
    {
        if (block->getName() == blockName)
        {
            return block.get();
        }
    }
    return nullptr;
}

int MachineFunction::createVirtualRegister(VRegType type)
{
    int regId = VirtualRegisterManager::allocateMIRRegister();
    virtualRegTypes[regId] = type;
    DEBUG_INFO_CAT(
        Utils::DebugCategory::MIR_GEN, "创建虚拟寄存器: " + VRegPrinter::formatVReg(regId) + " (" + vregTypeToString(type) + ") 在函数 " + name);
    return regId;
}

VRegType MachineFunction::getVirtualRegisterType(int regId) const
{
    auto it = virtualRegTypes.find(regId);
    assert(it != virtualRegTypes.end());
    return it->second;
}

const std::unordered_map<int, VRegType> &MachineFunction::getVirtualRegisters() const
{
    return virtualRegTypes;
}

int MachineFunction::getSpillSlot(int vreg) const
{
    auto it = spillSlots.find(vreg);
    return (it != spillSlots.end()) ? it->second : -1;
}

size_t MachineFunction::getInstructionCount() const
{
    size_t count = 0;
    for (const auto &block : basicBlocks)
    {
        count += block->getInstructionCount();
    }
    return count;
}

std::string MachineFunction::toString() const
{
    std::ostringstream oss;

    // 函数签名
    oss << "define " << vregTypeToString(returnType) << " @" << name << "(";
    for (size_t i = 0; i < parameterTypes.size(); ++i)
    {
        if (i > 0)
            oss << ", ";
        oss << vregTypeToString(parameterTypes[i]);
    }
    oss << ")";

    if (isExternal)
    {
        oss << " external\n";
        return oss.str();
    }

    oss << " {\n";

    // 虚拟寄存器信息（调试用）
    if (!virtualRegTypes.empty())
    {
        oss << "  ; Virtual registers: " << virtualRegTypes.size() << "\n";
        for (const auto &pair : virtualRegTypes)
        {
            oss << "  ; r" << pair.first << " : " << vregTypeToString(pair.second) << "\n";
        }
        oss << "\n";
    }

    // 基本块
    for (const auto &block : basicBlocks)
    {
        oss << block->toString();
        if (block != basicBlocks.back())
        {
            oss << "\n";
        }
    }

    oss << "}\n";
    return oss.str();
}

// ============================================================================
// MachineGlobalVariable 实现
// ============================================================================

MachineGlobalVariable::MachineGlobalVariable(const std::string &name, VRegType type, size_t size)
    : name(name)
    , regType(type)
    , isConstant(false)
    , size(size)
    , alignment(4)
{
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "创建全局变量: " + name + " (" + vregTypeToString(type) + ")");
}

std::string MachineGlobalVariable::toString() const
{
    std::ostringstream oss;
    oss << "@" << name << " = ";
    if (isConstant)
        oss << "constant ";
    else
        oss << "global ";
    auto vregT=vregTypeToString(regType);
    oss << vregT;

    if (size > 0)
    {
        oss << "[" << size << "]";
    }

    if (!initialData.empty())
    {
        oss << " = ";
        if(isArray)
        {
            oss<<"{";
            for (size_t i = 0; i < initialData.size(); ++i)
            {
                if (i > 0)
                    oss << ", ";
                oss << (isftype?initialData[i].float_t:initialData[i].int32_t);
            }
            oss << "}";
        }
        else
        {
            oss << (isftype?initialData[0].float_t:initialData[0].int32_t);
        }

    }

    return oss.str();
}

// ============================================================================
// MachineModule 实现
// ============================================================================

MachineModule::MachineModule(const std::string &name)
    : name(name)
{
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "创建机器模块: " + name);
}

void MachineModule::addFunction(std::unique_ptr<MachineFunction> function)
{
    function->setParent(this);
    functions.push_back(std::move(function));
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "添加函数到模块 " + name + ": " + functions.back()->getName());
}

const std::vector<std::unique_ptr<MachineFunction>> &MachineModule::getFunctions() const
{
    return functions;
}

std::vector<std::unique_ptr<MachineFunction>> &MachineModule::getFunctions()
{
    return functions;
}

MachineFunction *MachineModule::getFunction(const std::string &funcName)
{
    for (auto &func : functions)
    {
        if (func->getName() == funcName)
        {
            return func.get();
        }
    }
    return nullptr;
}

void MachineModule::addGlobalVariable(std::unique_ptr<MachineGlobalVariable> globalVar)
{
    globalVariables.push_back(std::move(globalVar));
    DEBUG_DEBUG_CAT(Utils::DebugCategory::MIR_GEN, "添加全局变量到模块 " + name + ": " + globalVariables.back()->getName());
}

const std::vector<std::unique_ptr<MachineGlobalVariable>> &MachineModule::getGlobalVariables() const
{
    return globalVariables;
}

std::vector<std::unique_ptr<MachineGlobalVariable>> &MachineModule::getGlobalVariables()
{
    return globalVariables;
}

MachineGlobalVariable *MachineModule::getGlobalVariable(const std::string &varName)
{
    for (auto &var : globalVariables)
    {
        if (var->getName() == varName)
        {
            return var.get();
        }
    }
    return nullptr;
}

size_t MachineModule::getTotalInstructionCount() const
{
    size_t count = 0;
    for (const auto &func : functions)
    {
        count += func->getInstructionCount();
    }
    return count;
}

size_t MachineModule::getTotalBasicBlockCount() const
{
    size_t count = 0;
    for (const auto &func : functions)
    {
        count += func->getBasicBlockCount();
    }
    return count;
}

size_t MachineModule::getTotalVirtualRegisterCount() const
{
    size_t count = 0;
    for (const auto &func : functions)
    {
        count += func->getVirtualRegisterCount();
    }
    return count;
}

std::string MachineModule::toString() const
{
    std::ostringstream oss;
    oss << "; Module: " << name << "\n";
    oss << "; Functions: " << functions.size() << "\n";
    oss << "; Global variables: " << globalVariables.size() << "\n";
    oss << "; Total instructions: " << getTotalInstructionCount() << "\n";
    oss << "; Total basic blocks: " << getTotalBasicBlockCount() << "\n";
    oss << "; Total virtual registers: " << getTotalVirtualRegisterCount() << "\n\n";

    // 全局变量
    if (!globalVariables.empty())
    {
        oss << "; Global Variables\n";
        for (const auto &var : globalVariables)
        {
            oss << var->toString() << "\n";
        }
        oss << "\n";
    }

    // 函数
    for (const auto &func : functions)
    {
        oss << func->toString();
        if (func != functions.back())
        {
            oss << "\n";
        }
    }

    return oss.str();
}

// ============================================================================
// 工具函数实现
// ============================================================================

std::string vregTypeToString(VRegType type)
{
    switch (type)
    {
    case VRegType::Integer:
        return "i32";
    case VRegType::Float:
        return "f32";
    case VRegType::Pointer:
        return "ptr";
    default:
        return "unknown";
    }
}

std::string operandTypeToString(OperandType type)
{
    switch (type)
    {
    case OperandType::VirtualRegister:
        return "vreg";
    case OperandType::PhysicalRegister:
        return "preg";
    case OperandType::Immediate:
        return "imm";
    case OperandType::MemoryAddress:
        return "mem";
    case OperandType::BasicBlockLabel:
        return "label";
    case OperandType::GlobalSymbol:
        return "symbol";
    default:
        return "unknown";
    }
}

std::string opcodeToString(MachineOpcode opcode)
{
    switch (opcode)
    {
    case MachineOpcode::ADD:
        return "add";
    case MachineOpcode::SUB:
        return "sub";
    case MachineOpcode::MUL:
        return "mul";
    case MachineOpcode::DIV:
        return "div";
    case MachineOpcode::MOD:
        return "mod";
    case MachineOpcode::NEG:
        return "neg";
    case MachineOpcode::FADD:
        return "fadd";
    case MachineOpcode::FSUB:
        return "fsub";
    case MachineOpcode::FMUL:
        return "fmul";
    case MachineOpcode::FDIV:
        return "fdiv";
    case MachineOpcode::CMP:
        return "cmp";
    case MachineOpcode::FCMP:
        return "fcmp";
    case MachineOpcode::MOVE:
        return "move";
    case MachineOpcode::COPY:
        return "copy";
    case MachineOpcode::LOAD:
        return "load";
    case MachineOpcode::STORE:
        return "store";
    case MachineOpcode::FMOV:
        return "fmov";
    case MachineOpcode::JUMP:
        return "jump";
    case MachineOpcode::BRANCH:
        return "branch";
    case MachineOpcode::CALL:
        return "call";
    case MachineOpcode::RETURN:
        return "return";
    case MachineOpcode::FCVT:
        return "fcvt";
    case MachineOpcode::FCVTZS:
        return "fcvtzs";
    case MachineOpcode::FABS:
        return "fabs";
    case MachineOpcode::FNEG:
        return "fneg";
    case MachineOpcode::PHI:
        return "phi";
    case MachineOpcode::SELECT:
        return "select";
    case MachineOpcode::ALLOCA:
        return "alloca";
    case MachineOpcode::BRANCH_COND:
        return "condbr";
    case MachineOpcode::BRANCH_EQ:
        return "beq";
    case MachineOpcode::BRANCH_NE:
        return "bne";
    case MachineOpcode::BRANCH_LT:
        return "blt";
    case MachineOpcode::BRANCH_LE:
        return "ble";
    case MachineOpcode::BRANCH_GT:
        return "bgt";
    case MachineOpcode::BRANCH_GE:
        return "bge";
    case MachineOpcode::ADRP:
        return "adrp";
    case MachineOpcode::ADRPL:
        return "add.low";
    default:
        return "unknown_opcode";
    }
}

} // namespace MIR
