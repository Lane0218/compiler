#include "MIRUtils.h"
#include "Debug.h"
#include "Register.h"
#include <algorithm>
#include <cassert>
#include <iomanip>

namespace MIR
{

// ============================================================================
// TypeConverter 实现
// ============================================================================

MIR::VRegType TypeConverter::convertIRTypeToVRegType(sysy::Type *irType)
{
    if (!irType)
    {
        Utils::Debug::warn("TypeConverter: null IR type, defaulting to Integer");
        return MIR::VRegType::INTEGER;
    }


    switch (irType->getKind())
    {
    case sysy::Type::kI1:
    case sysy::Type::kI32:
    case sysy::Type::kBool:
        return VRegType::INTEGER;
    case sysy::Type::kFloat:
        return VRegType::FLOAT;
    case sysy::Type::kPointer:
    case sysy::Type::kArray:
        return VRegType::POINTER;
    case sysy::Type::kVoid:
    case sysy::Type::kLabel:
    case sysy::Type::kFunction:
    default:
        DEBUG_WARN("TypeConverter: unsupported IR type (kind=" + std::to_string(irType->getKind()) + "), defaulting to Integer");
        return VRegType::INTEGER;
    }
}

size_t TypeConverter::getTypeSize(VRegType type)
{
    switch (type)
    {
    case VRegType::INTEGER:
        return Constants::INT_SIZE;
    case VRegType::FLOAT:
        return Constants::FLOAT_SIZE;
    case VRegType::POINTER:
        return Constants::POINTER_SIZE;
    default:
        DEBUG_WARN("TypeConverter: unknown VRegType, defaulting to 4 bytes");
        return 4;
    }
}

size_t TypeConverter::getTypeSize(sysy::Type *irType)
{
    if (!irType) return 0;

    // 调试信息：打印类型信息

    switch (irType->getKind()) {
    case sysy::Type::kArray: {
        // 数组类型：元素类型大小 × 所有维度乘积
        auto arrType = static_cast<const sysy::ArrayType*>(irType);
        size_t elemSize = getTypeSize(arrType->getBaseElementType());
        size_t total = 1;
        auto dims = arrType->getDimensions();

        // 调试信息：打印数组维度信息
        std::string dimStr = "[";
        for (size_t i = 0; i < dims.size(); ++i) {
            if (i > 0) dimStr += ", ";
            dimStr += std::to_string(dims[i]);
            total *= dims[i];
        }
        dimStr += "]";

        size_t totalSize = elemSize * total;

        return totalSize;
    }
    // 如有结构体类型可在此补充
    default:
        VRegType vregType = convertIRTypeToVRegType(irType);
        return getTypeSize(vregType);
    }
}

size_t TypeConverter::getTypeAlignment(VRegType type)
{
    switch (type)
    {
    case VRegType::INTEGER:
        return Constants::INT_ALIGNMENT;
    case VRegType::FLOAT:
        return Constants::FLOAT_ALIGNMENT;
    case VRegType::POINTER:
        return Constants::POINTER_ALIGNMENT;
    default:
        DEBUG_WARN("TypeConverter: unknown VRegType, defaulting to 4-byte alignment");
        return 4;
    }
}

size_t TypeConverter::getTypeAlignment(sysy::Type *irType)
{
    VRegType vregType = convertIRTypeToVRegType(irType);
    return getTypeAlignment(vregType);
}

std::string TypeConverter::getIRTypeName(sysy::Type *irType)
{
    if (!irType)
        return "null";

    switch (irType->getKind())
    {
    case sysy::Type::kI1:
        return "i1";
    case sysy::Type::kI32:
        return "i32";
    case sysy::Type::kBool:
        return "bool";
    case sysy::Type::kFloat:
        return "float";
    case sysy::Type::kVoid:
        return "void";
    case sysy::Type::kLabel:
        return "label";
    case sysy::Type::kPointer:
        return "ptr";
    case sysy::Type::kFunction:
        return "function";
    case sysy::Type::kArray:
        return "array";
    default:
        return "unknown";
    }
}

// ============================================================================
// OperandFactory 实现
// ============================================================================

MachineOperand OperandFactory::createVirtualReg(int regId, VRegType type)
{
    return MachineOperand::createRegister(regId, type);
}

MachineOperand OperandFactory::createTempVirtualReg(VRegType type)
{
    int tempId = RegisterManager::allocateMIRTempRegister(type);
    return MachineOperand::createRegister(tempId, type);
}

MachineOperand OperandFactory::createPhysicalReg(int regId, VRegType type)
{
    bool isFloat = (type == VRegType::FLOAT);
    return MachineOperand::createRegister(RegisterManager::getPhysicalRegister(regId, isFloat), type);
}

MachineOperand OperandFactory::createImmediate(int32_t value)
{
    return MachineOperand::createImmediate(static_cast<int64_t>(value));
}

MachineOperand OperandFactory::createImmediate(int64_t value)
{
    return MachineOperand::createImmediate(value);
}

MachineOperand OperandFactory::createFloatImmediate(float value)
{
    // 将float转换为int64_t存储（需要特殊处理）
    union
    {
        float   f;
        int32_t i;
    } converter;
    converter.f = value;
    return MachineOperand::createFloatImmediate(static_cast<int64_t>(converter.i));
}

MachineOperand OperandFactory::createMemoryOperand(int baseReg, int offset,int isVir)
{
    if(!isVir) {
        return MachineOperand::createMemory(offset,baseReg);
    } else {
        return MachineOperand::createMemory(offset,baseReg);
    }
}

MachineOperand OperandFactory::createGlobalAddress(const std::string &name)
{
    return MachineOperand::createSymbol(name);
}

MachineOperand OperandFactory::createBlockLabel(MachineBasicBlock *block)
{
    std::string blockName = block ? block->getName() : "null";
    return MachineOperand::createLabel(block);
}

MachineOperand OperandFactory::createFunctionLabel(const std::string &funcName)
{
    return MachineOperand::createSymbol(funcName);
}

// ============================================================================
// InstructionFactory 实现
// ============================================================================
std::unique_ptr<MachineInstruction> InstructionFactory::createNeg(const MachineOperand &dst, const MachineOperand &src1) {
    
    OperandType type = src1.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if(type==OperandType::Immediate) {
        // 如果是立即数，直接使用 MOVE 指令
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t immValue = src1.getImmediate();
        auto negValue = MachineOperand::createImmediate(-immValue);
        instr->addOperand(dst);   // 第一个操作数是目标寄存器
        instr->addOperand(negValue);  // 第二个操作数是取负后的值
    }
    else 
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::NEG);
        // 如果是寄存器或其他类型，使用 NEG 指令
        instr->addOperand(dst);   // 第一个操作数是目标寄存器
        instr->addOperand(src1);  // 第二个操作数是要取负的源操作数
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createNegs(const MachineOperand &dst, const MachineOperand &src1) {
    
    OperandType type = src1.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    instr = std::make_unique<MachineInstruction>(MachineOpcode::NEGS);
    instr->addOperand(dst);   // 第一个操作数是目标寄存器
    instr->addOperand(src1);  // 第二个操作数是要取负的源操作数
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createCSNEG(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2) {
    
    OperandType type = src1.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    instr = std::make_unique<MachineInstruction>(MachineOpcode::CSNEG);
    instr->addOperand(dst);   // 第一个操作数是目标寄存器
    instr->addOperand(src1);  // 第二个操作数是要取负的源操作数
    instr->addOperand(src2);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAdd(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    OperandType type1,type2;
    type1=src1.getType();
    type2=src2.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if((type1==OperandType::Immediate) && (type2==OperandType::Immediate))
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t limm=src1.getImmediate(),rimm=src2.getImmediate();
        auto mov_value=MachineOperand::createImmediate(limm+rimm);
        instr->addOperand(dst);
        instr->addOperand(mov_value);
    }
    else if(type1==OperandType::Immediate){
        instr = std::make_unique<MachineInstruction>(MachineOpcode::ADD);
        instr->addOperand(dst);
        instr->addOperand(src2);
        instr->addOperand(src1);
    }
    else 
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::ADD);
        instr->addOperand(dst);
        instr->addOperand(src1);
        instr->addOperand(src2);
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createSub(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    OperandType type1,type2;
    type1=src1.getType();
    type2=src2.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if((type1==OperandType::Immediate) && (type2==OperandType::Immediate))
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t limm=src1.getImmediate(),rimm=src2.getImmediate();
        auto mov_value=MachineOperand::createImmediate(limm-rimm);
        instr->addOperand(dst);
        instr->addOperand(mov_value);
    }
    else 
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::SUB);
        instr->addOperand(dst);
        instr->addOperand(src1);
        instr->addOperand(src2);
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createMul(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    OperandType type1,type2;
    type1=src1.getType();
    type2=src2.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if((type1==OperandType::Immediate) && (type2==OperandType::Immediate))
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t limm=src1.getImmediate(),rimm=src2.getImmediate();
        auto mov_value=MachineOperand::createImmediate(limm*rimm);
        instr->addOperand(dst);
        instr->addOperand(mov_value);
    }
    else if(type1==OperandType::Immediate){
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MUL);
        instr->addOperand(dst);
        instr->addOperand(src2);
        instr->addOperand(src1);
    }
    else 
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MUL);
        instr->addOperand(dst);
        instr->addOperand(src1);
        instr->addOperand(src2);
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createDiv(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    OperandType type1,type2;
    type1=src1.getType();
    type2=src2.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if((type1==OperandType::Immediate) && (type2==OperandType::Immediate))
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t limm=src1.getImmediate(),rimm=src2.getImmediate();
        auto mov_value=MachineOperand::createImmediate(limm/rimm);
        instr->addOperand(dst);
        instr->addOperand(mov_value);
    }
    else
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::DIV);
        instr->addOperand(dst);
        instr->addOperand(src1);
        instr->addOperand(src2);
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAnd(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    OperandType type1,type2;
    type1=src1.getType();
    type2=src2.getType();
    std::unique_ptr<MIR::MachineInstruction> instr;
    if((type1==OperandType::Immediate) && (type2==OperandType::Immediate))
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
        int64_t limm=src1.getImmediate(),rimm=src2.getImmediate();
        auto mov_value=MachineOperand::createImmediate(limm & rimm);
        instr->addOperand(dst);
        instr->addOperand(mov_value);
    }
    else
    {
        instr = std::make_unique<MachineInstruction>(MachineOpcode::AND);
        instr->addOperand(dst);
        instr->addOperand(src1);
        instr->addOperand(src2);
    }
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createMove(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
    instr->addOperand(dst);
    instr->addOperand(src);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createLoad(const MachineOperand &dst, const MachineOperand &addr)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::LOAD);
    instr->addOperand(dst);
    instr->addOperand(addr);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createStore(const MachineOperand &src, const MachineOperand &addr)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::STORE);
    instr->addOperand(src);
    instr->addOperand(addr);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAdrp(const MachineOperand &dst, const MachineOperand &glb)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::ADRP);
    instr->addOperand(dst);
    instr->addOperand(glb);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAdrpl(const MachineOperand &dst, const MachineOperand &glb)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::ADRPL);
    instr->addOperand(dst);
    instr->addOperand(dst);
    instr->addOperand(glb);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createCall(const std::string &funcName, const std::vector<MachineOperand> &args)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::CALL);
    instr->addOperand(OperandFactory::createFunctionLabel(funcName));

    for (const auto &arg : args)
    {
        instr->addOperand(arg);
    }

    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createReturn(const MachineOperand &value)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::RETURN);
    instr->addOperand(value);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createReturn()
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::RETURN);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createIntToFloat(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::FCVT);
    instr->addOperand(dst);
    instr->addOperand(src);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createFloatToInt(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::FCVTZS);
    instr->addOperand(dst);
    instr->addOperand(src);
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createWithComment(
    MachineOpcode opcode, const std::vector<MachineOperand> &operands, const std::string &comment)
{
    auto instr = std::make_unique<MachineInstruction>(opcode);
    for (const auto &operand : operands)
    {
        instr->addOperand(operand);
    }
    instr->setComment(comment);
    return instr;
}

// ============================================================================
// InstructionMapper 实现
// ============================================================================

MachineOpcode InstructionMapper::mapIRInstructionToMIROpcode(sysy::Value::Kind irKind)
{
    switch (irKind)
    {
    // 算术运算
    case sysy::Value::kAdd:
        return MachineOpcode::ADD;
    case sysy::Value::kSub:
        return MachineOpcode::SUB;
    case sysy::Value::kMul:
        return MachineOpcode::MUL;
    case sysy::Value::kDiv:
        return MachineOpcode::DIV;
    case sysy::Value::kRem:
        return MachineOpcode::MOD;

    // 浮点算术运算
    case sysy::Value::kFAdd:
        return MachineOpcode::FADD;
    case sysy::Value::kFSub:
        return MachineOpcode::FSUB;
    case sysy::Value::kFMul:
        return MachineOpcode::FMUL;
    case sysy::Value::kFDiv:
        return MachineOpcode::FDIV;
    case sysy::Value::kFRem:
        return MachineOpcode::FDIV; // 暂时映射到FDIV

    // 整数比较运算
    case sysy::Value::kICmpEQ:
        return MachineOpcode::CMP_EQ;
    case sysy::Value::kICmpNE:
        return MachineOpcode::CMP_NE;
    case sysy::Value::kICmpLT:
        return MachineOpcode::CMP_LT;
    case sysy::Value::kICmpGT:
        return MachineOpcode::CMP_GT;
    case sysy::Value::kICmpLE:
        return MachineOpcode::CMP_LE;
    case sysy::Value::kICmpGE:
        return MachineOpcode::CMP_GE;

    // 浮点比较运算
    case sysy::Value::kFCmpEQ:
        return MachineOpcode::FCMP_EQ;
    case sysy::Value::kFCmpNE:
        return MachineOpcode::FCMP_NE;
    case sysy::Value::kFCmpLT:
        return MachineOpcode::FCMP_LT;
    case sysy::Value::kFCmpGT:
        return MachineOpcode::FCMP_GT;
    case sysy::Value::kFCmpLE:
        return MachineOpcode::FCMP_LE;
    case sysy::Value::kFCmpGE:
        return MachineOpcode::FCMP_GE;

    // 一元运算
    case sysy::Value::kNeg:
        return MachineOpcode::NEG; // 可以用SUB 0, x实现
    case sysy::Value::kFNeg:
        return MachineOpcode::FNEG; // 可以用SUB 0, x实现
    case sysy::Value::kNot:
        return MachineOpcode::CMP_EQ; // 修改为使用CMP_EQ和条件分支实现

    // 类型转换
    case sysy::Value::kFtoI:
        return MachineOpcode::FCVTZS;
    case sysy::Value::kIToF:
        return MachineOpcode::FCVT;

    // 内存操作
    case sysy::Value::kLoad:
        return MachineOpcode::LOAD;
    case sysy::Value::kStore:
        return MachineOpcode::STORE;
    case sysy::Value::kAlloca:
        return MachineOpcode::ALLOCA;

    // 控制流
    case sysy::Value::kCall:
        return MachineOpcode::CALL;
    case sysy::Value::kReturn:
        return MachineOpcode::RETURN;
    case sysy::Value::kBr:
        return MachineOpcode::JUMP;
    case sysy::Value::kCondBr:
        return MachineOpcode::BRANCH;

    default:
        DEBUG_WARN("InstructionMapper: unknown IR instruction kind");
        return MachineOpcode::MOVE;
    }
}
} // namespace MIR
