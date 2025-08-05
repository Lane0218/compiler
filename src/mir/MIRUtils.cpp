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

    // Utils::Debug::verbose("TypeConverter", "Converting type: " + irType->print(std::ostream & os));

    switch (irType->getKind())
    {
    case sysy::Type::kI1:
    case sysy::Type::kI32:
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
        DEBUG_WARN("TypeConverter: unsupported IR type, defaulting to Integer");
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
    DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "getTypeSize called with type kind: " +
                  std::to_string(irType->getKind()) +
                  ", isArray: " + (irType->isArray() ? "true" : "false") +
                  ", isPointer: " + (irType->isPointer() ? "true" : "false"));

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
        DEBUG_INFO_CAT(Utils::DebugCategory::MIR_GEN, "Array type size calculation: elemSize=" +
                      std::to_string(elemSize) + ", dims=" + dimStr +
                      ", total_elements=" + std::to_string(total) +
                      ", total_size=" + std::to_string(totalSize));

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

bool TypeConverter::areTypesCompatible(VRegType type1, VRegType type2)
{
    return type1 == type2;
}

bool TypeConverter::canImplicitlyCast(VRegType from, VRegType to)
{
    // 允许的隐式转换
    if (from == to)
        return true;

    // 整数和指针之间可以转换
    if ((from == VRegType::INTEGER && to == VRegType::POINTER) || (from == VRegType::POINTER && to == VRegType::INTEGER))
    {
        return true;
    }

    // 其他转换需要显式转换
    return false;
}

std::string TypeConverter::getTypeName(VRegType type)
{
    switch (type)
    {
    case VRegType::INTEGER:
        return "i32";
    case VRegType::FLOAT:
        return "f32";
    case VRegType::POINTER:
        return "ptr";
    default:
        return "unknown";
    }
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
    DEBUG_VERBOSE("OperandFactory: creating virtual register " + RegPrinter::formatVReg(regId) + " (" + TypeConverter::getTypeName(type) + ")");
    return MachineOperand::createRegister(regId, type);
}

MachineOperand OperandFactory::createTempVirtualReg(VRegType type)
{
    int tempId = RegisterManager::allocateMIRTempRegister(type);
    DEBUG_VERBOSE("OperandFactory: creating temporary virtual register " + RegPrinter::formatVReg(tempId) + " (" + TypeConverter::getTypeName(type) + ")");
    return MachineOperand::createRegister(tempId, type);
}

MachineOperand OperandFactory::createPhysicalReg(int regId, VRegType type)
{
    DEBUG_VERBOSE("OperandFactory: creating physical register r" + std::to_string(regId) + " (" + TypeConverter::getTypeName(type) + ")");
    bool isFloat = (type == VRegType::FLOAT);
    return MachineOperand::createRegister(RegisterManager::getPhysicalRegister(regId, isFloat), type);
}

MachineOperand OperandFactory::createImmediate(int32_t value)
{
    DEBUG_VERBOSE("OperandFactory: creating immediate #" + std::to_string(value));
    return MachineOperand::createImmediate(static_cast<int64_t>(value));
}

MachineOperand OperandFactory::createImmediate(int64_t value)
{
    DEBUG_VERBOSE("OperandFactory: creating immediate #" + std::to_string(value));
    return MachineOperand::createImmediate(value);
}

MachineOperand OperandFactory::createFloatImmediate(float value)
{
    DEBUG_VERBOSE("OperandFactory: creating float immediate #" + std::to_string(value));
    // 将float转换为int64_t存储（需要特殊处理）
    union
    {
        float   f;
        int32_t i;
    } converter;
    converter.f = value;
    return MachineOperand::createFloatImmediate(static_cast<int64_t>(converter.i));
}

MachineOperand OperandFactory::createDoubleImmediate(double value)
{
    DEBUG_VERBOSE("OperandFactory: creating double immediate #" + std::to_string(value));
    // 将double转换为int64_t存储（需要特殊处理）
    union
    {
        double  d;
        int64_t i;
    } converter;
    converter.d = value;
    return MachineOperand::createImmediate(converter.i);
}

MachineOperand OperandFactory::createMemoryOperand(int baseReg, int offset,int isVir)
{
    if(!isVir) {
        DEBUG_VERBOSE("OperandFactory: creating memory operand [x" + std::to_string(baseReg) + " + " + std::to_string(offset) + "]");
        return MachineOperand::createMemory(offset,baseReg);
    } else {
        DEBUG_VERBOSE("OperandFactory: creating memory operand [" + RegPrinter::formatVReg(baseReg) + " + " + std::to_string(offset) + "]");
        return MachineOperand::createMemory(offset,baseReg);
    }
}

MachineOperand OperandFactory::createStackSlot(int offset)
{
    DEBUG_VERBOSE("OperandFactory: creating stack slot [sp + " + std::to_string(offset) + "]");
    return MachineOperand::createMemory(offset);
}

MachineOperand OperandFactory::createGlobalAddress(const std::string &name)
{
    DEBUG_VERBOSE("OperandFactory: creating global address @" + name);
    return MachineOperand::createSymbol(name);
}

MachineOperand OperandFactory::createBlockLabel(MachineBasicBlock *block)
{
    std::string blockName = block ? block->getName() : "null";
    DEBUG_VERBOSE("OperandFactory: creating block label " + blockName);
    return MachineOperand::createLabel(block);
}

MachineOperand OperandFactory::createFunctionLabel(const std::string &funcName)
{
    DEBUG_VERBOSE("OperandFactory: creating function label @" + funcName);
    return MachineOperand::createSymbol(funcName);
}

MachineOperand OperandFactory::createFromIRValue(sysy::Value *irValue, const std::unordered_map<sysy::Value *, int> &valueToVReg)
{
    if (!irValue)
    {
        DEBUG_WARN("OperandFactory: null IR value, creating immediate 0");
        return createImmediate(0);
    }

    // 检查是否是常量
    if (auto *constant = sysy::dyncast<sysy::ConstantValue>(irValue))
    {
        if (constant->isI32() || constant->isInt())
        {
            return createImmediate(constant->getInt());
        }
        else if (constant->isFloat())
        {
            return createFloatImmediate(constant->getFloat());
        }
    }

    // 查找是否已经有对应的虚拟寄存器
    auto it = valueToVReg.find(irValue);
    if (it != valueToVReg.end())
    {
        VRegType type = TypeConverter::convertIRTypeToVRegType(irValue->getType());
        return createVirtualReg(it->second, type);
    }

    // 处理基本块标签
    if (auto *block = sysy::dyncast<sysy::BasicBlock>(irValue))
    {
        // 这里需要转换为MachineBasicBlock，暂时返回符号
        return createGlobalAddress(block->getName());
    }

    // 处理函数
    if (auto *func = sysy::dyncast<sysy::Function>(irValue))
    {
        return createFunctionLabel(func->getName());
    }

    DEBUG_WARN("OperandFactory: IR value not found in mapping, creating immediate 0");
    return createImmediate(0);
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
    DEBUG_VERBOSE("InstructionFactory: created SUB instruction");
    return instr;
    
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
    DEBUG_VERBOSE("InstructionFactory: created ADD instruction");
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
    DEBUG_VERBOSE("InstructionFactory: created SUB instruction");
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
    DEBUG_VERBOSE("InstructionFactory: created MUL instruction");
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
    DEBUG_VERBOSE("InstructionFactory: created DIV instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createShl(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::SHL);
    instr->addOperand(dst);
    instr->addOperand(src1);
    instr->addOperand(src2);
    DEBUG_VERBOSE("InstructionFactory: created SHL instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createLShr(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::LSHR);
    instr->addOperand(dst);
    instr->addOperand(src1);
    instr->addOperand(src2);
    DEBUG_VERBOSE("InstructionFactory: created LSHR instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAShr(const MachineOperand &dst, const MachineOperand &src1, const MachineOperand &src2)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::ASHR);
    instr->addOperand(dst);
    instr->addOperand(src1);
    instr->addOperand(src2);
    DEBUG_VERBOSE("InstructionFactory: created ASHR instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createMove(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::MOVE);
    instr->addOperand(dst);
    instr->addOperand(src);
    DEBUG_VERBOSE("InstructionFactory: created MOVE instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createLoad(const MachineOperand &dst, const MachineOperand &addr)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::LOAD);
    instr->addOperand(dst);
    instr->addOperand(addr);
    DEBUG_VERBOSE("InstructionFactory: created LOAD instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createStore(const MachineOperand &src, const MachineOperand &addr)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::STORE);
    instr->addOperand(src);
    instr->addOperand(addr);
    DEBUG_VERBOSE("InstructionFactory: created STORE instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAdrp(const MachineOperand &dst, const MachineOperand &glb)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::ADRP);
    instr->addOperand(dst);
    instr->addOperand(glb);
    DEBUG_VERBOSE("InstructionFactory: created ADRP instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createAdrpl(const MachineOperand &dst, const MachineOperand &glb)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::ADRPL);
    instr->addOperand(dst);
    instr->addOperand(dst);
    instr->addOperand(glb);
    DEBUG_VERBOSE("InstructionFactory: created ADRPL instruction");
    return instr;
}



std::unique_ptr<MachineInstruction> InstructionFactory::createJump(MachineBasicBlock *target)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::JUMP);
    instr->addOperand(OperandFactory::createBlockLabel(target));
    DEBUG_VERBOSE("InstructionFactory: created JUMP instruction to " + (target ? target->getName() : "null"));
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createBranch(MachineBasicBlock *target)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::BRANCH);
    instr->addOperand(MachineOperand::createBasicBlock(target));
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createBranch(MachineBasicBlock *target, MachineOpcode condition)
{
    auto instr = std::make_unique<MachineInstruction>(condition);
    instr->addOperand(OperandFactory::createBlockLabel(target));
    DEBUG_VERBOSE("InstructionFactory: created conditional branch instruction to " + (target ? target->getName() : "null"));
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

    DEBUG_VERBOSE("InstructionFactory: created CALL instruction to " + funcName + " with " + std::to_string(args.size()) + " arguments");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createReturn(const MachineOperand &value)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::RETURN);
    instr->addOperand(value);
    DEBUG_VERBOSE("InstructionFactory: created RETURN instruction with value");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createReturn()
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::RETURN);
    DEBUG_VERBOSE("InstructionFactory: created RETURN instruction (void)");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createIntToFloat(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::FCVT);
    instr->addOperand(dst);
    instr->addOperand(src);
    DEBUG_VERBOSE("InstructionFactory: created FCVT instruction");
    return instr;
}

std::unique_ptr<MachineInstruction> InstructionFactory::createFloatToInt(const MachineOperand &dst, const MachineOperand &src)
{
    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::FCVTZS);
    instr->addOperand(dst);
    instr->addOperand(src);
    DEBUG_VERBOSE("InstructionFactory: created FCVTZS instruction");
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
    DEBUG_VERBOSE("InstructionFactory: created instruction with comment: " + comment);
    return instr;
}

// 确保使用正确的方法名
std::unique_ptr<MachineInstruction> InstructionFactory::createConditionalBranch(
    const MachineOperand &condition, MachineBasicBlock *trueBlock, MachineBasicBlock *falseBlock)
{

    auto instr = std::make_unique<MachineInstruction>(MachineOpcode::BRANCH_COND);
    instr->addOperand(condition);
    instr->addOperand(MachineOperand::createBasicBlock(trueBlock));
    instr->addOperand(MachineOperand::createBasicBlock(falseBlock));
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
    case sysy::Value::kShl:
        return MachineOpcode::SHL;
    case sysy::Value::kLShr:
        return MachineOpcode::LSHR;
    case sysy::Value::kAShr:
        return MachineOpcode::ASHR;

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

bool InstructionMapper::isBinaryOperation(sysy::Value::Kind irKind)
{
    return (irKind >= sysy::Value::kAdd && irKind <= sysy::Value::kICmpGE) || (irKind >= sysy::Value::kFAdd && irKind <= sysy::Value::kFCmpGE);
}

bool InstructionMapper::isUnaryOperation(sysy::Value::Kind irKind)
{
    return irKind == sysy::Value::kNeg || irKind == sysy::Value::kNot || irKind == sysy::Value::kFNeg || irKind == sysy::Value::kFtoI
        || irKind == sysy::Value::kIToF;
}

bool InstructionMapper::isCompareOperation(sysy::Value::Kind irKind)
{
    return (irKind >= sysy::Value::kICmpEQ && irKind <= sysy::Value::kICmpGE) || (irKind >= sysy::Value::kFCmpEQ && irKind <= sysy::Value::kFCmpGE);
}

bool InstructionMapper::isTerminatorOperation(sysy::Value::Kind irKind)
{
    return irKind == sysy::Value::kReturn || irKind == sysy::Value::kBr || irKind == sysy::Value::kCondBr;
}

// ============================================================================
// DebugPrinter 实现
// ============================================================================

void DebugPrinter::printModule(const MachineModule *module, bool verbose)
{
    if (!module)
    {
        DEBUG_INFO("DebugPrinter: null module");
        return;
    }

    DEBUG_INFO("=== MIR Module: " + module->getName() + " ===");

    if (verbose)
    {
        printModuleStatistics(module);
    }

    // 打印全局变量
    const auto &globals = module->getGlobalVariables();
    if (!globals.empty())
    {
        DEBUG_INFO("Global Variables (" + std::to_string(globals.size()) + "):");
        for (const auto &global : globals)
        {
            DEBUG_INFO("  " + global->toString());
        }
    }

    // 打印函数
    const auto &functions = module->getFunctions();
    DEBUG_INFO("Functions (" + std::to_string(functions.size()) + "):");
    for (const auto &func : functions)
    {
        printFunction(func.get(), verbose);
    }
}

void DebugPrinter::printFunction(const MachineFunction *function, bool verbose)
{
    if (!function)
    {
        DEBUG_INFO("DebugPrinter: null function");
        return;
    }

    DEBUG_INFO("--- Function: " + function->getName() + " ---");

    if (verbose)
    {
        printFunctionStatistics(function);
        printVirtualRegisterUsage(function);
    }

    // 打印基本块
    const auto &blocks = function->getBasicBlocks();
    for (const auto &block : blocks)
    {
        printBasicBlock(block.get(), verbose);
    }
}

void DebugPrinter::printBasicBlock(const MachineBasicBlock *block, bool verbose)
{
    if (!block)
    {
        DEBUG_INFO("DebugPrinter: null basic block");
        return;
    }

    DEBUG_INFO("  Block: " + block->getName());

    if (verbose)
    {
        // 打印前驱和后继
        const auto &preds = block->getPredecessors();
        const auto &succs = block->getSuccessors();

        if (!preds.empty())
        {
            std::string predNames;
            for (size_t i = 0; i < preds.size(); ++i)
            {
                if (i > 0)
                    predNames += ", ";
                predNames += preds[i]->getName();
            }
            DEBUG_INFO("    Predecessors: " + predNames);
        }

        if (!succs.empty())
        {
            std::string succNames;
            for (size_t i = 0; i < succs.size(); ++i)
            {
                if (i > 0)
                    succNames += ", ";
                succNames += succs[i]->getName();
            }
            DEBUG_INFO("    Successors: " + succNames);
        }
    }

    // 打印指令
    const auto &instructions = block->getInstructions();
    for (const auto &instr : instructions)
    {
        printInstruction(instr.get(), verbose);
    }
}

void DebugPrinter::printInstruction(const MachineInstruction *instruction, bool verbose)
{
    if (!instruction)
    {
        DEBUG_INFO("DebugPrinter: null instruction");
        return;
    }

    std::string instrStr = "    " + formatInstruction(instruction, 2);
    DEBUG_INFO(instrStr);

    if (verbose)
    {
        // 打印指令属性
        if (instruction->getTerminator())
        {
            DEBUG_VERBOSE("      [Terminator]");
        }
        if (instruction->getSideEffect())
        {
            DEBUG_VERBOSE("      [Side Effect]");
        }
        if (instruction->getCommutative())
        {
            DEBUG_VERBOSE("      [Commutative]");
        }
    }
}

void DebugPrinter::printOperand(const MachineOperand &operand, bool verbose)
{
    std::string operandStr = formatOperand(operand);
    DEBUG_INFO("Operand: " + operandStr);

    if (verbose)
    {
        DEBUG_VERBOSE("  Type: " + operandTypeToString(operand.getType()));
        if (operand.isRegister())
        {
            DEBUG_VERBOSE("  RegType: " + vregTypeToString(operand.getRegType()));
        }
    }
}

void DebugPrinter::printModuleStatistics(const MachineModule *module)
{
    if (!module)
        return;

    DEBUG_INFO("Module Statistics:");
    DEBUG_INFO("  Functions: " + std::to_string(module->getFunctionCount()));
    DEBUG_INFO("  Global Variables: " + std::to_string(module->getGlobalVariableCount()));
    DEBUG_INFO("  Total Instructions: " + std::to_string(module->getTotalInstructionCount()));
    DEBUG_INFO("  Total Basic Blocks: " + std::to_string(module->getTotalBasicBlockCount()));
    DEBUG_INFO("  Total Registers: " + std::to_string(module->getTotalVirtualRegisterCount()));
}

void DebugPrinter::printFunctionStatistics(const MachineFunction *function)
{
    if (!function)
        return;

    DEBUG_INFO("Function Statistics:");
    DEBUG_INFO("  Basic Blocks: " + std::to_string(function->getBasicBlockCount()));
    DEBUG_INFO("  Instructions: " + std::to_string(function->getInstructionCount()));
    DEBUG_INFO("  Registers: " + std::to_string(function->getVirtualRegisterCount()));
    DEBUG_INFO("  Stack Frame Size: " + std::to_string(function->getStackFrameSize()) + " bytes");
}

void DebugPrinter::printVirtualRegisterUsage(const MachineFunction *function)
{
    if (!function)
        return;

    // TODO: 重新实现此函数以使用 RegisterManager 接口
    // 虚拟寄存器管理已转移到 RegisterManager
    DEBUG_INFO("Virtual register usage printing temporarily disabled - needs reimplementation with RegisterManager");
    return;

}

void DebugPrinter::printControlFlowGraph(const MachineFunction *function)
{
    if (!function)
        return;

    DEBUG_INFO("Control Flow Graph for " + function->getName() + ":");

    const auto &blocks = function->getBasicBlocks();
    for (const auto &block : blocks)
    {
        const auto &succs = block->getSuccessors();
        if (!succs.empty())
        {
            std::string succNames;
            for (size_t i = 0; i < succs.size(); ++i)
            {
                if (i > 0)
                    succNames += ", ";
                succNames += succs[i]->getName();
            }
            DEBUG_INFO("  " + block->getName() + " -> " + succNames);
        }
        else
        {
            DEBUG_INFO("  " + block->getName() + " -> [exit]");
        }
    }
}

std::string DebugPrinter::generateDotGraph(const MachineFunction *function)
{
    if (!function)
        return "";

    std::ostringstream oss;
    oss << "digraph \"" << function->getName() << "\" {\n";
    oss << "  rankdir=TB;\n";
    oss << "  node [shape=box];\n\n";

    const auto &blocks = function->getBasicBlocks();

    // 添加节点
    for (const auto &block : blocks)
    {
        oss << "  \"" << block->getName() << "\" [label=\"" << block->getName();
        oss << "\\n" << block->getInstructionCount() << " instructions\"];\n";
    }

    oss << "\n";

    // 添加边
    for (const auto &block : blocks)
    {
        const auto &succs = block->getSuccessors();
        for (const auto &succ : succs)
        {
            oss << "  \"" << block->getName() << "\" -> \"" << succ->getName() << "\";\n";
        }
    }

    oss << "}\n";
    return oss.str();
}

std::string DebugPrinter::formatInstruction(const MachineInstruction *instruction, int indentLevel)
{
    if (!instruction)
        return "null";

    std::string        indent(indentLevel, ' ');
    std::ostringstream oss;

    oss << indent << instruction->getOpcodeName();

    const auto &operands = instruction->getOperands();
    for (size_t i = 0; i < operands.size(); ++i)
    {
        if (i == 0)
            oss << " ";
        else
            oss << ", ";
        oss << formatOperand(operands[i]);
    }

    const std::string &comment = instruction->getComment();
    if (!comment.empty())
    {
        oss << " ; " << comment;
    }

    return oss.str();
}

std::string DebugPrinter::formatOperand(const MachineOperand &operand)
{
    return operand.toString();
}

std::string DebugPrinter::formatBasicBlock(const MachineBasicBlock *block, int indentLevel)
{
    if (!block)
        return "null";

    std::string        indent(indentLevel, ' ');
    std::ostringstream oss;

    oss << indent << block->getName() << ":\n";

    const auto &instructions = block->getInstructions();
    for (const auto &instr : instructions)
    {
        oss << formatInstruction(instr.get(), indentLevel + 2) << "\n";
    }

    return oss.str();
}

// ============================================================================
// 工具函数实现
// ============================================================================

std::string escapeString(const std::string &str)
{
    std::string result;
    result.reserve(str.length() * 2);

    for (char c : str)
    {
        switch (c)
        {
        case '\n':
            result += "\\n";
            break;
        case '\t':
            result += "\\t";
            break;
        case '\r':
            result += "\\r";
            break;
        case '\\':
            result += "\\\\";
            break;
        case '"':
            result += "\\\"";
            break;
        default:
            result += c;
            break;
        }
    }

    return result;
}

std::string unescapeString(const std::string &str)
{
    std::string result;
    result.reserve(str.length());

    for (size_t i = 0; i < str.length(); ++i)
    {
        if (str[i] == '\\' && i + 1 < str.length())
        {
            switch (str[i + 1])
            {
            case 'n':
                result += '\n';
                ++i;
                break;
            case 't':
                result += '\t';
                ++i;
                break;
            case 'r':
                result += '\r';
                ++i;
                break;
            case '\\':
                result += '\\';
                ++i;
                break;
            case '"':
                result += '"';
                ++i;
                break;
            default:
                result += str[i];
                break;
            }
        }
        else
        {
            result += str[i];
        }
    }

    return result;
}

std::vector<std::string> splitString(const std::string &str, char delimiter)
{
    std::vector<std::string> result;
    std::stringstream        ss(str);
    std::string              item;

    while (std::getline(ss, item, delimiter))
    {
        result.push_back(item);
    }

    return result;
}

std::string joinStrings(const std::vector<std::string> &strings, const std::string &separator)
{
    if (strings.empty())
        return "";

    std::ostringstream oss;
    for (size_t i = 0; i < strings.size(); ++i)
    {
        if (i > 0)
            oss << separator;
        oss << strings[i];
    }

    return oss.str();
}

bool isValidImmediate(int64_t value, int bitWidth)
{
    if (bitWidth <= 0 || bitWidth > 64)
        return false;

    int64_t minValue = -(1LL << (bitWidth - 1));
    int64_t maxValue = (1LL << (bitWidth - 1)) - 1;

    return value >= minValue && value <= maxValue;
}

bool isPowerOfTwo(int64_t value)
{
    return value > 0 && (value & (value - 1)) == 0;
}

int64_t alignTo(int64_t value, int64_t alignment)
{
    if (alignment <= 0)
        return value;
    return ((value + alignment - 1) / alignment) * alignment;
}

size_t hashOperand(const MachineOperand &operand)
{
    size_t hash = std::hash<int> {}(static_cast<int>(operand.getType()));

    switch (operand.getType())
    {
    case OperandType::Register:
        hash ^= std::hash<int> {}(operand.getRegister()) << 1;
        break;
    case OperandType::Immediate:
        hash ^= std::hash<int64_t> {}(operand.getImmediate()) << 1;
        break;
    case OperandType::MemoryAddress:
        hash ^= std::hash<int> {}(operand.getMemoryOffset()) << 1;
        break;
    case OperandType::GlobalSymbol:
        hash ^= std::hash<std::string> {}(operand.getSymbolName()) << 1;
        break;
    case OperandType::BasicBlockLabel:
        hash ^= std::hash<void *> {}(operand.getTargetBlock()) << 1;
        break;
    }

    return hash;
}

size_t hashInstruction(const MachineInstruction *instruction)
{
    if (!instruction)
        return 0;

    size_t hash = std::hash<int> {}(static_cast<int>(instruction->getOpcode()));

    const auto &operands = instruction->getOperands();
    for (const auto &operand : operands)
    {
        hash ^= hashOperand(operand) << 1;
    }

    return hash;
}

} // namespace MIR
