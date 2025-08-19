#pragma once

#include "range.h"
#include <cassert>
#include <cstdint>
#include <iostream>
#include <iterator>
#include <list>
#include <map>
#include <set>
#include <memory>
#include <ostream>
#include <string>
#include "utils/Debug.h"
#include <type_traits>
#include <vector>
#include <algorithm>
#include "utils/Register.h"

namespace sysy
{

/*!
 * \defgroup type Types
 * The SysY type system is quite simple.
 * 1. The base class `Type` is used to represent all primitive scalar types,
 * include `int`, `float`, `void`, and the label type representing branch
 * targets.
 * 2. `PointerType` and `FunctionType` derive from `Type` and represent pointer
 * type and function type, respectively.
 *
 * NOTE `Type` and its derived classes have their ctors declared as 'protected'.
 * Users must use Type::getXXXType() methods to obtain `Type` pointers.
 * @{
 */

/*!
 * `Type` is used to represent all primitive scalar types,
 * include `int`, `float`, `void`, and the label type representing branch
 * targets
 */
class Type
{
public:
    enum Kind
    {
        kI1,
        kI32,
        kFloat,
        kVoid,
        kLabel,
        kPointer,
        kFunction,
        kBool,
        kArray, //新加的
    };
    Kind kind;

protected:
    Type(Kind kind)
        : kind(kind)
    {
    }
    virtual ~Type() = default;

public:
    static Type *getI1Type();
    static Type *getI32Type();
    static Type *getFloatType();
    static Type *getVoidType();
    static Type *getLabelType();
    static Type *getPointerType(Type *baseType);
    static Type *getFunctionType(Type *returnType, const std::vector<Type *> &paramTypes = {});
    static Type *getArrayType(Type *baseType, const std::vector<size_t> &dims = {});

public:
    Kind getKind() const
    {
        return kind;
    }
    bool isI1() const
    {
        return kind == kI1;
    }
    bool isI32() const
    {
        return kind == kI32;
    }
    bool isInt() const
    {
        return kind == kI32;
    }
    bool isFloat() const
    {
        return kind == kFloat;
    }
    bool isVoid() const
    {
        return kind == kVoid;
    }
    bool isLabel() const
    {
        return kind == kLabel;
    }
    bool isPointer() const
    {
        return kind == kPointer;
    }
    bool isFunction() const
    {
        return kind == kFunction;
    }
    bool isIntOrFloat() const
    {
        return kind == kI32 or kind == kFloat;
    }
    bool isArray() const
    {
        return kind == kArray;
    }

    int                                                                     getSize() const;
    template <typename T> std::enable_if_t<std::is_base_of_v<Type, T>, T *> as() const
    {
        return dynamic_cast<T *>(const_cast<Type *>(this));
    }
    void print(std::ostream &os) const;
}; // class Type

//! Pointer type
class PointerType : public Type
{
protected:
    Type *baseType;

protected:
    PointerType(Type *baseType)
        : Type(kPointer)
        , baseType(baseType)
    {
    }

public:
    static PointerType *get(Type *baseType);

public:
    Type *getBaseType() const
    {
        return baseType;
    }
}; // class PointerType

//! Function type
class FunctionType : public Type
{
private:
    Type               *returnType;
    std::vector<Type *> paramTypes;

protected:
    FunctionType(Type *returnType, const std::vector<Type *> &paramTypes = {})
        : Type(kFunction)
        , returnType(returnType)
        , paramTypes(paramTypes)
    {
    }

public:
    static FunctionType *get(Type *returnType, const std::vector<Type *> &paramTypes = {});

public:
    Type *getReturnType() const
    {
        return returnType;
    }
    auto getParamTypes() const
    {
        return make_range(paramTypes);
    }
    int getNumParams() const
    {
        return paramTypes.size();
    }
   
}; // class FunctionType

class ArrayType : public Type
{
private:
    Type               *elemType; // 元素类型，比如 int
    std::vector<size_t> dims; // 每一维的大小

public:
    ArrayType(Type *elemType, const std::vector<size_t> &dims)
        : Type(kArray)
        , elemType(elemType)
        , dims(dims)
    {
    }
    std::vector<size_t> getdims()const{
        return dims;
    }
    bool equals(Type *other) const {
        auto *thisArr = static_cast<const ArrayType*>(this);
        auto *thatArr = static_cast<const ArrayType*>(other);
        return (thisArr->getBaseElementType()== thatArr->getBaseElementType())
            && thisArr->getdims() == thatArr->getdims();
    }
    Type *getElementType() const {
        if (dims.size() <= 1) {
            return elemType;  // 最后一维，返回基础类型
        } else {
            // 返回去掉第一维后的数组类型
            std::vector<size_t> innerDims(dims.begin() + 1, dims.end());
            return ArrayType::get(elemType, innerDims);
        }
    }
    
    Type *getBaseElementType() const {
        return elemType;  // 直接返回最内层类型
    }
    const std::vector<size_t> &getDimensions() const
    {
        return dims;
    }

    static ArrayType *get(Type *elemType, const std::vector<size_t> &dims)
    {
        return new ArrayType(elemType, dims);
    }

    static bool classof(const Type *type)
    {
        return type->getKind() == kArray;
    }
};

/*!
 * @}
 */

/*!
 * \defgroup ir IR
 *
 * The SysY IR is an instruction level language. The IR is orgnized
 * as a four-level tree structure, as shown below
 *
 * \dotfile ir-4level.dot IR Structure
 *
 * - `Module` corresponds to the top level "CompUnit" syntax structure
 * - `GlobalValue` corresponds to the "Decl" syntax structure
 * - `Function` corresponds to the "FuncDef" syntax structure
 * - `BasicBlock` is a sequence of instructions without branching. A `Function`
 *   made up by one or more `BasicBlock`s.
 * - `Instruction` represents a primitive operation on values, e.g., add or sub.
 *
 * The fundamental data concept in SysY IR is `Value`. A `Value` is like
 * a register and is used by `Instruction`s as input/output operand. Each value
 * has an associated `Type` indicating the data type held by the value.
 *
 * Most `Instruction`s have a three-address signature, i.e., there are at most 2
 * input values and at most 1 output value.
 *
 * The SysY IR adots a Static-Single-Assignment (SSA) design. That is, `Value`
 * is defined (as the output operand ) by some instruction, and used (as the
 * input operand) by other instructions. While a value can be used by multiple
 * instructions, the `definition` occurs only once. As a result, there is a
 * one-to-one relation between a value and the instruction defining it. In other
 * words, any instruction defines a value can be viewed as the defined value
 * itself. So `Instruction` is also a `Value` in SysY IR. See `Value` for the
 * type hierachy.
 *
 * @{
 */

class User;
class Value;

//! `Use` represents the relation between a `Value` and its `User`
class Use
{
private:
    //! the position of value in the user's operands, i.e.,
    //! user->getOperands[index] == value
    int    index;
    User  *user;
    Value *value;

public:
    Use() = default;
    Use(int index, User *user, Value *value)
        : index(index)
        , user(user)
        , value(value)
    {
    }
    //~Use();
public:
    int getIndex() const
    {
        return index;
    }
    User *getUser() const
    {
        return user;
    }
    Value *getValue() const
    {
        return value;
    }
    void setIndex(int newIndex)
    {
        index = newIndex;
    }
    void setValue(Value *newValue)
    {
        this->value = newValue;
    }
}; // class Use

template <typename T> inline std::enable_if_t<std::is_base_of_v<Value, T>, bool> isa(const Value *value)
{
    return T::classof(value);
}

template <typename T> inline std::enable_if_t<std::is_base_of_v<Value, T>, T *> dyncast(Value *value)
{
    return isa<T>(value) ? static_cast<T *>(value) : nullptr;
}

template <typename T> inline std::enable_if_t<std::is_base_of_v<Value, T>, const T *> dyncast(const Value *value)
{
    return isa<T>(value) ? static_cast<const T *>(value) : nullptr;
}

//! The base class of all value types
class Value
{
public:
    enum Kind : uint64_t
    {
        kInvalid,
        // Instructions
        // Binary
        kAdd = 0x1UL << 0,
        kSub = 0x1UL << 1,
        kMul = 0x1UL << 2,
        kDiv = 0x1UL << 3,
        kRem = 0x1UL << 4,
        // Bitwise operations
        kAnd = 0x1UL << 11,
        kOr = 0x1UL << 12,
        kXor = 0x1UL << 13,
        kShl = 0x1UL << 14,
        kAShr = 0x1UL << 15,  // Arithmetic shift right
        kLShr = 0x1UL << 16,  // Logical shift right
        kICmpEQ = 0x1UL << 5,
        kICmpNE = 0x1UL << 6,
        kICmpLT = 0x1UL << 7,
        kICmpGT = 0x1UL << 8,
        kICmpLE = 0x1UL << 9,
        kICmpGE = 0x1UL << 10,
        kFAdd = 0x1UL << 17,
        kFSub = 0x1UL << 18,
        kFMul = 0x1UL << 19,
        kFDiv = 0x1UL << 20,
        kFRem = 0x1UL << 21,
        kFCmpEQ = 0x1UL << 22,
        kFCmpNE = 0x1UL << 23,
        kFCmpLT = 0x1UL << 24,
        kFCmpGT = 0x1UL << 25,
        kFCmpLE = 0x1UL << 26,
        kFCmpGE = 0x1UL << 27,
        // Unary
        kNeg = 0x1UL << 28,
        kNot = 0x1UL << 29,
        kFNeg = 0x1UL << 30,
        kFtoI = 0x1UL << 31,
        kIToF = 0x1UL << 32,
        // call
        kCall = 0x1UL << 33,
        // terminator
        kCondBr = 0x1UL << 34,
        kBr = 0x1UL << 35,
        kReturn = 0x1UL << 36,
        // mem op
        kAlloca = 0x1UL << 37,
        kLoad = 0x1UL << 38,
        kStore = 0x1UL << 39,
        kFirstInst = kAdd,
        kLastInst = kStore,
        // others
        kArgument = 0x1UL << 40,
        kBasicBlock = 0x1UL << 41,
        kFunction = 0x1UL << 42,
        kConstant = 0x1UL << 43,
        kGlobal = 0x1UL << 44,
        kGetElementPtr = 0x1UL << 45,
        kPhi = 0x1UL << 46,
        kZext = 0x1UL << 47,
        kMemset = 0x1UL << 48,
        kUnreachable = 0x1UL << 49,
    };

protected:
    Kind             kind;
    Type            *type;
    std::string      name;
    std::list<Use *> uses;

protected:
    Value(Kind kind, Type *type, const std::string &name = "")
        : kind(kind)
        , type(type)
        , name(name)
        , uses()
    {
    }

public:
    virtual ~Value() = default;

public:
    Kind getKind() const
    {
        return kind;
    }
    static bool classof(const Value *)
    {
        return true;
    }

public:
    Type *getType() const
    {
        if (type == nullptr) {
            //std::cerr << "[IR] getType() failed: this=" << this;
            if (this && this->hasName()) std::cerr << " name=" << this->getName();
            //std::cerr << " kind=" << this->getKind()<< std::endl;
        }
        assert(type != nullptr && "Value::getType() type为nullptr");
        return type;
    }
    const std::string &getName() const
    {
        return name;
    }
    void setName(const std::string &n)
    {
        name = n;
    }
    bool hasName() const
    {
        return not name.empty();
    }
    bool isI1() const
    {
        return type->isI1();
    }
    bool isBool() const
    {
        return type->isI1();
    }
    bool isI32() const
    {
        return type->isI32();
    }
    bool isInt() const
    {
        return type->isI32();
    }
    bool isFloat() const
    {
        return type->isFloat();
    }
    bool isPointer() const
    {
        return type->isPointer();
    }
    bool isArray() const
    {
        return type->isArray();
    }
    const std::list<Use *> &getUses()
    {
        return uses;
    }
    void addUse(Use *use)
    {
        uses.push_back(use);
    }
    void replaceAllUsesWith(Value *value);
    void printUses(){
        for (auto u : uses) {
            std::cout << "use=" << u << " user=" << u->getUser() << " value=" << u->getValue() << " index=" << u->getIndex() << std::endl;    
        }
    }
    void removeUse(Use *use)
    {
        if (!use) return;

        // 检查 use 是否悬空
        if (use->getValue() != this) {
            //std::cerr << "[WARNING] removeUse: Use's value does not match this Value! Skipping." << std::endl;
            return;
        }

        auto it = std::find(uses.begin(), uses.end(), use);
        if (it == uses.end()) {
            // 不再abort，而是输出警告并继续
            //std::cerr << "[WARNING] removeUse: use 不在 uses 容器里! use=" << use << " 可能已经被删除" << std::endl;
            return;
        }
        uses.remove(use);
    }
    bool isConstant() const;

public:
    virtual void print(std::ostream &os) const {(void)os;}

    // 新增：断开所有 use
    void dropAllUses();
}; // class Value

class ConstantValue : public Value
{
protected:
    union
    {
        int   iScalar;
        float fScalar;
        bool  bScalar; // 添加布尔值支持
    };

public:
    ConstantValue(int value)
        : Value(kConstant, Type::getI32Type(), "const_" + std::to_string(value))
        , iScalar(value)
    {
    }
    ConstantValue(float value)
        : Value(kConstant, Type::getFloatType(), "const_" + std::to_string(value))
        , fScalar(value)
    {
    }
    ConstantValue(bool value) // 添加布尔构造函数
        : Value(kConstant, Type::getI1Type(), "const_" + std::to_string(value))
        , bScalar(value)
    {
    }

public:
    static ConstantValue *get(int value);
    static ConstantValue *get(float value);
    static ConstantValue *get(bool value);

public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kConstant;
    }

public:
    int getInt() const
    {
        assert(isI32() || isInt());
        return iScalar;
    }
    float getFloat() const
    {
        assert(isFloat());
        return fScalar;
    }
    bool getBool() const // 添加获取布尔值的方法
    {
        assert(isI1());
        return bScalar;
    }
    bool getValue() const // 通用获取值方法
    {
        if (isI1())
            return bScalar;
        if (isI32())
            return iScalar != 0;
        if (isFloat())
            return fScalar != 0.0f;
        return false;
    }

    // 判断常量是否为零
    bool isZero() const {
        if (isI1()) return bScalar == false;
        if (isI32() || isInt()) return iScalar == 0;
        if (isFloat()) return fScalar == 0.0f;
        return false;
    }

public:
    void print(std::ostream &os) const override;
}; // class ConstantValue

/*!
 * Static constants known at compile time.
 *
 * `ConstantValue`s are not defined by instructions, and do not use any other
 * `Value`s. It's type is either `int` or `float`.
 */
class ConstantArrayValue : public Value
{
protected:
    std::vector<Value *> elements; // Stores individual elements
    std::vector<size_t>  dims; // Stores the dimensions of the array

protected:
    ConstantArrayValue(Type *type, const std::vector<Value *> &elems, const std::vector<size_t> &dimensions)
        : Value(kConstant, type, "")
        , elements(elems)
        , dims(dimensions)
    {
    }

public:
    static ConstantArrayValue *get(Type *elemType, const std::vector<Value *> &elems, const std::vector<size_t> &dims)
    {
        // Here we create a pointer type for the array, or a custom array type if needed
        Type *arrayType = Type::getPointerType(elemType);
        return new ConstantArrayValue(arrayType, elems, dims);
    }

public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kConstant && dynamic_cast<const ConstantArrayValue *>(value) != nullptr;
    }

public:
    const std::vector<Value *> &getElements() const
    {
        return elements;
    }

    const std::vector<size_t> &getDims() const
    {
        return dims;
    }

public:
    void print(std::ostream &os) const override {
        printArray(os, 0, 0);
    }

    void printArray(std::ostream &os, size_t pos, size_t depth) const;

    // 计算当前维度的偏移量
    size_t getOffsetForDimension(size_t depth) const
    {
        size_t offset = 1;
        for (size_t i = depth + 1; i < dims.size(); ++i)
        {
            offset *= dims[i];
        }
        return offset;
    }

}; // class ConstantArrayValue

class BasicBlock;
/*!
 * Arguments of `BasicBlock`s.
 *
 * SysY IR is an SSA language, however, it does not use PHI instructions as in
 * LLVM IR. `Value`s from different predecessor blocks are passed explicitly as
 * block arguments. This is also the approach used by MLIR.
 * NOTE that `Function` does not own `Argument`s, function arguments are
 * implemented as its entry block's arguments.
 */

class Argument : public Value
{
protected:
    BasicBlock *block;
    int         index;

public:
    Argument(Type *type, BasicBlock *block, int index, const std::string &name = "");

public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kConstant;
    }

public:
    BasicBlock *getParent() const
    {
        return block;
    }
    int getIndex() const
    {
        return index;
    }

public:
    void print(std::ostream &os) const override;
};

class Instruction;
class Function;
/*!
 * The container for `Instruction` sequence.
 *
 * `BasicBlock` maintains a list of `Instruction`s, with the last one being
 * a terminator (branch or return). Besides, `BasicBlock` stores its arguments
 * and records its predecessor and successor `BasicBlock`s.
 */
class BasicBlock : public Value {
    friend class Function;

public:
    using inst_list = std::list<std::unique_ptr<Instruction>>;
    using iterator = inst_list::iterator;
    using arg_list = std::vector<std::unique_ptr<Argument>>;
    using block_list = std::vector<BasicBlock *>;

protected:
    Function  *parent;
    inst_list  instructions;
    arg_list   arguments;
    block_list successors;
    block_list predecessors;

protected:
    // 原有的构造函数（依赖函数）
    explicit BasicBlock(Function *parent, const std::string &name = "");

public:
    // 新增：独立构造函数（不依赖函数）
    explicit BasicBlock(const std::string &name = "") 
        : Value(kBasicBlock, Type::getLabelType(), name), parent(nullptr) {}

    static bool classof(const Value *value) {
        return value->getKind() == kBasicBlock;
    }

public:
    // 新增：设置父函数的方法
    void setParent(Function *func) {
        parent = func;
    }

    // 新增：检查是否已经有父函数
    bool hasParent() const {
        return parent != nullptr;
    }

    size_t getNumInstructions() const {
        return instructions.size();
    }

    size_t getNumArguments() const {
        return arguments.size();
    }

    size_t getNumPredecessors() const {
        return predecessors.size();
    }

    size_t getNumSuccessors() const {
        return successors.size();
    }

    Function *getParent() const {
        return parent;
    }

    inst_list &getInstructions() {
        return instructions;
    }

    // 新增：参考实现需要的insts()方法
    inst_list &insts() {
        return instructions;
    }

    const inst_list &insts() const {
        return instructions;
    }

    auto getArguments() const {
        return make_range(arguments);
    }

    block_list &getPredecessors() {
        return predecessors;
    }

    block_list &getSuccessors() {
        return successors;
    }

    iterator begin() {
        return instructions.begin();
    }

    iterator end() {
        return instructions.end();
    }

    iterator terminator() {
        return std::prev(end());
    }

    // 新增：获取终止指令
    Instruction* getTerminator() {
        if (instructions.empty()) return nullptr;
        return instructions.back().get();
    }

    // 新增：清除所有前驱
    void clearPredecessors() {
        predecessors.clear();
    }

    // 新增：清除所有后继
    void clearSuccessors() {
        successors.clear();
    }

    Argument *createArgument(Type *type, const std::string &name = "") {
        auto arg = new Argument(type, this, arguments.size(), name);
        assert(arg);
        arguments.emplace_back(arg);
        return arguments.back().get();
    }

public:
    void print(std::ostream &os) const override;

    // 添加前驱和后继相关的方法
    void addPredecessor(BasicBlock *pred) {
        if (std::find(predecessors.begin(), predecessors.end(), pred) == predecessors.end()) {
            predecessors.push_back(pred);
        }
    }

    void addSuccessor(BasicBlock *succ) {
        if (std::find(successors.begin(), successors.end(), succ) == successors.end()) {
            successors.push_back(succ);
        }
    }

    void removePredecessor(BasicBlock *pred) {
        auto it = std::find(predecessors.begin(), predecessors.end(), pred);
        if (it != predecessors.end()) {
            predecessors.erase(it);
        }
    }

    void removeSuccessor(BasicBlock *succ) {
        auto it = std::find(successors.begin(), successors.end(), succ);
        if (it != successors.end()) {
            successors.erase(it);
        }
    }

    const std::vector<BasicBlock *> &getPredecessors() const {
        return predecessors;
    }

    const std::vector<BasicBlock *> &getSuccessors() const {
        return successors;
    }

    // 安全删除指令：先断开 use，再从 instructions 列表中移除
    void removeInstructionSafe(Instruction* inst);
}; // class BasicBlock

//! User is the abstract base type of `Value` types which use other `Value` as
//! operands. Currently, there are two kinds of `User`s, `Instruction` and
//! `GlobalValue`.
class User : public Value
{
protected:
    std::list<Use> operands;  // 改用std::list替代std::vector

protected:
    User(Kind kind, Type *type, const std::string &name = "")
        : Value(kind, type, name)
        , operands()
    {
    }

public:
    using use_iterator = std::list<Use>::const_iterator;
    struct operand_iterator : public std::list<Use>::const_iterator
    {
        using Base = std::list<Use>::const_iterator;
        operand_iterator(const Base &iter)
            : Base(iter)
        {
        }
        using value_type = Value *;
        value_type operator->()
        {
            return Base::operator*().getValue();
        }
        value_type operator*()
        {
            return Base::operator*().getValue();
        }
    };

public:
    int getNumOperands() const
    {
        return operands.size();
    }
    operand_iterator operand_begin() const
    {
        return operands.begin();
    }
    operand_iterator operand_end() const
    {
        return operands.end();
    }
    auto getOperands() const
    {
        return make_range(operand_begin(), operand_end());
    }
    Value *getOperand(int index) const
    {
        auto it = operands.begin();
        std::advance(it, index);
        return it->getValue();
    }
    
    // 单个添加操作数
    void addOperand(Value *value)
    {
        operands.emplace_back(operands.size(), this, value);
        value->addUse(&operands.back());
    }
    
    // 批量添加操作数
    void addOperands(const std::vector<Value*>& values)
    {
        size_t start_index = operands.size();
        for (size_t i = 0; i < values.size(); ++i) {
            operands.emplace_back(start_index + i, this, values[i]);
            values[i]->addUse(&operands.back());
        }
    }
    
    void setOperand(int index, Value *value);
    //void replaceOperand(int index, Value *value);
    void removeOperand(int index);
    void clearAllOperands();
}; // class User

/*!
 * Base of all concrete instruction types.
 */
class Instruction : public User
{

public:
    // 添加分支指令相关的成员函数
    BasicBlock *getTrueBlock() const
    {
        if (kind == kCondBr && getNumOperands() >= 2)
        {
            return dyncast<BasicBlock>(getOperand(1));
        }
        return nullptr;
    }

    BasicBlock *getFalseBlock() const
    {
        if (kind == kCondBr && getNumOperands() >= 3)
        {
            return dyncast<BasicBlock>(getOperand(2));
        }
        return nullptr;
    }

    BasicBlock *getTargetBlock() const
    {
        if (kind == kBr && getNumOperands() >= 1)
        {
            return dyncast<BasicBlock>(getOperand(0));
        }
        return nullptr;
    }

    // 获取操作码名称（用于调试）
    std::string getOpcodeName() const
    {
        switch (kind)
        {
        case kAdd:
            return "add";
        case kSub:
            return "sub";
        case kMul:
            return "mul";
        case kDiv:
            return "sdiv";
        case kRem:
            return "rem";
        case kLoad:
            return "load";
        case kStore:
            return "store";
        case kCall:
            return "call";
        case kBr:
            return "br";
        case kCondBr:
            return "condbr";
        case kReturn:
            return "ret";
        case kAlloca:
            return "alloca";
        case kGetElementPtr:
            return "getelementptr";
        // 添加其他操作码...
        case kPhi:
            return "phi";
        default:
            return "unknown";
        }
    }

protected:
    Kind        kind;
    BasicBlock *parent;

protected:
    Instruction(Kind kind, Type *type, BasicBlock *parent = nullptr, const std::string &name = "");

public:
    static bool classof(const Value *value)
    {
        return value->getKind() >= kFirstInst and value->getKind() <= kLastInst;
    }

public:
    Kind getKind() const
    {
        return kind;
    }
    BasicBlock *getParent() const
    {
        return parent;
    }
    Function *getFunction() const
    {
        return parent->getParent();
    }
    void setParent(BasicBlock *bb)
    {
        parent = bb;
    }

    bool isBinary() const
    {
        static constexpr uint64_t BinaryOpMask = (kAdd | kSub | kMul | kDiv | kRem) | (kICmpEQ | kICmpNE | kICmpLT | kICmpGT | kICmpLE | kICmpGE)
            | (kFAdd | kFSub | kFMul | kFDiv | kFRem) | (kFCmpEQ | kFCmpNE | kFCmpLT | kFCmpGT | kFCmpLE | kFCmpGE);
        return kind & BinaryOpMask;
    }
    bool isUnary() const
    {
        static constexpr uint64_t UnaryOpMask = kNeg | kNot | kFNeg | kFtoI | kIToF;
        return kind & UnaryOpMask;
    }
    bool isMemory() const
    {
        static constexpr uint64_t MemoryOpMask = kAlloca | kLoad | kStore;
        return kind & MemoryOpMask;
    }
    bool isTerminator() const
    {
        static constexpr uint64_t TerminatorOpMask = kCondBr | kBr | kReturn;
        return kind & TerminatorOpMask;
    }
    bool isCmp() const
    {
        static constexpr uint64_t CmpOpMask
            = (kICmpEQ | kICmpNE | kICmpLT | kICmpGT | kICmpLE | kICmpGE) | (kFCmpEQ | kFCmpNE | kFCmpLT | kFCmpGT | kFCmpLE | kFCmpGE);
        return kind & CmpOpMask;
    }
    bool isBranch() const
    {
        static constexpr uint64_t BranchOpMask = kBr | kCondBr;
        return kind & BranchOpMask;
    }
    bool isCommutative() const
    {
        static constexpr uint64_t CommutativeOpMask = kAdd | kMul | kICmpEQ | kICmpNE | kFAdd | kFMul | kFCmpEQ | kFCmpNE;
        return kind & CommutativeOpMask;
    }
    bool isUnconditional() const
    {
        return kind == kBr;
    }
    bool isConditional() const
    {
        return kind == kCondBr;
    }

    bool deleted = false; // 新增，防止多次删除
}; // class Instruction

class Function;
//! Function call instruction
class CallInst : public Instruction
{
    friend class IRBuilder;
protected:
    CallInst(Function *callee, const std::vector<Value *> &args = {}, BasicBlock *parent = nullptr, const std::string &name = "");
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kCall;
    }
    Function *getCallee() const;
    auto getArguments() const
    {
        return make_range(std::next(operand_begin()), operand_end());
    }
    void print(std::ostream &os) const override;
}; // class CallInst

//! Unary instruction, includes '!', '-' and type conversion
class UnaryInst : public Instruction
{
    friend class IRBuilder;
protected:
    UnaryInst(Kind kind, Type *type, Value *operand, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kind, type, parent, name)
    {
        addOperand(operand);
    }
public:
    static bool classof(const Value *value)
    {
        return Instruction::classof(value) and static_cast<const Instruction *>(value)->isUnary();
    }
    Value *getOperand() const
    {
        return User::getOperand(0);
    }
    void print(std::ostream &os) const override;
}; // class UnaryInst

//! Binary instruction, e.g., arithmetic, relation, logic, etc.
class BinaryInst : public Instruction
{
    friend class IRBuilder;
protected:
    BinaryInst(Kind kind, Type *type, Value *lhs, Value *rhs, BasicBlock *parent, const std::string &name = "")
        : Instruction(kind, type, parent, name)
    {
        addOperand(lhs);
        addOperand(rhs);
    }
public:
    static bool classof(const Value *value)
    {
        return Instruction::classof(value) and static_cast<const Instruction *>(value)->isBinary();
    }
    Value *getLhs() const
    {
        return getOperand(0);
    }
    Value *getRhs() const
    {
        return getOperand(1);
    }
    void print(std::ostream &os) const override;
}; // class BinaryInst

//! Return instruction
class ReturnInst : public Instruction
{
    friend class IRBuilder;
protected:
    ReturnInst(Value *value = nullptr, BasicBlock *parent = nullptr)
        : Instruction(kReturn, Type::getVoidType(), parent, "")
    {
        if (value)
            addOperand(value);
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kReturn;
    }
    bool hasReturnValue() const
    {
        return not operands.empty();
    }
    Value *getReturnValue() const
    {
        return hasReturnValue() ? getOperand(0) : nullptr;
    }
    void print(std::ostream &os) const override;
}; // class ReturnInst

//! Unconditional branch instruction
class UncondBrInst : public Instruction
{
    friend class IRBuilder;
protected:
    UncondBrInst(BasicBlock *block, std::vector<Value *> args, BasicBlock *parent = nullptr)
        : Instruction(Value::kBr, Type::getVoidType(), parent, "")
    {
        // 移除断言，允许跳转到有参数的基本块而不传递参数
        // 这在尾递归优化中是需要的，参数通过PHI节点传递
        // assert(block->getNumArguments() == args.size());
        addOperand(block);
        addOperands(args);
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == Value::kBr;
    }
    BasicBlock *getBlock() const
    {
        return dyncast<BasicBlock>(getOperand(0));
    }
    auto getArguments() const
    {
        return make_range(std::next(operand_begin()), operand_end());
    }
    void print(std::ostream &os) const override;
}; // class UncondBrInst

//! Conditional branch instruction
class CondBrInst : public Instruction
{
    friend class IRBuilder;
protected:
    CondBrInst(Value *condition, BasicBlock *thenBlock, BasicBlock *elseBlock, const std::vector<Value *> &thenArgs,
        const std::vector<Value *> &elseArgs, BasicBlock *parent = nullptr)
        : Instruction(Value::kCondBr, Type::getVoidType(), parent, "")
    {
        assert(thenBlock->getNumArguments() == thenArgs.size() and elseBlock->getNumArguments() == elseArgs.size());
        addOperand(condition);
        addOperand(thenBlock);
        addOperand(elseBlock);
        addOperands(thenArgs);
        addOperands(elseArgs);
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == Value::kCondBr;
    }
    Value *getCondition() const
    {
        return getOperand(0);
    }
    BasicBlock *getThenBlock() const
    {
        return dyncast<BasicBlock>(getOperand(1));
    }
    BasicBlock *getElseBlock() const
    {
        return dyncast<BasicBlock>(getOperand(2));
    }
    auto getThenArguments() const
    {
        auto begin = std::next(operand_begin(), 3);
        auto end = std::next(begin, getThenBlock()->getNumArguments());
        return make_range(begin, end);
    }
    auto getElseArguments() const
    {
        auto begin = std::next(operand_begin(), 3 + getThenBlock()->getNumArguments());
        auto end = operand_end();
        return make_range(begin, end);
    }
    void print(std::ostream &os) const override;
}; // class CondBrInst

//! Stack memory allocation instruction (for non-global variable declaration)
class AllocaInst : public Instruction
{
    friend class IRBuilder;
protected:
    AllocaInst(Type *type, const std::vector<Value *> &dims = {}, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kAlloca, type, parent, name)
    {
        addOperands(dims);
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kAlloca;
    }
    int getNumDims() const
    {
        return getNumOperands();
    }
    auto getDims() const
    {
        return getOperands();
    }
    Value *getDim(int index)
    {
        return getOperand(index);
    }
    Value *getdim(int index) const
    {
        return getOperand(index);
    }
    void print(std::ostream &os) const override;
}; // class AllocaInst

//! Load instruction: load a value from memory address specified by a pointer value
class LoadInst : public Instruction
{
    friend class IRBuilder;
protected:
    LoadInst(Value *pointer, const std::vector<Value *> &indices = {}, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kLoad, pointer->getType()->as<PointerType>()->getBaseType(), parent, name)
    {
        if (pointer) {
            addOperand(pointer);
        }
        if (!indices.empty()) {
            addOperands(indices);
        }
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kLoad;
    }
    int getNumIndices() const
    {
        return getNumOperands() - 1;
    }
    Value *getPointer() const
    {
        return getOperand(0);
    }
    auto getIndices() const
    {
        return make_range(std::next(operand_begin()), operand_end());
    }
    Value *getIndex(int index) const
    {
        return getOperand(index + 1);
    }
    void print(std::ostream &os) const override;
}; // class LoadInst

//! Store instruction: store a value to memory address specified by a pointer value
class StoreInst : public Instruction
{
    friend class IRBuilder;
protected:
    StoreInst(Value *value, Value *pointer, const std::vector<Value *> &indices = {}, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kStore, Type::getVoidType(), parent, name)
    {
        addOperand(value);
        addOperand(pointer);
        if (!indices.empty()) {
            addOperands(indices);
        }
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kStore;
    }
    int getNumIndices() const
    {
        return getNumOperands() - 2;
    }
    Value *getValue() const
    {
        return getOperand(0);
    }
    Value *getPointer() const
    {
        return getOperand(1);
    }
    auto getIndices() const
    {
        return make_range(std::next(operand_begin(), 2), operand_end());
    }
    Value *getIndex(int index) const
    {
        return getOperand(index + 2);
    }
    void print(std::ostream &os) const override;
}; // class StoreInst

//! GetElementPtr instruction: pointer arithmetic for arrays/structs
class GetElementPtrInst : public Instruction
{
    friend class IRBuilder;

protected:
    GetElementPtrInst(Type *resultType, Value * arrPointer, const std::vector<Value *> &indices, const std::vector<size_t> &dims = {},
        const std::vector<size_t> &curDims = {}, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kGetElementPtr, resultType, parent, name)
        , curDims_(curDims)
    {
        addOperand(arrPointer);
        for(auto *index:indices)
        {
            addOperand(index);
        }
        offsetInfo_ = std::make_unique<OffsetInfo>();
        if (!dims.empty()) {
            dims_ = dims;
        } else {
            Type* baseType = arrPointer->getType();
            while (baseType->isPointer()) {
                baseType = baseType->as<PointerType>()->getBaseType();
            }
            if (baseType->isArray()) {
                dims_ = baseType->as<ArrayType>()->getDimensions();
                offsetInfo_->baseElementSize =  baseType->as<ArrayType>()->getBaseElementType()->getSize();
            }
            else{
                offsetInfo_->baseElementSize = baseType->getSize();
            } 
        }
        computeOffsetInfo(); 
    }
        // 预计算的偏移信息结构
    struct OffsetInfo {
        int baseElementSize;
        int constantOffset;                           // 常量偏移总和
        std::vector<std::pair<size_t, int>> varOffsets; // (索引位置, 步长) 对
        
        OffsetInfo() : baseElementSize(4), constantOffset(0) {}

    };
    void computeOffsetInfo() {
        // 获取最基础元素的大小
        int elementSize = offsetInfo_->baseElementSize;
        std::vector<Value *> indices = getIndices();
        
        // 根据 LLVM GEP 语义计算每个索引的步长
        for (size_t i = 0; i < indices.size(); ++i) {
            int stride = elementSize;
            
            // 计算步长：当前索引对应维度之后所有维度的乘积
            if (i == 0) {
                // 第一个索引：整个数组类型的大小
                for (size_t j = 0; j < dims_.size(); ++j) {
                    stride *= dims_[j];
                }
            } else {
                // 后续索引：当前维度之后所有维度的乘积
                size_t dimIndex = i - 1;
                for (size_t j = dimIndex + 1; j < dims_.size(); ++j) {
                    stride *= dims_[j];
                }
            }
            
            if (indices[i]->isConstant()) {
                // 常量索引：累加到常量偏移
                int indexValue = sysy::dyncast<sysy::ConstantValue>(indices[i])->getInt();
                offsetInfo_->constantOffset += indexValue * stride;
            } else {
                // 变量索引：记录步长信息
                offsetInfo_->varOffsets.push_back({i, stride});
            }
        }
    }
public:
    int getIndexStride(size_t indexPos) const {
        for (const auto& varOffset : offsetInfo_->varOffsets) {
            if (varOffset.first == indexPos) {
                return varOffset.second;
            }
        }
        assert(false && "getIndexStride: index not found");
        return 0; // 不应该到达这里
    }
    static bool classof(const Value *value)
    {
        return value->getKind() == kGetElementPtr;
    }
    Value *getArrPointer() const{
        return getOperand(0);
    }
    size_t getNumIndices() const
    {
        return getNumOperands() - 1;
    }
    Value *getIndex(size_t i) const
    {
        return getOperand(i + 1);
    }
    std::vector<Value *> getIndices() const
    {
        std::vector<Value *> result;
        for (int i = 1; i < getNumOperands(); ++i)
        {
            result.push_back(getOperand(i));
        }
        return result;
    }
    const std::vector<size_t> &getDims() const
    {
        return dims_;
    }
    const std::vector<size_t> &getCurDims() const
    {
        return curDims_;
    }
    void print(std::ostream &os) const override;
public:
    std::vector<size_t> dims_;
    std::vector<size_t> curDims_;
    std::unique_ptr<OffsetInfo> offsetInfo_; 
}; // class GetElementPtrInst

//! Memset instruction: memset(i8* <dest>, i8 <val>, i64 <len>, i1 <isvolatile>)
class MemsetInst : public Instruction {
    friend class IRBuilder;
protected:
    MemsetInst(Value* dst, Value* val, Value* len, Value* isVolatile, BasicBlock* parent = nullptr)
        : Instruction(kMemset, Type::getVoidType(), parent, "") {
        addOperand(dst);
        addOperand(val);
        addOperand(len);
        addOperand(isVolatile);
    }
public:
    static bool classof(const Value* value) {
        return value->getKind() == kMemset;
    }
    Value* getDst() const 
    {
         return getOperand(0); 
    }
    Value* getVal() const 
    { 
        return getOperand(1); 
    }
    Value* getLen() const 
    {
         return getOperand(2); 
    }
    Value* getIsVolatile() const 
    {
         return getOperand(3);
    }
    void print(std::ostream& os) const override;
}; // class MemsetInst

//! Phi instruction: SSA value selection based on control flow
class PhiInst : public Instruction
{
    friend class IRBuilder;
    AllocaInst* alloca; // 关联的alloca指令
public:
    PhiInst(Type *type, BasicBlock *parent, const std::string &name = "")
        : Instruction(kPhi, type, parent, name)
    {
    }
    static bool classof(const Value *value)
    {
        return value->getKind() == kPhi;
    }
    void addIncoming(Value *value, BasicBlock *block)
    {
        assert(block != nullptr && "PhiInst::addIncoming: block不能为nullptr!");
        //std::cerr << "[PhiInst::addIncoming] value=" << value << " block=" << block << " (" << (block && block->hasName() ? block->getName() : "unnamed") << ")" << std::endl;
        addOperand(value);
        addOperand(block);
    }
    
    void removeIncomingValue(BasicBlock *block)
    {
        assert(block != nullptr && "PhiInst::removeIncomingValue: block不能为nullptr!");

        for (int i = 0; i < getNumIncomings(); ++i) {
            if (getIncomingBlock(i) == block) {
                removeIncoming(i);
                break;
            }
        }
    }
    int getNumIncomings() const
    {
        return getNumOperands() / 2;
    }
    Value *getIncomingValue(int i) const
    {
        return getOperand(2 * i);
    }
    BasicBlock *getIncomingBlock(int i) const
    {
        return dyncast<BasicBlock>(getOperand(2 * i + 1));
    }
    void setAlloca(AllocaInst* a) { alloca = a; }
    AllocaInst* getAlloca() const { return alloca; }
    void print(std::ostream &os) const override;
    void removeIncoming(int idx);
    void setIncomingValue(int idx, Value* v);
}; // class PhiInst

//! Zero extension instruction: zero extend a value to a wider integer type
class ZextInst : public Instruction {
    friend class IRBuilder;
protected:
    ZextInst(Value *value, Type *targetType, BasicBlock *parent = nullptr, const std::string &name = "")
        : Instruction(kZext, targetType, parent, name)
    {
        addOperand(value);
    }
public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kZext;
    }
    Value *getValue() const
    {
        return getOperand(0);
    }
    Type *getSourceType() const
    {
        return getValue()->getType();
    }
    Type *getTargetType() const
    {
        return getType();
    }
    void print(std::ostream &os) const override;
}; // class ZextInst

class UnreachableInst : public Instruction {
    friend class IRBuilder;
protected:
    UnreachableInst(BasicBlock *parent = nullptr)
        : Instruction(static_cast<Kind>(kUnreachable), Type::getVoidType(), parent, "") {}
public:
    static bool classof(const Value *value) {
        return value->getKind() == kUnreachable;
    }
    void print(std::ostream &os) const override;
}; // class UnreachableInst

class Module;
//! Function definition
class Function : public Value
{
    friend class Module;

protected:
    Function(Module *parent, Type *type, const std::string &name, bool external = false)
        : Value(kFunction, type, name)
        , parent(parent)
        , variableID(0)
        , blocks()
        , external(external)  // 默认不是外部函数
    {
        blocks.emplace_back(new BasicBlock(this, "entry"));
    }

public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kFunction;
    }

public:
    using block_list = std::list<std::unique_ptr<BasicBlock>>;

protected:
    Module    *parent;
    int        variableID;
    int        blockID;
    block_list blocks;
    bool       external;  // 新增：标记是否为外部函数

public:

    bool isExternal() const {
        return external;
    }
    Module *getParent() const{
        return parent;
    }
    
    Type *getReturnType() const
    {
        return getType()->as<FunctionType>()->getReturnType();
    }
    auto getParamTypes() const
    {
        return getType()->as<FunctionType>()->getParamTypes();
    }
    auto getBasicBlocks() const
    {
        return make_range(blocks);
    }
    BasicBlock *getEntryBlock() const
    {
        return blocks.front().get();
    }

    // 新增：设置入口块 - 参考实现需要的API
    void setEntry(BasicBlock *block) {
        if (!block) return;

        // 确保block在blocks列表中
        auto it = std::find_if(blocks.begin(), blocks.end(),
            [block](const std::unique_ptr<BasicBlock>& ptr) {
                return ptr.get() == block;
            });

        if (it != blocks.end()) {
            // 将block移动到第一个位置
            auto blockPtr = std::move(*it);
            blocks.erase(it);
            blocks.push_front(std::move(blockPtr));
        }
    }
    BasicBlock *addBasicBlock(const std::string &name = "")
    {
        auto block = new BasicBlock(this, name);
        blocks.push_back(std::unique_ptr<BasicBlock>(block));
        return blocks.back().get();
    }
     // 新增：添加已创建的基本块
    BasicBlock *addBasicBlock(std::unique_ptr<BasicBlock> block) {
        if (!block) return nullptr;
        
        // 设置父函数
        block->setParent(this);
        
        BasicBlock *ptr = block.get();
        blocks.push_back(std::move(block));
        return ptr;
    }
    // 新增：添加已创建的基本块（裸指针版本，会转换为unique_ptr）
    BasicBlock *addBasicBlock(BasicBlock *block) {
        if (!block) return nullptr;

        // 设置父函数
        block->setParent(this);

        blocks.push_back(std::unique_ptr<BasicBlock>(block));
        return block;
    }

    // 新增：在指定基本块之前插入新基本块
    BasicBlock *insertBasicBlockBefore(BasicBlock *newBlock, BasicBlock *beforeBlock) {
        if (!newBlock || !beforeBlock) return nullptr;

        // 设置父函数
        newBlock->setParent(this);

        // 找到beforeBlock的位置
        auto it = std::find_if(blocks.begin(), blocks.end(),
            [beforeBlock](const std::unique_ptr<BasicBlock>& ptr) {
                return ptr.get() == beforeBlock;
            });

        if (it != blocks.end()) {
            // 在找到的位置之前插入新块
            blocks.insert(it, std::unique_ptr<BasicBlock>(newBlock));
        } else {
            // 如果没找到，就添加到末尾
            blocks.push_back(std::unique_ptr<BasicBlock>(newBlock));
        }

        return newBlock;
    }

    // 新增：按指定顺序重新排列基本块
    void reorderBasicBlocks(const std::vector<BasicBlock*>& newOrder) {
        // 创建新的blocks列表
        block_list newBlocks;
        
        // 按照newOrder的顺序重新排列
        for (BasicBlock* block : newOrder) {
            // 找到对应的unique_ptr
            auto it = std::find_if(blocks.begin(), blocks.end(),
                [block](const std::unique_ptr<BasicBlock>& ptr) {
                    return ptr.get() == block;
                });
            
            if (it != blocks.end()) {
                newBlocks.push_back(std::move(*it));
            }
        }
        
        // 替换原有的blocks
        blocks = std::move(newBlocks);
    }

    // 获取基本块列表
    block_list &getBasicBlockList() {
        return blocks;
    }

    // 新增：参考实现需要的blocks()方法 - 使用不同的名称避免冲突
    block_list &getBlocks() {
        return blocks;
    }

    const block_list &getBlocks() const {
        return blocks;
    }
    void removeBasicBlock(BasicBlock *block)
    {
        assert(block && block->getPredecessors().size() == 0 && block->getSuccessors().size() == 0);
        blocks.remove_if([&](std::unique_ptr<BasicBlock> &b) -> bool { return block == b.get(); });
    }
    int allocateVariableID()
    {
        return RegisterManager::allocateIRRegister();
    }
    int allocateblockID()
    {
        return blockID++;
    }
public:
    void print(std::ostream &os) const override;
}; 

//! Global value declared at file scope
class GlobalValue : public User
{
    friend class Module;

protected:
    Module *parent;
    bool    hasInit;
    bool    isConst;

protected:
    GlobalValue(Module *parent, Type *type, const std::string &name,
            const std::vector<Value *> &dims = {},
            Value *init = nullptr,
            bool isConst = false)
    : User(kGlobal, type, name), parent(parent), hasInit(init), isConst(isConst)
    {
        assert(type->isPointer());

        // Debug: Log the initialization value
        if (init)
        {
            init->print(std::cout);
        }
        else
        {
        }

        addOperands(dims);
        if (init)
        {
            addOperand(init);
        }
    }

public:
    static bool classof(const Value *value)
    {
        return value->getKind() == kGlobal;
    }

public:
    Value *init() const
    {
        return hasInit ? operands.back().getValue() : nullptr;
    }
    int getNumDims() const
    {
        return getNumOperands() - (hasInit ? 1 : 0);
    }
    Value *getDim(int index) const
    {
        return getOperand(index);
    }
    bool isConstant() const
    {
        return isConst;
    }
    bool isInited() const
    {
        return hasInit;
    }
    void setConstant(bool value)
    {
        isConst = value;
    }

public:

    void print(std::ostream &os) const override;
}; // class GlobalValue


// IR模块级别的支持
class IRModule {
private:
   
    
public:
    
};

//! IR unit for representing a SysY compile unit
class Module
{
protected:
    std::vector<std::unique_ptr<Value>>  children;
    std::map<std::string, Function *>    functions;
    std::map<std::string, GlobalValue *> globals;

public:
    Module() = default;

public:
    Function *createFunction(const std::string &name, Type *type, bool isExternal = false)
    {
        if (functions.count(name))
            return nullptr;
        auto func = new Function(this, type, name, isExternal);
        assert(func);
        children.emplace_back(func);
        functions.emplace(name, func);
        return func;
    };

    // 在指定函数之前插入新函数
    Function *createFunctionBefore(const std::string &name, Type *type, Function *beforeFunc, bool isExternal = false)
    {
        if (functions.count(name))
            return nullptr;
        auto func = new Function(this, type, name, isExternal);
        assert(func);

        // 找到 beforeFunc 在 children 中的位置
        auto insertPos = children.end();
        for (auto it = children.begin(); it != children.end(); ++it) {
            if ((*it).get() == beforeFunc) {
                insertPos = it;
                break;
            }
        }

        children.insert(insertPos, std::unique_ptr<Value>(func));
        functions.emplace(name, func);
        return func;
    };

    GlobalValue *createGlobalValue(const std::string &name, Type *type, const std::vector<Value *> &dims = {}, Value *init = nullptr, bool isConst = false)
    {
        if (globals.count(name))
            return nullptr;
        auto global = new GlobalValue(this, type, name, dims, init, isConst);
        assert(global);
        children.emplace_back(global);
        globals.emplace(name, global);
        return global;
    }

    // 在前面插入全局变量的方法
    GlobalValue *createGlobalValueAtFront(const std::string &name, Type *type, const std::vector<Value *> &dims = {}, Value *init = nullptr, bool isConst = false)
    {
        if (globals.count(name))
            return nullptr;
        auto global = new GlobalValue(this, type, name, dims, init, isConst);
        assert(global);

        // 找到第一个非外部函数（即有函数体的函数）的位置，在它之前插入全局变量
        auto insertPos = children.begin();
        for (auto it = children.begin(); it != children.end(); ++it) {
            if ((*it)->getKind() == Value::kFunction) {
                Function* func = static_cast<Function*>((*it).get());
                // 如果是非外部函数（有函数体），在它之前插入
                if (!func->isExternal()) {
                    insertPos = it;
                    break;
                }
            }
        }

        children.insert(insertPos, std::unique_ptr<Value>(global));
        globals.emplace(name, global);
        return global;
    }

    Function *getFunction(const std::string &name) const
    {
        auto result = functions.find(name);
        if (result == functions.end())
            return nullptr;
        return result->second;
    }

    GlobalValue *getGlobalValue(const std::string &name) const
    {
        auto result = globals.find(name);
        if (result == globals.end())
            return nullptr;
        return result->second;
    }

    std::map<std::string, Function *> *getFunctions()
    {
        return &functions;
    }
    
    std::map<std::string, GlobalValue *> *getGlobalValues()
    {
        return &globals;
    }

public:
    void print(std::ostream &os) const;
}; // class Module

/*!
 * @}
 */
inline std::ostream &operator<<(std::ostream &os, const Type &type)
{
    type.print(os);
    return os;
}

// 为Type*添加operator<<重载，让interleave函数能正确输出Type*
inline std::ostream &operator<<(std::ostream &os, const Type *type)
{
    if (type) {
        type->print(os);
    } else {
        os << "null";
    }
    return os;
}

inline std::ostream &operator<<(std::ostream &os, const Value &value)
{
    value.print(os);
    return os;
}

} // namespace sysy
