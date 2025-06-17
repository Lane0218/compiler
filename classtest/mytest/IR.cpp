#include "ir/IR.h"
#include "ir/range.h"
#include <algorithm>
#include <cassert>
#include <cstddef>
#include <functional>
#include <iostream>
#include <iterator>
#include <map>
#include <memory>
#include <ostream>
#include <set>
#include <string>
#include <utility>
#include <vector>
using namespace std;

// 添加 Use::setValue 的实现
void sysy::Use::setValue(Value *newValue) {
    if (value) {
        value->removeUse(this);
    }
    value = newValue;
    if (value) {
        value->addUse(this);
    }
}

// 添加 User::setOperand 和 replaceOperand 的实现
void sysy::User::setOperand(int index, Value *value) {
    assert(index < getNumOperands());
    operands[index].setValue(value);
}

void sysy::User::replaceOperand(int index, Value *value) {
    assert(index < getNumOperands());
    auto &use = operands[index];
    use.getValue()->removeUse(&use);
    use.setValue(value);
}

string funcnames[13]={"getint","getch","getfloat","getarray","getfarray","putint","putch","putfloat","putarray","putfarray","putf","starttime","stoptime"};
int tmp_num=0;

namespace sysy {

template <typename T>
ostream &interleave(ostream &os, const T &container, const string sep = ", ") {
  auto b = container.begin(), e = container.end();
  if (b == e)
    return os;
  os << *b;
  for (b = next(b); b != e; b = next(b))
    os << sep << *b;
  return os;
}

static inline ostream &printVarName(ostream &os, const Value *var) {
  return os << (dyncast<GlobalValue>(var) ? '@' : '%')
            << var->getName();
}
static inline ostream &printBlockName(ostream &os, const BasicBlock *block) {
  return os << block->getName();
}
static inline ostream &printFunctionName(ostream &os, const Function *fn) {
  return os << '@' << fn->getName();
}
static inline ostream &printOperand(ostream &os, const Value *value) {
  auto constant = dyncast<ConstantValue>(value);
  if (constant) {
    constant->print(os);
    return os;
  }
  return printVarName(os, value);
}

//===----------------------------------------------------------------------===//
// Types
//===----------------------------------------------------------------------===//

Type *Type::getI1Type() {
  static Type i1Type(kI1);
  return &i1Type;
}

Type *Type::getI32Type() {
  static Type i32Type(kI32);
  return &i32Type;
}

Type *Type::getFloatType() {
  static Type floatType(kFloat);
  return &floatType;
}

Type *Type::getVoidType() {
  static Type voidType(kVoid);
  return &voidType;
}

Type *Type::getLabelType() {
  static Type labelType(kLabel);
  return &labelType;
}

Type *Type::getPointerType(Type *baseType) {
  // forward to PointerType
  return PointerType::get(baseType);
}

Type *Type::getFunctionType(Type *returnType,
                            const vector<Type *> &paramTypes) {
  // forward to FunctionType
  return FunctionType::get(returnType, paramTypes);
}

Type *Type::getArrayType(Type *baseType, const vector<size_t> &dims) {
  return ArrayType::get(baseType, dims);
}

int Type::getSize() const {
  switch (kind) {
  case kI1:
    return 1;
  case kI32:
    return 4;
  case kFloat:
    return 4;
  case kLabel:
  case kPointer:
  case kFunction:
    return 8;
  case kVoid:
    return 0;
  }
  return 0;
}

void Type::print(ostream &os) const {
  auto kind = getKind();
  switch (kind) {
  case kI1:
    os << "i1";
    break;
  case kI32:
    os << "i32";
    break;
  case kFloat:
    os << "float";
    break;
  case kVoid:
    os << "void";
    break;
  case kPointer:
    static_cast<const PointerType *>(this)->getBaseType()->print(os);
    os << "*";
    break;
  case kFunction:
    static_cast<const FunctionType *>(this)->getReturnType()->print(os);
    os << "(";
    interleave(os, static_cast<const FunctionType *>(this)->getParamTypes());
    os << ")";
    break;
  case kArray: {
      const ArrayType* arrayType = static_cast<const ArrayType*>(this);
      for (auto dim : arrayType->getDimensions()) {
          os << "[" << dim << " x ";
      }
      arrayType->getBaseElementType()->print(os);
      for (size_t i = 0; i < arrayType->getDimensions().size(); ++i) {
          os << "]";
      }
      break;
  }
  case kLabel:
  default:
    cerr << "Unexpected type!\n";
    break;
  }
}

PointerType *PointerType::get(Type *baseType) {
  static std::map<Type *, std::unique_ptr<PointerType>> pointerTypes;
  auto iter = pointerTypes.find(baseType);
  if (iter != pointerTypes.end())
    return iter->second.get();
  auto type = new PointerType(baseType);
  assert(type);
  auto result = pointerTypes.emplace(baseType, type);
  return result.first->second.get();
}

FunctionType *FunctionType::get(Type *returnType,
                                const std::vector<Type *> &paramTypes) {
  static std::set<std::unique_ptr<FunctionType>> functionTypes;
  auto iter =
      std::find_if(functionTypes.begin(), functionTypes.end(),
                   [&](const std::unique_ptr<FunctionType> &type) -> bool {
                     if (returnType != type->getReturnType() or
                         paramTypes.size() != type->getParamTypes().size())
                       return false;
                     return std::equal(paramTypes.begin(), paramTypes.end(),
                                       type->getParamTypes().begin());
                   });
  if (iter != functionTypes.end())
    return iter->get();
  auto type = new FunctionType(returnType, paramTypes);
  assert(type);
  auto result = functionTypes.emplace(type);
  return result.first->get();
}

void Value::replaceAllUsesWith(Value *value) {
  // 基本参数检查
  if (!value) {
    std::cerr << "错误：新值为空指针！" << std::endl;
    return;
  }

  std::cout << "开始替换所有使用点..." << std::endl;
  std::cout << "当前值: " << (hasName() ? getName() : "未命名") << std::endl;
  std::cout << "新值: " << (value->hasName() ? value->getName() : "未命名") << std::endl;
  std::cout << "使用点数量: " << uses.size() << std::endl;
  
  // 创建使用点的副本，因为替换过程中可能会修改uses列表
  std::vector<Use*> usesCopy;
  for (auto &use : uses) {
    if (!use) {
      std::cerr << "警告：发现空的使用点" << std::endl;
      continue;
    }
    usesCopy.push_back(use);
  }
  
  for (auto use : usesCopy) {
    if (!use || !use->getUser()) {
      std::cerr << "警告：使用点或用户为空" << std::endl;
      continue;
    }

    std::cout << "\n处理使用点:" << std::endl;
    std::cout << "  用户类型: " << use->getUser()->getKind() << std::endl;
    std::cout << "  操作数索引: " << use->getIndex() << std::endl;
    std::cout << "  用户操作数总数: " << use->getUser()->getNumOperands() << std::endl;
    
    // 检查索引是否有效
    if (use->getIndex() < 0 || use->getIndex() >= use->getUser()->getNumOperands()) {
      std::cerr << "错误：操作数索引超出范围！" << std::endl;
      std::cerr << "  索引: " << use->getIndex() << std::endl;
      std::cerr << "  操作数总数: " << use->getUser()->getNumOperands() << std::endl;
      continue;
    }
    
    std::cout << "  用户指令: ";
    use->getUser()->print(std::cout);
    std::cout << std::endl;
    
    try {
      use->getUser()->replaceOperand(use->getIndex(), value);
    } catch (const std::exception& e) {
      std::cerr << "错误：替换操作数时发生异常: " << e.what() << std::endl;
    } catch (...) {
      std::cerr << "错误：替换操作数时发生未知异常" << std::endl;
    }
  }
  
  std::cout << "清除使用点列表" << std::endl;
  uses.clear();
  std::cout << "替换完成" << std::endl;
}

bool Value::isConstant() const {
  if (dyncast<ConstantValue>(this))
    return true;
  if (auto gv = dyncast<GlobalValue>(this))
    return gv->isConstant();  // 使用 GlobalValue 自己的 isConstant() 方法
  if (dyncast<Function>(this))
    return true;
  return false;
}

ConstantValue *ConstantValue::get(int value) {
  static std::map<int, std::unique_ptr<ConstantValue>> intConstants;
  auto iter = intConstants.find(value);
  if (iter != intConstants.end())
    return iter->second.get();
  auto constant = new ConstantValue(value);
  assert(constant);
  auto result = intConstants.emplace(value, constant);
  return result.first->second.get();
}

ConstantValue *ConstantValue::get(float value) {
  static std::map<float, std::unique_ptr<ConstantValue>> floatConstants;
  auto iter = floatConstants.find(value);
  if (iter != floatConstants.end())
    return iter->second.get();
  auto constant = new ConstantValue(value);
  assert(constant);
  auto result = floatConstants.emplace(value, constant);
  return result.first->second.get();
}

ConstantValue *ConstantValue::get(bool value) {
  static std::map<bool, std::unique_ptr<ConstantValue>> boolConstants;
  auto iter = boolConstants.find(value);
  if (iter != boolConstants.end())
    return iter->second.get();
  auto constant = new ConstantValue(value);
  assert(constant);
  auto result = boolConstants.emplace(value, constant);
  return result.first->second.get();
}

void ConstantValue::print(ostream &os) const {
  if (isI32())
    os << getInt();
  else if(isI1())
    os << getBool();
  else
    os << getFloat();
}

Argument::Argument(Type *type, BasicBlock *block, int index,
                   const std::string &name)
    : Value(kArgument, type, name), block(block), index(index) {
  if (not hasName())
    setName(to_string(block->getParent()->allocateVariableID()));
}

void Argument::print(std::ostream &os) const {
  assert(hasName());
  printVarName(os, this) << ": " << *getType();
}

BasicBlock::BasicBlock(Function *parent, const std::string &name)
    : Value(kBasicBlock, Type::getLabelType(), name), parent(parent),
      instructions(), arguments(), successors(), predecessors() {
  if (not hasName())
    setName("bb" + to_string(getParent()->allocateblockID()));
}

void BasicBlock::print(std::ostream &os) const {
  assert(hasName());
  os << "  ";
  printBlockName(os, this);
  /*
  auto args = getArguments();
  auto b = args.begin(), e = args.end();
  if (b != e) {
    os << '(';
    printVarName(os, b->get()) << ": " << *b->get()->getType();
    for (auto &arg : make_range(std::next(b), e)) {
      os << ", ";
      printVarName(os, arg.get()) << ": " << *arg->getType();
    }
    os << ')';
  }*/
  os << ":\n";
  for (auto &inst : instructions) {
    os << "    " << *inst << '\n';
  }
}

Instruction::Instruction(Kind kind, Type *type, BasicBlock *parent, const std::string &name)
    : User(kind, type, name), parent(parent) {
    // 验证 kind 值
    assert(kind >= kFirstInst && kind <= kLastInst && "Invalid instruction kind");
    if (not type->isVoid() and not hasName()) {
        setName(to_string(getFunction()->allocateVariableID()));
    }
}

void CallInst::print(std::ostream &os) const {
  if (not getType()->isVoid())
    printVarName(os, this) << " = call "<< *getType()<<" ";
  printFunctionName(os, getCallee()) << '(';
  auto args = getArguments();
  auto b = args.begin(), e = args.end();
  if (b != e) {
    os<<*b->getType()<<" ";
    printOperand(os, *b);
    for (auto arg : make_range(std::next(b), e)) {
      os << ", "<<*arg->getType()<<" ";
      printOperand(os, arg);
    }
  }
  os << ")";
}

void UnaryInst::print(std::ostream &os) const {
  printVarName(os, this) << " = ";

  switch (getKind()) {
  case kNeg:
    os << "sub i32 0, ";
    printOperand(os, getOperand());
    break;
  case kFNeg:
    os << "fsub float 0.0, ";
    printOperand(os, getOperand());
    break;
  case kNot:
    os << "xor " << *getOperand()->getType() << " ";
    printOperand(os, getOperand());
    os << ", -1";
    return;  // 提前返回，避免下面多余输出
  case kFtoI:
    os << "fptosi " << *getOperand()->getType() << " ";
    printOperand(os, getOperand());
    os << " to " << *getType();  // getType() 是当前指令的结果类型
    return;
  case kIToF:
    os << "sitofp " << *getOperand()->getType() << " ";
    printOperand(os, getOperand());
    os << " to " << *getType();
    return;
  default:
    os << "unknown unary op";
    return;
  }
}


void BinaryInst::print(std::ostream &os) const {
  printVarName(os, this) << " = ";
  switch (getKind()) {
  case kAdd:
    os << "add";
    break;
  case kSub:
    os << "sub";
    break;
  case kMul:
    os << "mul";
    break;
  case kDiv:
    os << "sdiv";
    break;
  case kRem:
    os << "srem";
    break;
  case kICmpEQ:
    os << "icmp eq";
    break;
  case kICmpNE:
    os << "icmp ne";
    break;
  case kICmpLT:
    os << "icmp slt";
    break;
  case kICmpGT:
    os << "icmp sgt";
    break;
  case kICmpLE:
    os << "icmp sle";
    break;
  case kICmpGE:
    os << "icmp sge";
    break;
  case kFAdd:
    os << "fadd";
    break;
  case kFSub:
    os << "fsub";
    break;
  case kFMul:
    os << "fmul";
    break;
  case kFDiv:
    os << "fdiv";
    break;
  case kFRem:
    os << "frem";
    break;
  case kFCmpEQ:
    os << "fcmp eq";
    break;
  case kFCmpNE:
    os << "fcmp ne";
    break;
  case kFCmpLT:
    os << "fcmp slt";
    break;
  case kFCmpGT:
    os << "fcmp sgt";
    break;
  case kFCmpLE:
    os << "fcmp sle";
    break;
  case kFCmpGE:
    os << "fcmp sge";
    break;
  default:
    assert(false);
  }
  os << ' '<< *getLhs()->getType()<<" ";
  printOperand(os, getLhs()) << ", ";
  printOperand(os, getRhs());
}

void ReturnInst::print(std::ostream &os) const {
  os << "ret";
  if (auto value = getReturnValue()) {
    os << ' '<<*value->getType()<<' ';
    printOperand(os, value) ;
  }
}

void UncondBrInst::print(std::ostream &os) const {
  os << "br label %";
  printBlockName(os, getBlock());
  auto args = getArguments();
  auto b = args.begin(), e = args.end();
  if (b != e) {
    os << '(';
    printOperand(os, *b);
    for (auto arg : make_range(std::next(b), e)) {
      os << ", ";
      printOperand(os, arg);
    }
    os << ')';
  }
}

void CondBrInst::print(std::ostream &os) const {
  auto cdt=getCondition();
  os << "%tmpcmp_"<<tmp_num<<" = icmp ne "<<*cdt->getType()<<" ";
  printOperand(os, cdt)<<", 0\n";
  os << "    br i1 %tmpcmp_"<<tmp_num++<< ", label %";
  printBlockName(os, getThenBlock());
  {
    auto args = getThenArguments();
    auto b = args.begin(), e = args.end();
    if (b != e) {
      os << '(';
      printOperand(os, *b);
      for (auto arg : make_range(std::next(b), e)) {
        os << ", ";
        printOperand(os, arg);
      }
      os << ')';
    }
  }
  os << ", label %";
  printBlockName(os, getElseBlock());
  {
    auto args = getElseArguments();
    auto b = args.begin(), e = args.end();
    if (b != e) {
      os << '(';
      printOperand(os, *b);
      for (auto arg : make_range(std::next(b), e)) {
        os << ", ";
        printOperand(os, arg);
      }
      os << ')';
    }
  }
}
/*
void AllocaInst::print(std::ostream &os) const {
  const PointerType *ptrType = dynamic_cast<const PointerType *>(getType());
  if (!ptrType) {
    cerr << "[ERROR] getType() is not PointerType!\n";
    assert(false);
  }
  Type *baseType = ptrType->getBaseType();
  if (!baseType) {
    cerr << "[ERROR] PointerType::getBaseType() returned nullptr!\n";
    assert(false);
  }
  printVarName(os, this) << " = ";
  os << "alloca ";
  /*
  if (getNumDims() > 0) {
    // 如果是数组，打印形如 [dim x [dim x ... baseType]]
    for (int i = 0; i < getNumDims(); ++i) {
      Value *dim = getdim(i);
      ConstantValue *constDim = dynamic_cast<ConstantValue*>(dim);
      if (!constDim) {
        cerr << "[ERROR] Dimension is not ConstantValue!\n";
        assert(false);
      }
      os << "[" << constDim->getInt() << " x ";
    }
    // 打印最内层的基本类型
    os << *baseType;
    // 补上每一个 '[' 对应的 ']'
    for (int i = 0; i < getNumDims(); ++i) {
      os << "]";
    }
  } else {
    // 普通变量，直接打印类型
    os << *baseType;
  }
  os << *baseType;
  //if (getNumDims() > 0)
    
  os << " : " << *getType();
}
*/
void AllocaInst::print(std::ostream &os) const {
  const PointerType *ptrType = dynamic_cast<const PointerType *>(getType());
  assert(ptrType && "AllocaInst must have pointer type!");
  Type *baseType = ptrType->getBaseType();
  assert(baseType && "PointerType base type cannot be null!");

  printVarName(os, this) << " = ";
  os << "alloca ";

  // 处理多维数组的维度
  if (auto arrayType = dynamic_cast<ArrayType*>(baseType)) {
    auto dims = arrayType->getDimensions();
    for (auto dim : dims) {
      os << "[" << dim << " x ";
    }
    os << *arrayType->getBaseElementType();
    for (size_t i = 0; i < dims.size(); ++i) {
      os << "]";
    }

  } else {
    // 普通类型直接输出
    os << *baseType;
  }
}

void LoadInst::print(std::ostream &os) const {
  if (getNumIndices())
    cerr << "not implemented yet\n";
  printVarName(os, this) << " = ";
  auto ptr=getPointer();
  os << "load "<<*getType()<<", "<<*ptr->getType()->as<PointerType>();
  printOperand(os, ptr);
}

void StoreInst::print(std::ostream &os) const {
  /*if (getNumIndices())
    cerr << "not implemented yet\n";*/
  auto val=getValue();
  auto ptr=getPointer();
  os << "store "<<*val->getType()<<" ";
  printOperand(os, val)<< ", "<<*ptr->getType()->as<PointerType>()<<" ";
  printOperand(os, ptr);
}


void GetElementPtrInst::print(std::ostream& os) const {
  if (hasName()) {
    os << '%' << getName() << " = ";
  }

  os << "getelementptr inbounds ";
  // 获取基指针指向的类型（PointerType的基类型）
  Type *type = getBasePointer()->getType(); // 假设 value 是 Value* 类型
  if (auto *ptrType = dynamic_cast<PointerType*>(type)) {
      Type *baseType = ptrType->getBaseType(); // 安全获取基类型
      // 处理 baseType...
      os << *baseType << ", ";  // 第一个类型参数：指针指向的类型
  }
  
  // 基指针的类型（原指针类型）
  os << *getBasePointer()->getType() << " ";
  printOperand(os, getBasePointer());

  // 输出所有索引，每个索引前添加类型i32
  for (size_t i = 0; i < getNumIndices(); ++i) {
    os << ", i32 ";
    printOperand(os, getIndex(i));
  }
}

void PhiInst::print(std::ostream &os) const {
    // 如果有名称则打印名称
    if (hasName()) {
        os << '%' << getName() << " = ";
    }
    
    // 打印phi指令和类型
    os << "phi " << *getType() << " ";
    
    // 打印所有incoming值/块对
    for (int i = 0; i < getNumIncomings(); ++i) {
        if (i != 0) {
            os << ", ";
        }
        os << "[ ";
        printOperand(os, getIncomingValue(i));  // 打印值
        os << ", ";
        os << getIncomingBlock(i)->getName();  // 打印基本块名称
        os << " ]";
    }
}

void Function::print(std::ostream &os) const {
  string name=this->getName();
  for(int i=0;i<13;++i)
  {
      if(funcnames[i]==name)
        return;
  }
  auto returnType = getReturnType();
  auto paramTypes = getParamTypes();
  os << "define " << *returnType << ' ';
  printFunctionName(os, this) << '(';
  /*
  auto b = paramTypes.begin(), e = paramTypes.end();
  if (b != e) {
    os << *(*b);
    for (auto type : make_range(std::next(b), e))
      os << ", " << *type;
  }*/
  auto args = getEntryBlock()->getArguments();
  auto b = args.begin(), e = args.end();
  if (b != e) {
    os<<*b->get()->getType()<<" ";
    printVarName(os, b->get());
    for (auto &arg : make_range(std::next(b), e)) {
      os << ", "<< *arg->getType()<<" ";
      printVarName(os, arg.get());
    }
  }
  os << ") {\n";
  for (auto &bb : getBasicBlocks()) {
    os << *bb << '\n';
  }
  os << "}";
}
/*
void GlobalValue::print(std::ostream &os) const {
  // 1. 名称：以 @ 开头
  os << "@" << getName() << " = ";

  // 2. 常量或全局变量
  if(isConstant())
    os << "constant ";
  else
    os << "global ";
  

  // 3. 类型：全局变量类型是指针类型，需提取基类型
  auto *ptrType = static_cast<PointerType *>(getType());
  Type *baseType = ptrType->getBaseType();
  os << *baseType;  // 例如 i32、float 或数组类型

  // 处理数组类型
// 处理数组类型
  if (getNumDims() > 0) {
      // 修改点：在getDim()调用处添加循环索引i作为参数
      for (int i = 0; i < getNumDims(); ++i) {
          Value* dim = getDim(i);  // 添加参数i
          ConstantValue* constDim = dynamic_cast<ConstantValue*>(dim);
          if (!constDim) {
              cerr << "[ERROR] Dimension is not ConstantValue!\n";
              assert(false);
          }
           << constDim->getInt() << " x ";
      }
      // 打印最内层的基本类型
      os << *baseType;
      // 补上每一个 '[' 对应的 ']'
      for (int i = 0; i < getNumDims(); ++i) {
          os << "]";
      }
  }

  // 4. 初始化值
  if (hasInit) {
    os << " ";
    printOperand(os, init());  // 输出具体值，如 0、10 等
  } else {
    os << " zeroinitializer";  // 默认无显式初始化时填充 zeroinitializer
  }

  os << "\n";
}
*/
void GlobalValue::print(std::ostream& os) const {
  os << "@" << getName() << " = ";
  os << (isConstant() ? "constant " : "global ");

  // 直接打印基类型，无需处理维度循环
  auto* ptrType = static_cast<PointerType*>(getType());
  Type* baseType = ptrType->getBaseType();
  os << *baseType;  // 例如 [4 x [2 x i32]]

  // 4. 初始化值
  if (hasInit) {
    os << " ";
    printOperand(os, init());  // 输出具体值，如 0、10 等
  } else {
    os << " zeroinitializer";  // 默认无显式初始化时填充 zeroinitializer
  }
  os << "\n";
}

void Module::print(std::ostream &os) const {
  for (auto &value : children)
    os << *value << '\n';
}

// ArrayValue *ArrayValue::get(Type *type, const vector<Value *> &values) {
//   static map<pair<Type *, size_t>, unique_ptr<ArrayValue>> arrayConstants;
//   hash<string> hasher;
//   auto key = make_pair(
//       type, hasher(string(reinterpret_cast<const char *>(values.data()),
//                           values.size() * sizeof(Value *))));

//   auto iter = arrayConstants.find(key);
//   if (iter != arrayConstants.end())
//     return iter->second.get();
//   auto constant = new ArrayValue(type, values);
//   assert(constant);
//   auto result = arrayConstants.emplace(key, constant);
//   return result.first->second.get();
// }

// ArrayValue *ArrayValue::get(const std::vector<int> &values) {
//   vector<Value *> vals(values.size(), nullptr);
//   std::transform(values.begin(), values.end(), vals.begin(),
//                  [](int v) { return ConstantValue::get(v); });
//   return get(Type::getI32Type(), vals);
// }

// ArrayValue *ArrayValue::get(const std::vector<float> &values) {
//   vector<Value *> vals(values.size(), nullptr);
//   std::transform(values.begin(), values.end(), vals.begin(),
//                  [](float v) { return ConstantValue::get(v); });
//   return get(Type::getFloatType(), vals);
// }

CallInst::CallInst(Function *callee, const std::vector<Value *> &args,
                   BasicBlock *parent, const std::string &name)
    : Instruction(kCall, callee->getReturnType(), parent, name) {
  addOperand(callee);
  for (auto arg : args)
    addOperand(arg);
}

Function *CallInst::getCallee() const {
  return dyncast<Function>(getOperand(0));
}

// 添加 Use 类的移动构造函数和移动赋值运算符的实现
sysy::Use::Use(int index, User *user, Value *value) {
    this->index = index;
    this->user = user;
    this->value = value;
    if (value) {
        value->addUse(this);  // 确保添加到value的uses列表中
    }
}

sysy::Use& sysy::Use::operator=(Use&& other) noexcept {
    if (this != &other) {
        if (value) {
            value->removeUse(this);
        }
        index = other.index;
        user = other.user;
        value = other.value;
        if (value) {
            value->addUse(this);
        }
        other.index = -1;
        other.user = nullptr;
        other.value = nullptr;
    }
    return *this;
}

void Value::addUse(Use *use) {
    if (!use) {
        std::cerr << "Warning: Attempting to add null use" << std::endl;
        return;
    }
    // 验证 Use 关系
    assert(use->getValue() == this && "Use value mismatch");
    assert(use->getUser() && "Use has no user");
    uses.push_back(use);
}

void Value::removeUse(Use *use) {
    if (!use) {
        std::cerr << "Warning: Attempting to remove null use" << std::endl;
        return;
    }
    uses.remove(use);
}

} // namespace sysy