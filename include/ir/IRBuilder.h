#pragma once

#include "IR.h"
#include <cassert>
#include <memory>
#include <stack>

namespace sysy {

class IRBuilder {
private:
  BasicBlock *block;
  BasicBlock::iterator position;

  // 真假跳转目标栈
  std::stack<std::pair<BasicBlock*, BasicBlock*>> tfStack;

public:
  IRBuilder() = default;
  IRBuilder(BasicBlock *block) : block(block), position(block->end()) {}
  IRBuilder(BasicBlock *block, BasicBlock::iterator position)
      : block(block), position(position) {}

public:
  BasicBlock *getBasicBlock() const { return block; }
  BasicBlock::iterator getPosition() const { return position; }
  void setPosition(BasicBlock *block, BasicBlock::iterator position) {
    this->block = block;
    this->position = position;
  }
  void setPosition(BasicBlock::iterator position) { this->position = position; }

  // 真假跳转目标栈相关函数
  void pushTF(BasicBlock* trueTarget, BasicBlock* falseTarget) {
    tfStack.push({trueTarget, falseTarget});
  }

  void popTF() {
    tfStack.pop();
  }

  BasicBlock* getTrueTarget() const {
    return tfStack.empty() ? nullptr : tfStack.top().first;
  }

  BasicBlock* getFalseTarget() const {
    return tfStack.empty() ? nullptr : tfStack.top().second;
  }

  void setInsertPoint(BasicBlock* block) {
    this->block = block;
    this->position = block->end();
  }

public:
  CallInst *createCallInst(Function *callee,
                           const std::vector<Value *> &args = {},
                           const std::string &name = "") {
    auto inst = new CallInst(callee, args, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  UnaryInst *createUnaryInst(Instruction::Kind kind, Type *type, Value *operand,
                             const std::string &name = "") {

    auto inst = new UnaryInst(kind, type, operand, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  UnaryInst *createNegInst(Value *operand, const std::string &name = "") {
    return createUnaryInst(Instruction::kNeg, Type::getI32Type(), operand,
                           name);
  }
  UnaryInst *createNotInst(Value *operand, const std::string &name = "") {
    return createUnaryInst(Instruction::kNot, Type::getI32Type(), operand,
                           name);
  }
  UnaryInst *createFtoIInst(Value *operand, const std::string &name = "") {
    return createUnaryInst(Instruction::kFtoI, Type::getI32Type(), operand,
                           name);
  }
  UnaryInst *createFNegInst(Value *operand, const std::string &name = "") {
    return createUnaryInst(Instruction::kFNeg, Type::getFloatType(), operand,
                           name);
  }
  UnaryInst *createItoFInst(Value *operand, const std::string &name = "") {
    return createUnaryInst(Instruction::kIToF, Type::getFloatType(), operand,
                           name);
  }
  BinaryInst *createBinaryInst(Instruction::Kind kind, Type *type, Value *lhs,
                               Value *rhs, const std::string &name = "") {
    auto inst = new BinaryInst(kind, type, lhs, rhs, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  BinaryInst *createAddInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kAdd, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createSubInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kSub, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createMulInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kMul, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createDivInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kDiv, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createRemInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kRem, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpEQInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpEQ, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpNEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpNE, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpLTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpLT, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpLEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpLE, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpGTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpGT, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpGEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpGE, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createFAddInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kFAdd, Type::getFloatType(), lhs, rhs,
                            name);
  }
  BinaryInst *createFSubInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kFSub, Type::getFloatType(), lhs, rhs,
                            name);
  }
  BinaryInst *createFMulInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kFMul, Type::getFloatType(), lhs, rhs,
                            name);
  }
  BinaryInst *createFDivInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kFDiv, Type::getFloatType(), lhs, rhs,
                            name);
  }
  BinaryInst *createFRemInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kFRem, Type::getFloatType(), lhs, rhs,
                            name);
  }
  BinaryInst *createFCmpEQInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpEQ, Type::getFloatType(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpNEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpNE, Type::getFloatType(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpLTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpLT, Type::getFloatType(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpLEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpLE, Type::getFloatType(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpGTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpGT, Type::getFloatType(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpGEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpGE, Type::getFloatType(), lhs,
                            rhs, name);
  }
  ReturnInst *createReturnInst(Value *value = nullptr) {
    auto inst = new ReturnInst(value);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  UncondBrInst *createUncondBrInst(BasicBlock *block,
                                   std::vector<Value *> args) {
    auto inst = new UncondBrInst(block, args, block);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  CondBrInst *createCondBrInst(Value *condition, BasicBlock *thenBlock,
                               BasicBlock *elseBlock,
                               const std::vector<Value *> &thenArgs,
                               const std::vector<Value *> &elseArgs) {
    auto inst = new CondBrInst(condition, thenBlock, elseBlock, thenArgs,
                               elseArgs, block);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  AllocaInst *createAllocaInst(Type *type,
                               const std::vector<Value *> &dims = {},
                               const std::string &name = "") {
    auto inst = new AllocaInst(type, dims, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  LoadInst *createLoadInst(Value *pointer,
                           const std::vector<Value *> &indices = {},
                           const std::string &name = "") {
    auto inst = new LoadInst(pointer, indices, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  StoreInst *createStoreInst(Value *value, Value *pointer,
                             const std::vector<Value *> &indices = {},
                             const std::string &name = "") {
    auto inst = new StoreInst(value, pointer, indices, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }

  // 常量类型转换函数
  /*Value* castConstantType(Value* val, Type* target_type) {
      // 如果不是常量值，直接返回原值
      if (!val->isa<ConstantValue>()) 
          return val;

      // 类型相同无需转换
      if (val->getType()->isSame(target_type)) 
          return val;

      // 整型转浮点
      if (val->getType()->isInt32() && target_type->isFloatPoint()) {
          int int_val = val->as<ConstantInteger>()->getVal();
          return ConstantFloating::get(static_cast<float>(int_val));
      }

      // 浮点转整型
      if (val->getType()->isFloatPoint() && target_type->isInt32()) {
          float float_val = val->as<ConstantFloating>()->getVal();
          return ConstantInteger::get(static_cast<int>(float_val));
      }

      // 整型转布尔（隐式转换）
      if (val->getType()->isInt32() && target_type->isBool()) {
          int int_val = val->as<ConstantInteger>()->getVal();
          return ConstantInteger::get(int_val != 0);
      }

      // 浮点转布尔（隐式转换）
      if (val->getType()->isFloatPoint() && target_type->isBool()) {
          float float_val = val->as<ConstantFloating>()->getVal();
          return ConstantInteger::get(float_val != 0.0f);
      }

      // 处理指针转换（常量指针）
      if (val->getType()->isPointer() && target_type->isPointer()) {
          // 直接返回原指针，因为指针值不变
          return val;
      }

      std::cerr << "castConstantType: invalid cast from " 
                << *(val->getType()) << " to " << *target_type
                << std::endl;
      return nullptr;
  }*/
/*
  // 带错误检查的类型转换
  Value* safeCast(Value* val, Type* target_type, const std::string& name = "") {
      Value* result = castConstantType(val, target_type);
      if (result) return result;
      
      // 非常量值需要生成转换指令
      if (val->getType()->isInt32() && target_type->isFloatPoint()) {
          return createItoFInst(val, name);
      }
      if (val->getType()->isFloatPoint() && target_type->isInt32()) {
          return createFtoIInst(val, name);
      }
      if (val->getType()->isInt32() && target_type->isBool()) {
          return createNotInst(createICmpEQInst(val, ConstantInteger::get(0)), name);
      }
      
      assert(false && "Unsupported type conversion");
      return nullptr;
  }
*/
  GetElementPtrInst* createGetElementPtrInst(Type* resultType,
                                            Value* pointer,
                                            const std::vector<Value*>& indices,
                                            const std::vector<size_t>& dims = {},
                                            const std::vector<size_t>& cur_dims = {},
                                            const std::string& name = "") {
    /*auto inst = new GetElementPtrInst(type, pointer, indices, dims, cur_dims, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;*/
    // 1. Verify pointer is actually a pointer type
    PointerType* ptrType = dynamic_cast<PointerType*>(pointer->getType());
    assert(ptrType && "GEP pointer operand must be pointer type");
    
    // 2. Get the element type the pointer points to
    //Type* currentType = ptrType->getBaseType();
    
    // 3. Create full indices vector with leading 0 for pointer dereference
    std::vector<Value*> fullIndices;
    fullIndices.push_back(ConstantValue::get(0)); // First index must be 0
    fullIndices.insert(fullIndices.end(), indices.begin(), indices.end());
    
    // 4. Walk through the types to verify indices are correct
    /*
    Type* walkType = currentType;
    for (size_t i = 1; i < fullIndices.size(); ++i) { // 跳过第一个索引(0)
        if (auto* arrayTy = dynamic_cast<ArrayType*>(walkType)) {
            walkType = arrayTy->getElementType();
        } else {
            assert(false && "GEP index exceeds array dimensions");
        }
    }
    
    // 5. 结果类型是指向最终元素类型的指针
    Type* resultType = PointerType::get(walkType);
    */
    
    // 6. Create the GEP instruction
    auto* inst = new GetElementPtrInst(resultType, pointer, fullIndices, {}, {}, block, name);
    
    block->getInstructions().emplace(position, inst);
    return inst;

  }


};

} // namespace sysy