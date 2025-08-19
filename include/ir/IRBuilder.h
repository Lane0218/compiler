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

  std::stack<std::pair<BasicBlock*, BasicBlock*>> tfStack;
  std::stack<std::pair<BasicBlock*, BasicBlock*>> condexitStack;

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

  void setInsertPoint(BasicBlock* block) {
    this->block = block;
    this->position = block->end();
  }


  // 真假跳转目标栈相关函数
  void pushTF(BasicBlock* trueTarget, BasicBlock* falseTarget) {
    tfStack.push({trueTarget, falseTarget});
  }

  std::pair<BasicBlock*, BasicBlock*> topTF(){
    return tfStack.top();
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

  // condexit跳转目标栈相关函数
  void pushCondExit(BasicBlock* cond, BasicBlock* exit) {
    condexitStack.push({cond, exit});
  }

  void popCondExit() {
    condexitStack.pop();
  }

  BasicBlock* getCurrCond() const {
    return condexitStack.empty() ? nullptr : condexitStack.top().first;
  }

  BasicBlock* getCurrExit() const {
    return condexitStack.empty() ? nullptr : condexitStack.top().second;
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
    return createUnaryInst(Instruction::kNot, Type::getI1Type(), operand,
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
  // Bitwise operations
  BinaryInst *createAndInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kAnd, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createOrInst(Value *lhs, Value *rhs,
                           const std::string &name = "") {
    return createBinaryInst(Instruction::kOr, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createXorInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kXor, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createShlInst(Value *lhs, Value *rhs,
                            const std::string &name = "") {
    return createBinaryInst(Instruction::kShl, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createAShrInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kAShr, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createLShrInst(Value *lhs, Value *rhs,
                             const std::string &name = "") {
    return createBinaryInst(Instruction::kLShr, Type::getI32Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpEQInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpEQ, Type::getI1Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpNEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpNE, Type::getI1Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpLTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpLT, Type::getI1Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpLEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpLE, Type::getI1Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpGTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpGT, Type::getI1Type(), lhs, rhs,
                            name);
  }
  BinaryInst *createICmpGEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kICmpGE, Type::getI1Type(), lhs, rhs,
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
  BinaryInst *createFCmpEQInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpEQ, Type::getI1Type(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpNEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpNE, Type::getI1Type(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpLTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpLT, Type::getI1Type(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpLEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpLE, Type::getI1Type(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpGTInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpGT, Type::getI1Type(), lhs,
                            rhs, name);
  }
  BinaryInst *createFCmpGEInst(Value *lhs, Value *rhs,
                               const std::string &name = "") {
    return createBinaryInst(Instruction::kFCmpGE, Type::getI1Type(), lhs,
                            rhs, name);
  }
  ReturnInst *createReturnInst(Value *value = nullptr,BasicBlock* parent = nullptr) {
    auto inst = new ReturnInst(value,parent);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
  UncondBrInst *createUncondBrInst(BasicBlock *targetBlock,
                                   std::vector<Value *> args) {
    auto inst = new UncondBrInst(targetBlock, args, block);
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

  GetElementPtrInst* createGetElementPtrInst(Type* resultType,
                                            Value* pointer,
                                            const std::vector<Value*>& indices,
                                            const std::vector<size_t>& dims = {},
                                            const std::vector<size_t>& cur_dims = {},
                                            const std::string& name = "") {
  
    PointerType* ptrType = dynamic_cast<PointerType*>(pointer->getType());
    assert(ptrType && "GEP pointer operand must be pointer type");
    std::vector<Value*> fullIndices;
    fullIndices.insert(fullIndices.end(), indices.begin(), indices.end());
    auto* inst = new GetElementPtrInst(resultType, pointer, fullIndices, dims, cur_dims, block, name);
    
    block->getInstructions().emplace(position, inst);
    return inst;

  }

  ZextInst *createZextInst(Value *value, Type *targetType) {
    auto inst = new ZextInst(value, targetType, block);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
}

  BitCastInst *createBitCast(Value *value, Type *targetType, const std::string &name = "") {
    auto inst = new BitCastInst(value, targetType, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }
UnreachableInst* createUnreachableInst() {
  auto inst = new UnreachableInst(block);
  assert(inst);
  block->getInstructions().emplace(position, inst);
  return inst;
}

  // Add this function for creating PhiInst
  PhiInst* createPhiInst(Type* type, const std::string& name = "") {
    auto inst = new PhiInst(type, block, name);
    assert(inst);
    block->getInstructions().emplace(position, inst);
    return inst;
  }

};

} // namespace sysy