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

  // 计算 GEP，给定基础指针和一个偏移量
 /* Value* CreateGEP(Value* basePtr, Value* offset, Type* elemType) {
    // 这里，basePtr 本身是 AllocaInst 或 LoadInst
    AllocaInst* base = dynamic_cast<AllocaInst*>(basePtr);
    ConstantValue* idx = dynamic_cast<ConstantValue*>(offset);

    if (!base || !idx) {
        std::cerr << "ERROR: Invalid pointer or offset type in CreateGEP." << std::endl;
        return nullptr;
    }

    // 获取基本元素大小
    int elemSize = elemType->getSize();
    if (elemSize <= 0) {
        std::cerr << "ERROR: Element size must be positive!" << std::endl;
        return nullptr;
    }

    // 取出偏移量
    int offsetValue = idx->getInt();

    // 计算总偏移（单位：字节或元素个数）
    int totalOffset = offsetValue * elemSize;

    // 这里创建一个新的 GEPInst（假设你有GEPInst），或者直接返回一个逻辑上的地址
    // 但是如果你的IR系统没建复杂指令，那就返回 ConstantValue 表示偏移

    // 最简单：直接返回偏移
    return ConstantValue::get(totalOffset);
}

*/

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

  GetElementPtrInst* createGetElementPtrInst(Type* type,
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
    Type* currentType = ptrType->getBaseType();
    
    // 3. Create full indices vector with leading 0 for pointer dereference
    std::vector<Value*> fullIndices;
    fullIndices.push_back(ConstantValue::get(0)); // First index must be 0
    fullIndices.insert(fullIndices.end(), indices.begin(), indices.end());
    
    // 4. Walk through the types to verify indices are correct
    for (Value* idx : fullIndices) {
        if (auto* arrayTy = dynamic_cast<ArrayType*>(currentType)) {
            currentType = arrayTy->getElementType();
        } else {
            assert(false && "GEP index exceeds allowable depth");
        }
    }
    
    // 5. The result is always a pointer to the final element type
    Type* resultType = PointerType::get(currentType);
    
    // 6. Create the GEP instruction
    auto* inst = new GetElementPtrInst(resultType, pointer, fullIndices, {}, {}, block, name);
    
    block->getInstructions().emplace(position, inst);
    return inst;

  }


};

} // namespace sysy