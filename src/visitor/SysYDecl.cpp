#include "SysYIRGenerator.h"
#include <numeric>  // 提供 std::accumulate
#include <functional> // 提供 std::multiplies
#include <variant>
#include <iostream>
#include "utils/Debug.h"
namespace sysy
{

// zyjTODO: DECL
/**
 * @brief 访问声明语句节点
 * @param ctx 声明语句的语法树节点
 * @return 返回访问结果
 *
 * 根据当前作用域判断是全局声明还是局部声明:
 * - 如果是全局作用域,调用 visitGlobalDecl 处理全局声明
 * - 如果是局部作用域,调用 visitLocalDecl 处理局部声明
 */

struct ArrayInitResult {
    std::vector<Value*> elements;
    //bool isAllZero;
    int notZeroele = 0;
};

std::any SysYIRGenerator::visitDecl(SysYParser::DeclContext *ctx)
{
    if (mTables.isGlobalScope()) //如果是全局作用域
    {
        return visitGlobalDecl(ctx);
    }
    else
    {
        return visitLocalDecl(ctx);
    }
}


Value *createZeroValue(Type *type)
{
    if (type->isInt())
    {
        return ConstantValue::get(0); // int 类型零值
    }
    else if (type->isFloat())
    {
        return ConstantValue::get(0.0f); // float 类型零值
    }
    else
    {
        throw std::runtime_error("Unsupported type for zero value");
    }
}


Type *safeResolveType(SysYParser::BTypeContext *btype)
{
    // 优先通过语法树直接判断类型

    if (btype->INT())
    {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Resolved type: INT");
        return Type::getI32Type();
    }
    else if (btype->FLOAT())
    {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Resolved type: FLOAT");
        return Type::getFloatType();
    }
    else
        return nullptr;
}


/**
 * @brief 处理变量定义，生成相应的中间表示（IR）。
 * 这一版生成的ir是正确的
 *
 * 该函数根据给定的基本类型、变量名、初始化值和常量标志，生成相应的变量定义的中间表示。
 * 支持全局变量和局部变量的处理，并进行类型检查和初始化。
 *
 * @param btype 基本类型的上下文。
 * @param name 变量名。
 * @param initVal 初始化值的上下文。
 * @param isConst 是否为常量。
 * @return 返回生成的变量对应的中间表示值。
 * @author ljc
 */
std::any SysYIRGenerator::processVarDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst, std::vector<size_t> dimensions)
{

    std::string dimStr = "[";
    for (size_t dim : dimensions) {
        dimStr += std::to_string(dim) + " ";
    }
    dimStr += "]";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                    "Processing variable: " + name +
                    ", isConst: " + (isConst ? "true" : "false") +
                    ", dimensions: " + dimStr);


    // 1. 安全获取基本类型（增加调试输出）
    Type *baseType = safeResolveType(btype);
    if (!baseType)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Failed to resolve type for variable " + name);
        throw std::runtime_error("Type resolution failed");
    }
    // 2. 创建指针类型（增加类型验证）
    Type *pointerType;
    if(dimensions.size() != 0)
    {
        Type * type = Type::getArrayType(baseType, dimensions);
        pointerType = Type::getPointerType(type);
    }
    else{
        
        pointerType = Type::getPointerType(baseType);
        if (!pointerType || !pointerType->isPointer())
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN,
                           "Invalid pointer type for variable " + name +
                           " (base type: " + std::to_string(baseType ? baseType->kind : -1) + ")");
            throw std::runtime_error("Pointer type creation failed");
        }
    }

    // 3. 处理初始化值（更安全的类型转换）
    Value *initValue = nullptr;
    if (initVal)
    {
        try
        {
            // 3.1 优先处理简单字面量
            if (initVal->exp())
            {
                auto expResult = initVal->exp()->accept(this);

                // 处理整型字面量
                if (expResult.type() == typeid(int))
                {
                    int val = std::any_cast<int>(expResult);
                    if (baseType->isFloat())
                    {
                        initValue = ConstantValue::get(static_cast<float>(val));
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Created float constant: " + std::to_string(val) + ".0");
                    }
                    else
                    {
                        initValue = ConstantValue::get(val);
                    }
                }
                // 处理浮点字面量
                else if (expResult.type() == typeid(float))
                {
                    float val = std::any_cast<float>(expResult);
                    if (baseType->isInt())
                    {
                        initValue = ConstantValue::get(static_cast<int>(val));
                    }
                    else
                    {
                        initValue = ConstantValue::get(val);
                    }
                }
                // 处理复杂表达式结果
                else if (expResult.has_value() && expResult.type() == typeid(Value *))
                {
                    initValue = std::any_cast<Value *>(expResult);

                    // 安全解引用
                    if (initValue->getType()->isPointer() && !initValue->getType()->isFunction())
                    {
                        initValue = builder.createLoadInst(initValue);
                    }

                    // 类型转换
                    if (initValue->getType() != baseType)
                    {
                        if (!mTables.isGlobalScope())
                        {
                            if (baseType->isInt() && initValue->getType()->isFloat())
                            {
                                initValue = builder.createFtoIInst(initValue);
                            }
                            else if (baseType->isFloat() && initValue->getType()->isInt())
                            {
                                initValue = builder.createItoFInst(initValue);
                            }
                        }
                        else{
                             ConstantValue *cv = dynamic_cast<ConstantValue *>(initValue);

                            if (baseType->isInt() && initValue->getType()->isFloat()) {
                                initValue = ConstantValue::get(static_cast<int>(cv->getFloat()));
                            } else if (baseType->isFloat() && initValue->getType()->isInt()) {
                                // 整型转浮点的常量表达式（如 SIToFP）
                                initValue = ConstantValue::get(static_cast<float>(cv->getInt()));
                            }
                        }
                    }

    
                }
            }
            // 3.2 处理数组等复杂初始化
            else
            {
                //initValue = std::any_cast<Value *>(processArrayInit(initVal, baseType, this, dimensions));

            }
        }
        catch (const std::bad_any_cast &e)
        {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Type cast failed for variable " + name + ": " + e.what());
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
        catch (...)
        {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Unknown error initializing variable " + name);
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
    }

    // 4. 处理全局变量（增加空指针检查）
    if (mTables.isGlobalScope())
    {
       
        std::vector<Value *> dims;
        for (size_t dim : dimensions) {
            // 将 size_t 转换为 LLVM 的 ConstantInt（假设这是一个 64 位整数）
            //Value *dimValue = baseType->isInt() ? ConstantValue::get(static_cast<int>(dim)) : ConstantValue::get(static_cast<float>(dim));
            Value *dimValue = ConstantValue::get(static_cast<int>(dim));
            // 将 ConstantInt 添加到 llvmDimensions 中
            dims.push_back(dimValue);
        }
        // ======== 全局变量处理 ========
       if (dimensions.empty()) {
            // 普通变量
            GlobalValue* gv = module->createGlobalValue(name, pointerType, {}, initValue,isConst);
            mTables.insert(name, gv);
            return gv;
        } 
        else {
            
            // 数组变量,有初始化
             ArrayType* arrType = ArrayType::get(baseType, dimensions);
            if(initVal)
            {
            // 这里要安全拿到数组元素
                auto result = std::any_cast<ArrayInitResult>(processArrayInit(initVal, baseType, this, dimensions));
                auto& elem = result.elements;
                int notzeroele = result.notZeroele;
                if (notzeroele == 0) {
                    // 直接用zeroinitializer
                    GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, nullptr, isConst);
                    mTables.insert(name, globalarray, arrType);
                    return globalarray;
                } else {
                    // 原有方式
                    for (auto& val :elem) {
                        if (!val) {
                            val = createZeroValue(baseType);
                        }
                    }
                    ConstantArrayValue* gv = ConstantArrayValue::get(baseType, elem, dimensions);
                    
                    GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, gv, isConst);
                    mTables.insert(name, globalarray, arrType);
                    return globalarray;
                }
            }
            else{ //没有显式初始化
                GlobalValue* gv = module->createGlobalValue(name, pointerType, dims, initValue,isConst);
                
                mTables.insert(name, gv,arrType);
                return gv;
            }
        }

    }
 // 5. 处理局部变量（更安全的内存分配）
    if (!mTables.isGlobalScope()) {
        std::vector<Value *> dims;
        for (size_t dim : dimensions) {
            Value *dimValue = ConstantValue::get(static_cast<int>(dim));
            dims.push_back(dimValue);
        }

        AllocaInst *alloca = nullptr;
        if (dimensions.empty()) {
            // 标量变量，优化 alloca 插入位置
            auto *curBlock = builder.getBasicBlock();
            auto curPos = builder.getPosition();
            Function *func = curBlock->getParent();
            BasicBlock *entryBlock = func->getEntryBlock();
            if (curBlock == entryBlock) {
                // entry block，直接插入
                alloca = builder.createAllocaInst(pointerType, dims, name);
            } else {
                // 非 entry block，插入到 entry block terminator 前
                auto termPos = entryBlock->terminator();
                builder.setPosition(entryBlock, termPos);
                alloca = builder.createAllocaInst(pointerType, dims, name);
                builder.setPosition(curBlock, curPos);
            }
        } else {
            // 数组变量，原地插入
            alloca = builder.createAllocaInst(pointerType, dims, name);
        }

        // 处理数组初始化
        if (!dimensions.empty()) {
            Type* arrayType = ArrayType::get(baseType, dimensions);
            if(initVal){
                auto result = std::any_cast<ArrayInitResult>(processArrayInit(initVal, baseType, this, dimensions));
                auto& elem = result.elements;
                //bool isAllZero = result.isAllZero;
                int notzeroele = result.notZeroele;
                size_t total = 1;
                for (auto d : dimensions) total *= d;
                if (notzeroele < 20 && total > 100) {
                    auto *func = builder.getBasicBlock()->getParent();
                    auto loopCondBlock = std::make_unique<BasicBlock>(name + ".zero.loop.cond");
                    auto loopBodyBlock = std::make_unique<BasicBlock>(name + ".zero.loop.body");
                    auto loopEndBlock  = std::make_unique<BasicBlock>(name + ".zero.loop.end");
                    BasicBlock *condPtr = loopCondBlock.get();
                    BasicBlock *bodyPtr = loopBodyBlock.get();
                    BasicBlock *endPtr  = loopEndBlock.get();
                    // 添加基本块到函数
                    func->addBasicBlock(std::move(loopCondBlock));
                    func->addBasicBlock(std::move(loopBodyBlock));
                    func->addBasicBlock(std::move(loopEndBlock));
                    // 记录前一个块
                    BasicBlock *prevBlock = builder.getBasicBlock();
                    // 跳转到条件块
                    builder.createUncondBrInst(condPtr, {});
                    prevBlock->addSuccessor(condPtr);
                    condPtr->addPredecessor(prevBlock);
                    builder.setPosition(condPtr, condPtr->begin());
                    // 在 entry block 插入 iAlloca
                    auto *curBlock = builder.getBasicBlock();
                    auto curPos = builder.getPosition();
                   
                    BasicBlock *entryBlock = func->getEntryBlock();
                    Type* i32PtrType = Type::getPointerType(Type::getI32Type());
                    AllocaInst  *iAlloca = nullptr;
                    if (curBlock == entryBlock) {
                        iAlloca = builder.createAllocaInst(i32PtrType, {}, name + ".i");
                        builder.createStoreInst(ConstantValue::get(0), iAlloca);
                    } else {
                        auto termPos = entryBlock->terminator();
                        builder.setPosition(entryBlock, termPos);
                        iAlloca = builder.createAllocaInst(i32PtrType, {}, name + ".i");
                        builder.createStoreInst(ConstantValue::get(0), iAlloca);
                        builder.setPosition(curBlock, curPos);
                    }
                    
                    // 恢复到 condPtr
                    builder.setPosition(condPtr, condPtr->begin());
                    Value *iVal = builder.createLoadInst(iAlloca);     
                    auto totalConst = ConstantValue::get((int)total);
                    Value *cond = builder.createICmpLTInst(iVal, totalConst);
                    builder.createCondBrInst(cond, bodyPtr, endPtr, {}, {});
                    // condPtr跳到bodyPtr和endPtr
                    condPtr->addSuccessor(bodyPtr);
                    condPtr->addSuccessor(endPtr);
                    bodyPtr->addPredecessor(condPtr);
                    endPtr->addPredecessor(condPtr);
                    builder.setPosition(bodyPtr, bodyPtr->begin());
                    // 多维GEP索引展开（用IR指令拆分iVal）
                    std::vector<size_t> strides(dimensions.size(), 1);
                    for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];
                    std::vector<Value*> indices;
                    indices.push_back(ConstantValue::get(0));
                    Value* remain = builder.createLoadInst(iAlloca);
                    for (size_t k = 0; k < strides.size(); ++k) {
                        Value* idx = nullptr;
                        if (k+1 < strides.size()) {
                            idx = builder.createDivInst(remain, ConstantValue::get((int)strides[k]));
                            remain = builder.createRemInst(remain, ConstantValue::get((int)strides[k]));
                        } else {
                            idx = remain;
                        }
                        indices.push_back(idx);
                    }
                    Value* gep = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, name + ".zero.gep");
                    Value* zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                    builder.createStoreInst(zeroVal, gep);
                    Value* iNext = builder.createAddInst(builder.createLoadInst(iAlloca), ConstantValue::get(1));
                    builder.createStoreInst(iNext, iAlloca);
                    builder.createUncondBrInst(condPtr, {});
                    // bodyPtr跳回condPtr
                    bodyPtr->addSuccessor(condPtr);
                    condPtr->addPredecessor(bodyPtr);
                    builder.setPosition(endPtr, endPtr->begin());
                    mTables.insert(name, alloca, arrayType);
                    return static_cast<Value*>(alloca);

                    size_t index = 0;
                    std::string symName = mTables.getUniqueName(name);
                    if(notzeroele != 0){
                       for (auto *e : elem) {
                            if (e) {
                                Value *indexValue = ConstantValue::get(static_cast<int>(index));
                                std::string elemName = symName + "_" + std::to_string(index);
                                std::vector<Value*> indices;
                                size_t remaining = index;
                                indices.push_back(ConstantValue::get(0));
                                for (size_t dimSize : strides) {
                                    indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                    remaining %= dimSize;
                                }
                                GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                                builder.createStoreInst(e, static_cast<Value*>(addr));                 
                            }
                            else {
                                Value *indexValue = ConstantValue::get(static_cast<int>(index));
                                std::string elemName = symName + "_" + std::to_string(index);
                                std::vector<Value*> indices;
                                size_t remaining = index;
                                indices.push_back(ConstantValue::get(0));
                                for (size_t dimSize : strides) {
                                    indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                    remaining %= dimSize;
                                }
                                GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                                builder.createStoreInst(ConstantValue::get(0), static_cast<Value*>(addr));                 
                            }
                            index++;
                        }
                    }
                } else {
                    // 原有展开store逻辑
                    
                    std::vector<size_t> strides(dimensions.size(), 1);
                    for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];
                    mTables.insert(name, alloca, arrayType);
                    std::string symName = mTables.getUniqueName(name);
                    if(notzeroele == 0){
                        for(int index = 0; index < total; index++){
                        Value *indexValue = ConstantValue::get(static_cast<int>(index));
                        std::string elemName = symName + "_" + std::to_string(index);
                        std::vector<Value*> indices;
                        size_t remaining = index;
                        indices.push_back(ConstantValue::get(0));
                        for (size_t dimSize : strides) {
                            indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                            remaining %= dimSize;
                        }
                        Value *zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                        GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                        builder.createStoreInst(zeroVal, static_cast<Value*>(addr)); 
                        }
                    }
                    else{
                        size_t index = 0;
                        for (auto *e : elem) {
                            if (e) {
                                Value *indexValue = ConstantValue::get(static_cast<int>(index));
                                std::string elemName = symName + "_" + std::to_string(index);
                                std::vector<Value*> indices;
                                size_t remaining = index;
                                indices.push_back(ConstantValue::get(0));
                                for (size_t dimSize : strides) {
                                    indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                    remaining %= dimSize;
                                }
                                GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                                builder.createStoreInst(e, static_cast<Value*>(addr));                 
                            }
                            else {
                                Value *indexValue = ConstantValue::get(static_cast<int>(index));
                                std::string elemName = symName + "_" + std::to_string(index);
                                std::vector<Value*> indices;
                                size_t remaining = index;
                                indices.push_back(ConstantValue::get(0));
                                for (size_t dimSize : strides) {
                                    indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                    remaining %= dimSize;
                                }
                                Value *zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                                GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                                builder.createStoreInst(zeroVal, static_cast<Value*>(addr));                 
                            }
                            index++;
                        }
                    }
                    return static_cast<Value*>(alloca);
                }
            }
            else{
                mTables.insert(name, alloca, arrayType);
                return static_cast<Value*>(alloca);
            }
        }

        // 普通局部变量处理（非数组）
        if (initValue && dimensions.empty()) {
            try {
                if (initValue->getType() != baseType) {
                    DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN,
                                  "Type mismatch when storing to " + name +
                                  " (expected " + std::to_string(baseType->kind) + ", got " +
                                  std::to_string(initValue->getType()->kind) + ")");
                }
                builder.createStoreInst(initValue, alloca);
            } catch (...) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Failed to store initial value for " + name);
            }
        }

        mTables.insert(name, alloca);
        return static_cast<Value*>(alloca);
    }

}

std::any SysYIRGenerator::processConstDef(
    SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst, std::vector<size_t> dimensions)
{

    std::string dimStr = "[";
    for (size_t dim : dimensions) {
        dimStr += std::to_string(dim) + " ";
    }
    dimStr += "]";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                    "Processing const variable: " + name +
                    ", isConst: " + (isConst ? "true" : "false") +
                    ", dimensions: " + dimStr);
    // 1. 安全获取基本类型（增加调试输出）
    Type *baseType = safeResolveType(btype);
    if (!baseType)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Failed to resolve type for const variable " + name);
        throw std::runtime_error("Type resolution failed");
    }
    // 2. 创建指针类型（增加类型验证）
    Type *pointerType;
    if(dimensions.size() != 0)
    {
        Type * type = Type::getArrayType(baseType, dimensions);
        pointerType = Type::getPointerType(type);
    }
    else{
        
        pointerType = Type::getPointerType(baseType);
        if (!pointerType || !pointerType->isPointer())
        {
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN,
                           "Invalid pointer type for const variable " + name +
                           " (base type: " + std::to_string(baseType ? baseType->kind : -1) + ")");
            throw std::runtime_error("Pointer type creation failed");
        }
    }

    // 3. 处理初始化值（更安全的类型转换）
    Value *initValue = nullptr;
    if (initVal)
    {
        try
        {
            // 3.1 优先处理简单字面量
            if (initVal->constExp())
            {
                auto expResult = initVal->constExp()->accept(this);

                // 处理整型字面量
                if (expResult.type() == typeid(int))
                {
                    int val = std::any_cast<int>(expResult);
                    if (baseType->isFloat())
                    {
                        initValue = ConstantValue::get(static_cast<float>(val));
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Created const float constant: " + std::to_string(val) + ".0");
                    }
                    else
                    {
                        initValue = ConstantValue::get(val);
                    }
                }
                // 处理浮点字面量
                else if (expResult.type() == typeid(float))
                {
                    float val = std::any_cast<float>(expResult);
                    if (baseType->isInt())
                    {
                        initValue = ConstantValue::get(static_cast<int>(val));
                    }
                    else
                    {
                        initValue = ConstantValue::get(val);
                    }
                }
                // 处理复杂表达式结果
                else if (expResult.has_value() && expResult.type() == typeid(Value *))
                {
                    initValue = std::any_cast<Value *>(expResult);

                    // 安全解引用
                    if (initValue->getType()->isPointer() && !initValue->getType()->isFunction())
                    {
                        initValue = builder.createLoadInst(initValue);
                    }

                    // 类型转换
                    if (initValue->getType() != baseType)
                    {
                        if (!mTables.isGlobalScope())
                        {
                            if (baseType->isInt() && initValue->getType()->isFloat())
                            {
                                initValue = builder.createFtoIInst(initValue);
                            }
                            else if (baseType->isFloat() && initValue->getType()->isInt())
                            {
                                initValue = builder.createItoFInst(initValue);
                            }
                        }
                        else{
                             ConstantValue *cv = dynamic_cast<ConstantValue *>(initValue);

                            if (baseType->isInt() && initValue->getType()->isFloat()) {
                                initValue = ConstantValue::get(static_cast<int>(cv->getFloat()));
                            } else if (baseType->isFloat() && initValue->getType()->isInt()) {
                                // 整型转浮点的常量表达式（如 SIToFP）
                                initValue = ConstantValue::get(static_cast<float>(cv->getInt()));
                            }
                        }
                    }

    
                }
            }
            // 3.2 处理数组等复杂初始化
            else
            {
                //initValue = std::any_cast<Value *>(processArrayInit(initVal, baseType, this, dimensions));

            }
        }
        catch (const std::bad_any_cast &e)
        {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Type cast failed for const variable " + name + ": " + e.what());
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
        catch (...)
        {
            DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Unknown error initializing const variable " + name);
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
    }

    // 4. 处理全局变量（增加空指针检查）
    if (mTables.isGlobalScope())
    {
       
        std::vector<Value *> dims;
        for (size_t dim : dimensions) {
            // 将 size_t 转换为 LLVM 的 ConstantInt（假设这是一个 64 位整数）
            //Value *dimValue = baseType->isInt() ? ConstantValue::get(static_cast<int>(dim)) : ConstantValue::get(static_cast<float>(dim));
            Value *dimValue = ConstantValue::get(static_cast<int>(dim));
            // 将 ConstantInt 添加到 llvmDimensions 中
            dims.push_back(dimValue);
        }
        // ======== 全局变量处理 ========
       if (dimensions.empty()) {
            // 普通变量
            GlobalValue* gv = module->createGlobalValue(name, pointerType, {}, initValue, isConst);
            mTables.insert(name, gv);
            return gv;
        } 
        else {
            
            // 数组变量,有初始化
             ArrayType* arrType = ArrayType::get(baseType, dimensions);
            if(initVal)
            {
            // 这里要安全拿到数组元素
                auto result = std::any_cast<ArrayInitResult>(processConstArrayInit(initVal, baseType, this, dimensions));
                auto& elem = result.elements;
                //bool isAllZero = result.isAllZero;
                int notzeroele = result.notZeroele;
                if (notzeroele == 0) {
                    // 直接用zeroinitializer
                    GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, nullptr, isConst);
                    mTables.insert(name, globalarray, arrType);
                    return globalarray;
                } else {
                    // 原有方式
                    for (auto& val :elem) {
                        if (!val) {
                            val = createZeroValue(baseType);
                        }
                    }
                    ConstantArrayValue* gv = ConstantArrayValue::get(baseType, elem, dimensions);
                    GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, gv, isConst);
                    mTables.insert(name, globalarray, arrType);
                    return globalarray;
                }
            }
            else{ //没有显式初始化
                GlobalValue* gv = module->createGlobalValue(name, pointerType, dims, initValue,isConst);
                mTables.insert(name, gv,arrType);
                return gv;
            }
        }

    }
 // 5. 处理局部变量（更安全的内存分配）
    if (!mTables.isGlobalScope()) {
        std::vector<Value *> dims;
        for (size_t dim : dimensions) {
            Value *dimValue = ConstantValue::get(static_cast<int>(dim));
            dims.push_back(dimValue);
        }

        

        // 处理数组初始化
        if (!dimensions.empty()) {
            // 分配一次内存，够整个数组用
            AllocaInst *alloca = builder.createAllocaInst(pointerType, dims, name);
            if (!alloca) {
                DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Failed to allocate memory for " + name);
                throw std::runtime_error("Memory allocation failed");
            }
            Type* arrayType = ArrayType::get(baseType, dimensions);
            if(initVal){
                auto result = std::any_cast<ArrayInitResult>(processConstArrayInit(initVal, baseType, this, dimensions));
                auto& elem = result.elements;
                //bool isAllZero = result.isAllZero;
                int notzeroele = result.notZeroele;
                size_t total = 1;
                for (auto d : dimensions) total *= d;
                if (notzeroele < 20 && total > 100) {
                    // 生成循环IR
                    
                    auto *func = builder.getBasicBlock()->getParent();
                    auto loopCondBlock = std::make_unique<BasicBlock>(name + ".zero.loop.cond");
                    auto loopBodyBlock = std::make_unique<BasicBlock>(name + ".zero.loop.body");
                    auto loopEndBlock  = std::make_unique<BasicBlock>(name + ".zero.loop.end");
                    BasicBlock *condPtr = loopCondBlock.get();
                    BasicBlock *bodyPtr = loopBodyBlock.get();
                    BasicBlock *endPtr  = loopEndBlock.get();
                    // 添加基本块到函数
                    func->addBasicBlock(std::move(loopCondBlock));
                    func->addBasicBlock(std::move(loopBodyBlock));
                    func->addBasicBlock(std::move(loopEndBlock));
                    // 记录前一个块
                    BasicBlock *prevBlock = builder.getBasicBlock();
                    // 跳转到条件块
                    builder.createUncondBrInst(condPtr, {});
                    prevBlock->addSuccessor(condPtr);
                    condPtr->addPredecessor(prevBlock);
                    builder.setPosition(condPtr, condPtr->begin());
                    // 在 entry block 插入 iAlloca
                    auto *curBlock = builder.getBasicBlock();
                    auto curPos = builder.getPosition();
                   
                    BasicBlock *entryBlock = func->getEntryBlock();
                    Type* i32PtrType = Type::getPointerType(Type::getI32Type());
                    AllocaInst  *iAlloca = nullptr;
                    if (curBlock == entryBlock) {
                        iAlloca = builder.createAllocaInst(i32PtrType, {}, name + ".i");
                        builder.createStoreInst(ConstantValue::get(0), iAlloca);
                    } else {
                        auto termPos = entryBlock->terminator();
                        builder.setPosition(entryBlock, termPos);
                        iAlloca = builder.createAllocaInst(i32PtrType, {}, name + ".i");
                        builder.createStoreInst(ConstantValue::get(0), iAlloca);
                        builder.setPosition(curBlock, curPos);
                    }
                    
                    // 恢复到 condPtr
                    builder.setPosition(condPtr, condPtr->begin());
                    Value *iVal = builder.createLoadInst(iAlloca);     
                    auto totalConst = ConstantValue::get((int)total);
                    Value *cond = builder.createICmpLTInst(iVal, totalConst);
                    builder.createCondBrInst(cond, bodyPtr, endPtr, {}, {});
                    // condPtr跳到bodyPtr和endPtr
                    condPtr->addSuccessor(bodyPtr);
                    condPtr->addSuccessor(endPtr);
                    bodyPtr->addPredecessor(condPtr);
                    endPtr->addPredecessor(condPtr);
                    builder.setPosition(bodyPtr, bodyPtr->begin());
                    // 多维GEP索引展开（用IR指令拆分iVal）
                    std::vector<size_t> strides(dimensions.size(), 1);
                    for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];
                    std::vector<Value*> indices;
                    indices.push_back(ConstantValue::get(0));
                    Value* remain = builder.createLoadInst(iAlloca);
                    for (size_t k = 0; k < strides.size(); ++k) {
                        Value* idx = nullptr;
                        if (k+1 < strides.size()) {
                            idx = builder.createDivInst(remain, ConstantValue::get((int)strides[k]));
                            remain = builder.createRemInst(remain, ConstantValue::get((int)strides[k]));
                        } else {
                            idx = remain;
                        }
                        indices.push_back(idx);
                    }
                    Value* gep = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, name + ".zero.gep");
                    Value* zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                    builder.createStoreInst(zeroVal, gep);
                    Value* iNext = builder.createAddInst(builder.createLoadInst(iAlloca), ConstantValue::get(1));
                    builder.createStoreInst(iNext, iAlloca);
                    builder.createUncondBrInst(condPtr, {});
                    // bodyPtr跳回condPtr
                    bodyPtr->addSuccessor(condPtr);
                    condPtr->addPredecessor(bodyPtr);
                    builder.setPosition(endPtr, endPtr->begin());
                    mTables.insert(name, alloca, arrayType);
                    std::string symName = mTables.getUniqueName(name);
                    if(notzeroele != 0){
                    size_t index = 0;
                    for (auto *e : elem) {
                        if (e) {
                            Value *indexValue = ConstantValue::get(static_cast<int>(index));
                            std::string elemName = symName + "_" + std::to_string(index);
                            std::vector<Value*> indices;
                            size_t remaining = index;
                            indices.push_back(ConstantValue::get(0));
                            for (size_t dimSize : strides) {
                                indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                remaining %= dimSize;
                            }
                            GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                            builder.createStoreInst(e, static_cast<Value*>(addr));                 
                        }
                        else {
                            Value *indexValue = ConstantValue::get(static_cast<int>(index));
                            std::string elemName = symName + "_" + std::to_string(index);
                            std::vector<Value*> indices;
                            size_t remaining = index;
                            indices.push_back(ConstantValue::get(0));
                            for (size_t dimSize : strides) {
                                indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                remaining %= dimSize;
                            }
                            GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                            Value *zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                            builder.createStoreInst(zeroVal, static_cast<Value*>(addr));                 
                        }
                        index++;
                    }
                }

                    return static_cast<Value*>(alloca);
                } else {
                    // 原有展开store逻辑
                    size_t index = 0;
                    std::vector<size_t> strides(dimensions.size(), 1);
                    for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];
                    mTables.insert(name, alloca, arrayType);
                    std::string symName = mTables.getUniqueName(name);
                    if(notzeroele == 0){
                        for(int index = 0; index < total; index++){
                            Value *indexValue = ConstantValue::get(static_cast<int>(index));
                            std::string elemName = symName + "_" + std::to_string(index);
                            std::vector<Value*> indices;
                            size_t remaining = index;
                            indices.push_back(ConstantValue::get(0));
                            for (size_t dimSize : strides) {
                                indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                remaining %= dimSize;
                            }
                            Value *zeroVal = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
                            GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                            builder.createStoreInst(zeroVal, static_cast<Value*>(addr)); 
                     }
                    }
                    else{
                    size_t index = 0;
                    for (auto *e : elem) {
                        if (e) {
                            Value *indexValue = ConstantValue::get(static_cast<int>(index));
                            std::string elemName = symName + "_" + std::to_string(index);
                            std::vector<Value*> indices;
                            size_t remaining = index;
                            indices.push_back(ConstantValue::get(0));
                            for (size_t dimSize : strides) {
                                indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                remaining %= dimSize;
                            }
                            GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                            builder.createStoreInst(e, static_cast<Value*>(addr));                 
                        }
                        else {
                            Value *indexValue = ConstantValue::get(static_cast<int>(index));
                            std::string elemName = symName + "_" + std::to_string(index);
                            std::vector<Value*> indices;
                            size_t remaining = index;
                            indices.push_back(ConstantValue::get(0));
                            for (size_t dimSize : strides) {
                                indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                                remaining %= dimSize;
                            }
                            GetElementPtrInst * addr = builder.createGetElementPtrInst(Type::getPointerType(baseType), alloca, indices, dimensions, {0}, elemName);
                            builder.createStoreInst(ConstantValue::get(0), static_cast<Value*>(addr));                 
                        }
                        index++;
                        
                    }
                    }
                    return static_cast<Value*>(alloca);
                }
            }
            else{
                mTables.insert(name, alloca, arrayType);
                return static_cast<Value*>(alloca);
            }
        }

        // 普通局部变量处理（非数组）
        //ConstLocalValue* val = ;
        //Value* val = builder.create;
        //ConstantValue* val = ConstantValue::get();
        //   module->createGlobalValue(name, pointerType, dims, initValue,isConst);
        mTables.insert(name, initValue);
        //return static_cast<Value*>(alloca);
        return initValue;
    }

}

std::any SysYIRGenerator::processArrayInit(
    SysYParser::InitValContext* ctx,
    Type* elemType,
    SysYIRGenerator* generator,
    const std::vector<size_t>& staticDims)
{
    std::string dimStr = "";
    for (auto d : staticDims) dimStr += std::to_string(d) + " ";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Array dimensions: " + dimStr);

    // 预计算维度步长
    std::vector<size_t> strides(staticDims.size(), 1);
    for (int i = staticDims.size()-2; i >=0; --i)
        strides[i] = strides[i+1] * staticDims[i+1];
    
    size_t total = 1;
    for (auto d : staticDims) {
        total *= d;
    }

    std::vector<Value*> init(total, nullptr);
    size_t global_pos = 0;
    //bool isAllZero = true;
    int notzeroele = 0;

    std::function<void(SysYParser::InitValContext*, size_t)> dfs = 
        [&](SysYParser::InitValContext* node, size_t dim) {
            if (global_pos >= init.size()) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Exceeding array bounds, returning");
                return;
            }
            size_t start_pos = global_pos;

            // 处理当前节点
            if (node->exp()) { // 标量元素

                Value* val = any_cast<Value*>(node->exp()->accept(generator));

                if (val->getType()->isPointer() && !val->getType()->isArray()) {
                    val = builder.createLoadInst(val);
                }
                
                // 类型转换
                if (val->getType() != elemType) {
                    if (elemType->isInt() && val->getType()->isFloat()) {
                        val = builder.createFtoIInst(val);
                    }
                    else if (elemType->isFloat() && val->getType()->isInt()) {
                        val = builder.createItoFInst(val);
                    }
                }
                
                auto *cv = dynamic_cast<ConstantValue*>(val);
                if (!cv || !cv->isZero()) notzeroele++;
                init[global_pos++] = val;

            } 
            else { // 嵌套列表
                
                size_t childCount = 0;
                
                if(dim > 0)
                if (global_pos % strides[dim-1] != 0) {
                    size_t step = strides[dim-1];
                    size_t new_pos = ((global_pos / step) + 1) * step;
                    global_pos = std::min(new_pos, init.size());  // 防止越界
                }
                size_t start_of_current_array = global_pos; // 记录当前子数组起始位置
                for (auto child : node->initVal()) {
                    dfs(child, dim + 1);
                    childCount++;
                    
                }
                
                // 对齐到当前维度的结束位置
                /*if(dim > 0)
                if (global_pos % strides[dim-1] != 0) {
                    size_t step = strides[dim-1];
                    if(global_pos % step != 0)
                    size_t new_pos = ((global_pos / step) + 1) * step;
                    global_pos = std::min(new_pos, init.size());  // 防止越界
                }*/
                if (dim > 0) {
                    size_t step = strides[dim-1];
                    size_t end_of_current_array = start_of_current_array + step;
                    // 如果未填充满当前子数组，强制跳到结束位置
                    if (global_pos < end_of_current_array) {
                        global_pos = std::min(end_of_current_array, init.size());
                    }
                }
            }

        };

    dfs(ctx, 0); // 从最外层开始处理

    size_t filled = 0;
    for (auto val : init) {
        if (val) filled++;
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                    "Filled elements: " + std::to_string(filled) + "/" + std::to_string(total));

    // 填充剩余零值（保险）
    

    /*  for (auto& val : init) {
            if (!val) {
                val = createZeroValue(elemType);
            }
        }
    //}*/
    return std::any(ArrayInitResult{init, notzeroele});
}

std::any SysYIRGenerator:: processConstArrayInit(SysYParser::ConstInitValContext *ctx, Type *elemType, SysYIRGenerator *generator, const std::vector<size_t> &staticDims){
        std::string dimStr = "";
    for (auto d : staticDims) dimStr += std::to_string(d) + " ";
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Const array dimensions: " + dimStr);

    // 预计算维度步长
    std::vector<size_t> strides(staticDims.size(), 1);
    for (int i = staticDims.size()-2; i >=0; --i)
        strides[i] = strides[i+1] * staticDims[i+1];
    
    size_t total = 1;
    for (auto d : staticDims) {
        total *= d;
    }

    std::vector<Value*> init(total, nullptr);
    size_t global_pos = 0;
    //bool isAllZero = true;
    int notzeroele = 0;

    std::function<void(SysYParser::ConstInitValContext*, size_t)> dfs = 
        [&](SysYParser::ConstInitValContext* node, size_t dim) {
            if (global_pos >= init.size()) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "Exceeding const array bounds, returning");
                return;
            }
            size_t start_pos = global_pos;

            // 处理当前节点
            if (node->constExp()) { // 标量元素

                Value* val = any_cast<Value*>(node->constExp()->accept(generator));

                if (val->getType()->isPointer() && !val->getType()->isArray()) {
                    val = builder.createLoadInst(val);
                }
                
                // 类型转换
                if (val->getType() != elemType) {
                    if (elemType->isInt() && val->getType()->isFloat()) {
                        val = builder.createFtoIInst(val);
                    }
                    else if (elemType->isFloat() && val->getType()->isInt()) {
                        val = builder.createItoFInst(val);
                    }
                }
                
                auto *cv = dynamic_cast<ConstantValue*>(val);
                if (!cv || !cv->isZero()) notzeroele++;
                init[global_pos++] = val;

            } 
            else { // 嵌套列表
                
                size_t childCount = 0;
                
                if(dim > 0)
                if (global_pos % strides[dim-1] != 0) {
                    size_t step = strides[dim-1];
                    size_t new_pos = ((global_pos / step) + 1) * step;
                    global_pos = std::min(new_pos, init.size());  // 防止越界
                }
                size_t start_of_current_array = global_pos; // 记录当前子数组起始位置
                for (auto child : node->constInitVal()) {
                    dfs(child, dim + 1);
                    childCount++;
                    
                }
                
                // 对齐到当前维度的结束位置
                 if (dim > 0) {
                    size_t step = strides[dim-1];
                    size_t end_of_current_array = start_of_current_array + step;
                    // 如果未填充满当前子数组，强制跳到结束位置
                    if (global_pos < end_of_current_array) {
                        global_pos = std::min(end_of_current_array, init.size());
                    }
                }
            }

        };

    dfs(ctx, 0); // 从最外层开始处理

    size_t filled = 0;
    for (auto val : init) {
        if (val) filled++;
    }
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                    "Const array filled elements: " + std::to_string(filled) + "/" + std::to_string(total));


    
    /*for (auto& val : init) {
        if (!val) {
            val = createZeroValue(elemType);
        }
    }*/
    //}
    return std::any(ArrayInitResult{init, notzeroele});
}
/**
 * Processes global declarations (const/var) in SysY language and generates corresponding IR.
 *
 * @param ctx The declaration context from the parser
 * @return A vector of Value pointers representing the processed global variables
 * @author zyj
 *
 * This method handles two types of global declarations:
 * - Constant declarations (constDecl): Processes const variables with their initializations
 * - Variable declarations (varDecl): Processes regular variables with optional initializations
 *
 * The method extracts type information, identifiers, and initialization values from the AST,
 * processes them through respective helper methods (processConstDef/processVarDef),
 * and returns a collection of generated IR Values.
 *
 * Debug information about global variables is printed to stderr.
 */

std::any SysYIRGenerator::visitGlobalDecl(SysYParser::DeclContext *ctx)
{
    bool isConst;
    SysYParser::BTypeContext *btype = nullptr;
    std::vector<Value *>      vs;
    isGlobaltContext = true;
    try
    {
        //处理常量
        if (auto constDecl = ctx->constDecl())
        {
            isConst = true;
            btype = constDecl->bType();
            if (!btype)
                return vs;

            for (auto constDef : constDecl->constDef())
            {
                if (!constDef->IDENT())
                    continue;

                auto name = constDef->IDENT()->getText();
                auto initVal = constDef->constInitVal();
                
                if (!initVal)
                    continue;

                //解析数组
                std::vector<size_t> dimensions;
                for (auto dimExpr : constDef->constExp()) {
                    // 解析维度表达式
                    auto dimValue = visit(dimExpr);
                    
                    if (dimValue.type() == typeid(Value*)) {
                        Value* value = std::any_cast<Value*>(dimValue);
                        
                        if (auto constVal = dynamic_cast<ConstantValue*>(value)) {
                            if (constVal->getType()->isInt()) {
                                dimensions.push_back(static_cast<size_t>(constVal->getInt()));
                            }
                        }
                    }
                }
                
                try
                {    
                    vs.push_back(any_cast<Value *>(processConstDef(btype, name, initVal, isConst, dimensions)));        
                }
                catch (...)
                {
                    continue;
                }
            }
        }
        else if (auto varDecl = ctx->varDecl())
        {
            isConst = false;
            btype = varDecl->bType();
            if (!btype)
                return vs;

            for (auto varDef : varDecl->varDef())
            {
                if (!varDef->IDENT())
                    continue;

                auto name = varDef->IDENT()->getText();
                auto initVal = varDef->initVal();
                
               // 解析数组维度
                std::vector<size_t> dimensions;
                
            
                for (auto dimExpr : varDef->constExp()) {
                    // 解析维度表达式
                    auto dimValue = visit(dimExpr);
                    
                    if (dimValue.type() == typeid(Value*)) {
                        Value* value = std::any_cast<Value*>(dimValue);
                        
                        if (auto constVal = dynamic_cast<ConstantValue*>(value)) {
                            if (constVal->getType()->isInt()) {
                                dimensions.push_back(static_cast<size_t>(constVal->getInt()));
                            }
                        }
                    }
                }
            

            try {
            // 调用 processVarDef 获取结果，这里假设返回的是 GlobalValue* 类型
            auto result = processVarDef(btype, name, initVal, isConst, dimensions);

            // 检查 result 的类型是否是 GlobalValue*
            if (result.type() == typeid(GlobalValue*)) {
                // 将 GlobalValue* 转换为 Value*，假设 GlobalValue 继承自 Value
                auto globalValue = std::any_cast<GlobalValue*>(result);
                vs.push_back(globalValue);  // 将 GlobalValue* 添加到 vs 中
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Added to vs: " + std::to_string(vs.size()) + " globals.");
            } else {
                // 如果类型不匹配，打印调试信息
                DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN,
                               "Unexpected type in processVarDef for variable " + name +
                               ": expected GlobalValue*, got " + std::string(result.type().name()));
            }
        } catch (const std::bad_any_cast& e) {
            // 捕获 std::bad_any_cast 异常并打印错误信息
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Bad any_cast for variable " + name + ": " + e.what());
        } catch (const std::exception& e) {
            // 捕获其他标准异常并打印错误信息
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Exception in processVarDef for variable " + name + ": " + e.what());
        } catch (...) {
            // 捕获其他未知异常并打印错误信息
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Unknown exception in processVarDef for variable " + name);
        }


            }
        }

        // 打印所有全局变量
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "\n[DEBUG] Current global variables in module:");
        // Note: module->print() output is redirected to debug system
        std::ostringstream oss;
        module->print(oss);
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, oss.str());
    }
    catch (...)
    {
        return vs;
    }
    return vs;
}

std::any SysYIRGenerator::visitLocalDecl(SysYParser::DeclContext *ctx)
{
    bool                      isConst = false;
    SysYParser::BTypeContext *btype = nullptr;
    std::vector<Value *>      localVars;
    isGlobaltContext = false;

    try
    {
        // 处理常量声明
        if (auto constDecl = ctx->constDecl())
        {
            
            isConst = true;
            btype = constDecl->bType();
            if (!btype)
                return localVars;

            // 遍历所有常量定义
            for (auto constDef : constDecl->constDef())
            {
                if (!constDef->IDENT())
                    continue;

                std::string name = constDef->IDENT()->getText();
                auto        initVal = constDef->constInitVal();
                //解析数组
                std::vector<size_t> dimensions;
                /*auto expResult = initVal->exp()->accept(this);

                // 处理整型字面量
                if (expResult.type() == typeid(int))
                {
                    int val = std::any_cast<int>(expResult);
                    if (baseType->isFloat())
                    {
                        initValue = ConstantValue::get(static_cast<float>(val));
                        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Created float constant: " + std::to_string(val) + ".0");
                    }
                    else
                    {
                        initValue = ConstantValue::get(val);
                    }
                }*/
                
                for (auto dimExpr : constDef->constExp()) {
                    // 解析维度表达式
                    auto dimValue = visit(dimExpr);
                    
                    if (dimValue.type() == typeid(Value*)) {
                        Value* value = std::any_cast<Value*>(dimValue);
                        
                        if (auto constVal = dynamic_cast<ConstantValue*>(value)) {
                            if (constVal->getType()->isInt()) {
                                dimensions.push_back(static_cast<size_t>(constVal->getInt()));
                            }
                        }
                    }
                }
                
                // 处理常量初始化
                try
                {
                    Value *var = any_cast<Value *>(processConstDef(btype, name, initVal, isConst,dimensions));
                    localVars.push_back(var);
                }
                catch (...)
                {
                    continue;
                }
            }
        }
        // 处理变量声明
        else if (auto varDecl = ctx->varDecl())
        {
            isConst = false;
           
            btype = varDecl->bType();
            if (!btype)
                return localVars;

            // 遍历所有变量定义
            for (auto varDef : varDecl->varDef())
            {
                if (!varDef->IDENT())
                    continue;

                std::string name = varDef->IDENT()->getText();
                auto        initVal = varDef->initVal();
               // 解析数组维度
                std::vector<size_t> dimensions;
                for (auto dimExpr : varDef->constExp()) {
                    // 解析维度表达式
                    auto dimValue = visit(dimExpr);
                    
                    if (dimValue.type() == typeid(Value*)) {
                        Value* value = std::any_cast<Value*>(dimValue);
                        
                        if (auto constVal = dynamic_cast<ConstantValue*>(value)) {
                            if (constVal->getType()->isInt()) {
                                dimensions.push_back(static_cast<size_t>(constVal->getInt()));
                            }
                        }
                    }
                }

                try
                {
                    Value *var = any_cast<Value *>(processVarDef(btype, name, initVal, false, dimensions));
                    localVars.push_back(var);
                }
                catch (...)
                {
                    continue;
                }
            }
        }
    }
    catch (...)
    {
        return localVars;
    }

    return localVars;
}
}