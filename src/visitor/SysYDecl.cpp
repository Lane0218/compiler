#include "visitor/SysYIRGenerator.h"
#include <numeric>  // 提供 std::accumulate
#include <functional> // 提供 std::multiplies
#include <variant>
#include <iostream>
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

/**
 * @brief 处理变量初始化,支持标量和数组的初始化
 * @param ctx SysYParser的InitVal上下文指针
 * @param type 变量的类型
 * @param generator SysYIR生成器指针
 * @return std::any 返回初始化后的Value*值
 *
 * 该函数根据上下文处理变量的初始化:
 * - 对于标量变量,直接返回表达式的值
 * - 对于数组变量,递归处理每个元素的初始化,并创建数组初始化器
 */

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

/**
 * @brief 处理变量初始化，生成相应的IR代码
 *
 * @param ctx SysYParser解析出的初始化值上下文
 * @param type 变量的类型
 * @param generator SysYIRGenerator实例，用于生成IR代码
 * @return std::any 返回初始化值的IR表示
 * @author ljc
 */

std::any SysYIRGenerator::processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<Value*>& dims)
{

    auto getExprValue = [&]() -> Value *
    {
        try
        {
            auto result = ctx->exp()->accept(generator);

            // 处理变量引用情况
            if (result.type() == typeid(Value *))
            {
                Value *val = any_cast<Value *>(result);
                // 如果是变量引用（指针类型），需要先加载值
                if (val->getType()->isPointer() && !val->getType()->isFunction())
                {
                    val = builder.createLoadInst(val);
                }
                return val;
            }
            else if (result.type() == typeid(int))
            {
                return ConstantValue::get(any_cast<int>(result));
            }
            else if (result.type() == typeid(float))
            {
                return ConstantValue::get(any_cast<float>(result));
            }
            throw std::runtime_error("Unsupported type");
        }
        catch (...)
        {
            return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
    };  


    if (ctx->exp())
    {
        try
        {
            Value *value = getExprValue();

            // 类型检查
            if (!value->getType()->isInt() && !value->getType()->isFloat())
            {
                throw std::runtime_error("Initializer type mismatch");
            }

            // 类型转换处理
            if (type != value->getType())
            {
                if (type->isInt() && value->getType()->isFloat())
                {
                    return builder.createFtoIInst(value);
                }
                else if (type->isFloat() && value->getType()->isInt())
                {
                    return builder.createItoFInst(value);
                }
                else
                {
                    throw std::runtime_error("Type mismatch in initialization");
                }
            }
            return value;
        }
        catch (...)
        {
            return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
    }
    // 处理没有表达式的情况（如数组初始化）
    return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
}



/**
 * Process constant initialization expressions in SysY language
 * 
 * @param ctx The constant initialization value context from parser
 * @param type Expected type for the initialization
 * @param generator Reference to the IR generator instance
 * @return std::any containing either a constant Value* or nullptr
 * @author zyj
 * 
 * This function handles two cases:
 * 1. Scalar constant initialization - evaluates constant expressions
 * 2. Array initialization (currently commented out)
 * 
 * Performs compile-time constant evaluation and type checking.
 * Supports implicit conversions between int and float literals.
 * Throws runtime_error if initialization is invalid or non-constant.
 */
std::any SysYIRGenerator::processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<size_t>& dims)
{
    auto getConstExpr = [&]() -> Value *
    {
        // 常量表达式必须能静态求值
        auto result = ctx->constExp()->accept(generator);
        // auto result = ctx->exp()->accept(generator);

        // 处理字面量直接返回常量
        if (result.type() == typeid(int))
        {
            return ConstantValue::get(any_cast<int>(result));
        }
        else if (result.type() == typeid(float))
        {
            return ConstantValue::get(any_cast<float>(result));
        }

        // 处理常量表达式计算结果
        if (Value *v = any_cast<Value *>(result))
        {
            // 验证是否为编译期常量
            if (!v->isConstant())
            {
                throw std::runtime_error("Non-constant in const initialization");
            }
            return v;
        }

        throw std::runtime_error("Invalid const initializer");
    };

    // 标量初始化
    if (ctx->constExp())
    {
        Value *value = getConstExpr();

        // 类型严格匹配检查
        if (type != value->getType())
        {
            // 允许整型和浮点字面量隐式转换
            if (ConstantValue *cv = dynamic_cast<ConstantValue *>(value))
            {
                if (type->isInt() && cv->isFloat())
                {
                    return ConstantValue::get(static_cast<int>(cv->getFloat()));
                }
                else if (type->isFloat() && cv->isInt())
                {
                    return ConstantValue::get(static_cast<float>(cv->getInt()));
                }
            }
            throw std::runtime_error("Const init type mismatch");
        }
        return value;
    }
    // 数组初始化
    
    
    return nullptr;
}

Type *safeResolveType(SysYParser::BTypeContext *btype)
{
    // 优先通过语法树直接判断类型

    if (btype->INT())
    {
        std::cerr << "Resolved type: INT" << std::endl;
        return Type::getI32Type();
    }
    else if (btype->FLOAT())
    {
        std::cerr << "Resolved type: FLOAT" << std::endl;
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

    std::cerr << "[DEBUG] Processing variable: " << name 
              << ", isConst: " << (isConst ? "true" : "false") 
              << ", dimensions: [";
    for (size_t dim : dimensions) {
        std::cerr << dim << " ";
    }
    std::cerr << "]" << std::endl;


    // 1. 安全获取基本类型（增加调试输出）
    Type *baseType = safeResolveType(btype);
    if (!baseType)
    {
        std::cerr << "ERROR: Failed to resolve type for variable " << name << std::endl;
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
            std::cerr << "ERROR: Invalid pointer type for variable " << name << " (base type: " << (baseType ? baseType->kind : -1) << ")" << std::endl;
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
                        std::cout << "Created float constant: " << val << ".0" << std::endl;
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
            std::cerr << "WARNING: Type cast failed for variable " << name << ": " << e.what() << std::endl;
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
        catch (...)
        {
            std::cerr << "WARNING: Unknown error initializing variable " << name << std::endl;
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
                auto result = processArrayInit(initVal, baseType, this, dimensions);

                // 确保这里得到的是 std::vector<Value*> 类型
                auto elem = std::any_cast<std::vector<Value*>>(result);
                // 打印 elem 中的所有元素
                std::cout << "Array elements: ";
                for (auto *e : elem) {
                    // 确保 e 不是 nullptr
                    if (e) {
                        e->print(std::cout);  // 假设 Value 类有 print 方法
                    } else {
                        std::cout << "nullptr";
                    }
                    std::cout << " ";  // 输出一个空格分隔每个元素
                }
                std::cout << std::endl;
                // 创建 ConstantArrayValue
                ConstantArrayValue* gv = ConstantArrayValue::get(baseType, elem, dimensions);
                // 创建全局变量
                GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, gv,isConst);
                mTables.insert(name, globalarray,arrType);
                return globalarray;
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

        // 分配一次内存，够整个数组用
        AllocaInst *alloca = builder.createAllocaInst(pointerType, dims, name);
        if (!alloca) {
            std::cerr << "ERROR: Failed to allocate memory for " << name << std::endl;
            throw std::runtime_error("Memory allocation failed");
        }

        // 处理数组初始化
        if (!dimensions.empty()) {
            Type* arrayType = ArrayType::get(baseType, dimensions);
            if(initVal){
                auto result = processArrayInit(initVal, baseType, this, dimensions);
                auto elem = std::any_cast<std::vector<Value*>>(result);
                size_t index = 0;
                std::vector<size_t> strides(dimensions.size(), 1);
                for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];

                for (auto *e : elem) {
                    if (e) {
                        Value *indexValue = ConstantValue::get(static_cast<int>(index));
                        // 2. 计算存储位置（使用 CreateGEP）
                        // CreateGEP 计算指针偏移，得到目标地址
                        std::string regName = name + "_" + std::to_string(index);  
                        //Value * addr = std::any_cast<Value *>(builder.createGetElementPtrInst(baseType, alloca, {indexValue}, {}, {}, regName));
                         // 生成多维索引（例如 dimensions=[2,3], linearIndex=4 → indices=[1,1]）
                        std::vector<Value*> indices;
                        size_t remaining = index;
                       
                        for (size_t dimSize : strides) {
                            indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                            remaining %= dimSize;
                        }
                        // 预计算维度步长

                        /* 构建 GEP 索引 [0, i, j, ...]
                        std::vector<Value*> gepIndices;
                        gepIndices.push_back(ConstantValue::get(0)); // 必须的初始0索引
                        for (auto* idx : indices) {
                            gepIndices.push_back(idx);
                        }*/
                        GetElementPtrInst * addr = builder.createGetElementPtrInst(pointerType, alloca, indices, dimensions, {0}, regName);
                        LoadInst* load = builder.createLoadInst(static_cast<Value*>(addr));
                        
                        // 3. 存储到指定地址
                        builder.createStoreInst(e, static_cast<Value*>(addr));                 
                    }
                    index++;
                }

                mTables.insert(name, alloca, arrayType);
                return static_cast<Value*>(alloca);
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
                    std::cerr << "WARNING: Type mismatch when storing to " << name
                            << " (expected " << baseType->kind << ", got "
                            << initValue->getType()->kind << ")" << std::endl;
                }
                builder.createStoreInst(initValue, alloca);
            } catch (...) {
                std::cerr << "WARNING: Failed to store initial value for " << name << std::endl;
            }
        }

        mTables.insert(name, alloca);
        return static_cast<Value*>(alloca);
    }

}

std::any SysYIRGenerator::processConstDef(
    SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst, std::vector<size_t> dimensions)
{

    // 1. 安全获取基本类型（增加调试输出）
    Type *baseType = safeResolveType(btype);
    if (!baseType)
    {
        std::cerr << "ERROR: Failed to resolve type for variable " << name << std::endl;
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
            std::cerr << "ERROR: Invalid pointer type for variable " << name << " (base type: " << (baseType ? baseType->kind : -1) << ")" << std::endl;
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
                        std::cout << "Created float constant: " << val << ".0" << std::endl;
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
            std::cerr << "WARNING: Type cast failed for variable " << name << ": " << e.what() << std::endl;
            initValue = baseType->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
        catch (...)
        {
            std::cerr << "WARNING: Unknown error initializing variable " << name << std::endl;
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
                auto result = processConstArrayInit(initVal, baseType, this, dimensions);

                // 确保这里得到的是 std::vector<Value*> 类型
                auto elem = std::any_cast<std::vector<Value*>>(result);
                // 打印 elem 中的所有元素
                std::cout << "Array elements: ";
                for (auto *e : elem) {
                    // 确保 e 不是 nullptr
                    if (e) {
                        e->print(std::cout);  // 假设 Value 类有 print 方法
                    } else {
                        std::cout << "nullptr";
                    }
                    std::cout << " ";  // 输出一个空格分隔每个元素
                }
                std::cout << std::endl;
                // 创建 ConstantArrayValue
                ConstantArrayValue* gv = ConstantArrayValue::get(baseType, elem, dimensions);
                // 创建全局变量
                GlobalValue* globalarray = module->createGlobalValue(name, pointerType, dims, gv,isConst);
                mTables.insert(name, globalarray,arrType);
                return globalarray;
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

        // 分配一次内存，够整个数组用
        AllocaInst *alloca = builder.createAllocaInst(pointerType, dims, name);
        if (!alloca) {
            std::cerr << "ERROR: Failed to allocate memory for " << name << std::endl;
            throw std::runtime_error("Memory allocation failed");
        }

        // 处理数组初始化
        if (!dimensions.empty()) {
            Type* arrayType = ArrayType::get(baseType, dimensions);
            if(initVal){
                auto result = processConstArrayInit(initVal, baseType, this, dimensions);
                auto elem = std::any_cast<std::vector<Value*>>(result);
                size_t index = 0;
                std::vector<size_t> strides(dimensions.size(), 1);
                for (int i = dimensions.size()-2; i >=0; --i)
                        strides[i] = strides[i+1] * dimensions[i+1];

                for (auto *e : elem) {
                    if (e) {
                        Value *indexValue = ConstantValue::get(static_cast<int>(index));
                        // 2. 计算存储位置（使用 CreateGEP）
                        // CreateGEP 计算指针偏移，得到目标地址
                        std::string regName = name + "_" + std::to_string(index);  
                        //Value * addr = std::any_cast<Value *>(builder.createGetElementPtrInst(baseType, alloca, {indexValue}, {}, {}, regName));
                         // 生成多维索引（例如 dimensions=[2,3], linearIndex=4 → indices=[1,1]）
                        std::vector<Value*> indices;
                        size_t remaining = index;
                       
                        for (size_t dimSize : strides) {
                            indices.push_back(ConstantValue::get(static_cast<int>(remaining / dimSize)));
                            remaining %= dimSize;
                        }
                        // 预计算维度步长

                        /* 构建 GEP 索引 [0, i, j, ...]
                        std::vector<Value*> gepIndices;
                        gepIndices.push_back(ConstantValue::get(0)); // 必须的初始0索引
                        for (auto* idx : indices) {
                            gepIndices.push_back(idx);
                        }*/
                        GetElementPtrInst * addr = builder.createGetElementPtrInst(pointerType, alloca, indices, dimensions, {0}, regName);
                        LoadInst* load = builder.createLoadInst(static_cast<Value*>(addr));
                        
                        // 3. 存储到指定地址
                        builder.createStoreInst(e, static_cast<Value*>(addr));                 
                    }
                    index++;
                }

                mTables.insert(name, alloca, arrayType);
                return static_cast<Value*>(alloca);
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
                    std::cerr << "WARNING: Type mismatch when storing to " << name
                            << " (expected " << baseType->kind << ", got "
                            << initValue->getType()->kind << ")" << std::endl;
                }
                builder.createStoreInst(initValue, alloca);
            } catch (...) {
                std::cerr << "WARNING: Failed to store initial value for " << name << std::endl;
            }
        }

        mTables.insert(name, alloca);
        return static_cast<Value*>(alloca);
    }

}

std::any SysYIRGenerator::processArrayInit(
    SysYParser::InitValContext* ctx,
    Type* elemType,
    SysYIRGenerator* generator,
    const std::vector<size_t>& staticDims)
{
    for (auto d : staticDims) std::cout << d << " ";
    std::cout << std::endl;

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

    std::function<void(SysYParser::InitValContext*, size_t)> dfs = 
        [&](SysYParser::InitValContext* node, size_t dim) {
            if (global_pos >= init.size()) {
                std::cout << "!!! Exceeding array bounds, returning !!!" << std::endl;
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
                
                for (auto child : node->initVal()) {
                    dfs(child, dim + 1);
                    childCount++;
                    
                }
                
                // 对齐到当前维度的结束位置
                if(dim > 0)
                if (global_pos % strides[dim-1] != 0) {
                    size_t step = strides[dim-1];
                    size_t new_pos = ((global_pos / step) + 1) * step;
                    global_pos = std::min(new_pos, init.size());  // 防止越界
                }
            }

        };

    dfs(ctx, 0); // 从最外层开始处理

    size_t filled = 0;
    for (auto val : init) {
        if (val) filled++;
    }
    std::cout << "Filled elements: " << filled << "/" << total << std::endl;

    // 全局变量填充剩余零值（保险）
    if (mTables.isGlobalScope()) {

        for (auto& val : init) {
            if (!val) {
                val = createZeroValue(elemType);
            }
        }
    }
    return init;
}

std::any SysYIRGenerator:: processConstArrayInit(SysYParser::ConstInitValContext *ctx, Type *elemType, SysYIRGenerator *generator, const std::vector<size_t> &staticDims){
        for (auto d : staticDims) std::cout << d << " ";
    std::cout << std::endl;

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

    std::function<void(SysYParser::ConstInitValContext*, size_t)> dfs = 
        [&](SysYParser::ConstInitValContext* node, size_t dim) {
            if (global_pos >= init.size()) {
                std::cout << "!!! Exceeding array bounds, returning !!!" << std::endl;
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
                
                for (auto child : node->constInitVal()) {
                    dfs(child, dim + 1);
                    childCount++;
                    
                }
                
                // 对齐到当前维度的结束位置
                if(dim > 0)
                if (global_pos % strides[dim-1] != 0) {
                    size_t step = strides[dim-1];
                    size_t new_pos = ((global_pos / step) + 1) * step;
                    global_pos = std::min(new_pos, init.size());  // 防止越界
                }
            }

        };

    dfs(ctx, 0); // 从最外层开始处理

    size_t filled = 0;
    for (auto val : init) {
        if (val) filled++;
    }
    std::cout << "Filled elements: " << filled << "/" << total << std::endl;

    // 全局变量填充剩余零值（保险）
    if (mTables.isGlobalScope()) {

        for (auto& val : init) {
            if (!val) {
                val = createZeroValue(elemType);
            }
        }
    }
    return init;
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
                std::cerr << "Added to vs: " << vs.size() << " globals." << std::endl;
            } else {
                // 如果类型不匹配，打印调试信息
                std::cerr << "Unexpected type in processVarDef for variable " 
                        << name << ": expected GlobalValue*, got " 
                        << result.type().name() << std::endl;
            }
        } catch (const std::bad_any_cast& e) {
            // 捕获 std::bad_any_cast 异常并打印错误信息
            std::cerr << "Bad any_cast for variable " << name << ": " << e.what() << std::endl;
        } catch (const std::exception& e) {
            // 捕获其他标准异常并打印错误信息
            std::cerr << "Exception in processVarDef for variable " << name << ": " << e.what() << std::endl;
        } catch (...) {
            // 捕获其他未知异常并打印错误信息
            std::cerr << "Unknown exception in processVarDef for variable " << name << std::endl;
        }


            }
        }

        // 打印所有全局变量
        std::cerr << "\n[DEBUG] Current global variables in module:" << std::endl;
        module->print(std::cerr);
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