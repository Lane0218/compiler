#include "SysYIRGenerator.h"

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
std::any SysYIRGenerator::processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator)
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

// std::any SysYIRGenerator::processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator)
// {
//     auto getExprValue = [&]() -> Value *
//     {
//         try
//         {
//             auto result = ctx->exp()->accept(generator);

//             if (result.type() == typeid(Value *))
//             {
//                 return any_cast<Value *>(result);
//             }
//             else if (result.type() == typeid(int))
//             {
//                 return ConstantValue::get(any_cast<int>(result));
//             }
//             else if (result.type() == typeid(float))
//             {
//                 return ConstantValue::get(any_cast<float>(result));
//             }
//             throw std::runtime_error("Unsupported type");
//         }
//         catch (...)
//         {
//             return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
//         }
//     };

//     if (ctx->exp())
//     {
//         try
//         {
//             Value *value = getExprValue();

//             if (!value->getType()->isInt() && !value->getType()->isFloat())
//             {
//                 throw std::runtime_error("Initializer type mismatch");
//             }

//             if (type != value->getType())
//             {
//                 return type->isInt() ? builder.createFtoIInst(value) : builder.createItoFInst(value);
//             }
//             return value;
//         }
//         catch (...)
//         {
//             return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
//         }
//     }

/*else
{
    // 数组初始化
    std::vector<Value*> elements;
    for (auto initVal : ctx->initVal()) {
        elements.push_back(any_cast<Value*>(processVarInit(initVal, type, generator))); // 递归调用
    }

    // 如果是全局作用域，创建全局数组
    if (mTables.isGlobalScope()) {
        if (elements.empty()) {
            // 如果数组为空，创建一个零初始化的全局常量
            return module->createGlobalValue("", type, {}, nullptr);
        }
        else {
            // 如果数组不为空，创建一个全局数组
            return module->createGlobalValue("", type, {}, elements); // ✅ 使用所有元素;
        }
    }

    // 如果是局部作用域，创建局部数组
    else {
        return createLocalArray(type, elements);
    }
}*/
// }

std::any SysYIRGenerator::processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator)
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
    /*
    else {
        std::vector<Value*> elements;
        for (auto initVal : ctx->initVal()) {
            elements.push_back(any_cast<Value*>(
                processConstInit(initVal, type, generator)
            );
        }

        // 全局常量数组（编译期内存映像）
        if (mTables.isGlobalScope()) {
            return module->createGlobalValue(
                "",
                ArrayType::get(type, elements.size()),
                 true,  // 标记为常量
                elements.empty() ? nullptr : elements
            );
        }
        // 局部常量数组（需支持常量折叠）
        else {
            auto arr = builder.createAllocaInst(ArrayType::get(type, elements.size()));
            builder.initArrayWithConstants(arr, elements); // 常量初始化器
            return static_cast<Value*>(arr);
        }
    }*/
    return nullptr;
}

// 安全转换工具函数
static Type *safeConvertToType(std::any &value, const char *location)
{
    try
    {
        // 先尝试直接转换
        if (value.type() == typeid(Type *))
        {
            return std::any_cast<Type *>(value);
        }

        throw std::runtime_error("Unsupported type");
    }
    catch (...)
    {
        std::cerr << "ERROR: Failed to convert to Type* at " << location << "\nActual type: " << value.type().name() << std::endl;
        throw;
    }
}

Type *safeResolveType(SysYParser::BTypeContext *btype)
{
    // 优先通过语法树直接判断类型
    if (btype->INT())
    {
        std::cerr << "Resolved type: INT" << std::endl;
        return Type::getIntType();
    }
    else if (btype->FLOAT())
    {
        std::cerr << "Resolved type: FLOAT" << std::endl;
        return Type::getFloatType();
    }
    else
        return nullptr;
}

std::any SysYIRGenerator::processVarDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst)
{
    // 安全获取类型
    Type *baseType = safeResolveType(btype);
    // 创建指针类型
    Type *pointerType = Type::getPointerType(baseType);
    // 处理初始化值
    Value *init = nullptr;
    if (initVal)
    {
        init = any_cast<Value *>(processVarInit(initVal, baseType, this));
    }

    if (mTables.isGlobalScope())
    {
        GlobalValue *globalVar = module->createGlobalValue(name, pointerType, {}, init);
        // GlobalValue *globalVar = module->createGlobalValue(name, baseType, {}, init);
        mTables.insert(name, globalVar);
        return std::make_any<Value *>(static_cast<Value *>(globalVar));
    }
    else
    {
        AllocaInst *localVar = builder.createAllocaInst(pointerType, {}, name);
        if (init)
        {
            builder.createStoreInst(init, localVar);
        }
        mTables.insert(name, localVar);
        return std::make_any<Value *>(static_cast<Value *>(localVar));
    }
}
/*
std::any SysYIRGenerator::processConstDef(
    SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst)
{
    // 获取基本类型
    Type *baseType = any_cast<Type *>(visitBType(btype));
    Type *pointerType = Type::getPointerType(baseType);

    // 处理初始化值
    Value *init = nullptr;
    if (initVal)
    {
        init = any_cast<Value *>(processConstInit(initVal, baseType, this));
    }

    // 根据作用域创建不同类型的常量
    if (mTables.isGlobalScope())
    {
        // 创建全局常量
        GlobalValue *globalVar = module->createGlobalValue(name, pointerType, {}, init);
        globalVar->setConstant(true); // 设置为常量

        // 插入符号表
        mTables.insert(name, globalVar);
        return globalVar;
    }
    else
    {
        // 创建局部变量（局部常量在 IR 层面就是局部变量）
        AllocaInst *localVar = builder.createAllocaInst(pointerType, {}, name);
        if (init)
        {
            builder.createStoreInst(init, localVar);
        }
        mTables.insert(name, localVar);
        return localVar;
    }
}*/
std::any SysYIRGenerator::processConstDef(
    SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst)
{
    // 类型解析（与变量处理共用逻辑）
    Type  *baseType = safeResolveType(btype);
    Type  *pointerType = Type::getPointerType(baseType);
    Value *init = nullptr;
    // 必须提供初始化值
    if (initVal)
    {
        init = any_cast<Value *>(processConstInit(initVal, baseType, this));
    }

    // 全局常量处理
    if (mTables.isGlobalScope())
    {
        GlobalValue *globalConst = module->createGlobalValue(name, pointerType, {}, // 关键区别：标记为只读
            init);
        globalConst->setConstant(true); // 设置为常量
        mTables.insert(name, globalConst);
        return std::make_any<Value *>(static_cast<Value *>(globalConst));
    }
    // 局部常量处理
    else
    {
        // 创建常量存储空间（编译器可能优化为直接使用常量值）
        AllocaInst *constStorage = builder.createAllocaInst(pointerType, {}, name + ".const");

        // 生成初始化指令（禁止后续修改）
        builder.createStoreInst(init, constStorage, {});

        // 插入符号表并标记为常量
        mTables.insert(name, constStorage);
        return std::make_any<Value *>(static_cast<Value *>(constStorage));
    }
}

// 处理数组变量
/*std::any SysYIRGenerator::processArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool
isConst, const std::vector<Value*>& dims)
{
    // 获取基本类型
    Type *baseType = any_cast<Type *>(visitBType(btype));
    Type *pointerType = Type::getPointerType(baseType);

    // 处理初始化值
    Value* init = nullptr;
    if (initVal)
    {
        init = any_cast<Value*>(processVarInit(initVal, baseType, this));
    }

    // 根据作用域创建变量
    if (mTables.isGlobalScope()) {
        // 创建全局数组
        GlobalValue *globalVar = module->createGlobalValue(name, pointerType, dims, init);
        if (isConst) {
            globalVar->setConstant(true);  // 只有全局常量才需要设置
        }
        mTables.insert(name, globalVar);
        return globalVar;
    }
    else {
        // 创建局部数组
        AllocaInst *localVar = builder.createAllocaInst(pointerType, dims, name);
        if (init) {
            builder.createStoreInst(init, localVar);
        }
        mTables.insert(name, localVar);
        return localVar;
    }
}

// 处理数组常量
std::any SysYIRGenerator::processConstArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal,
bool isConst, const std::vector<Value*>& dims)
{
    // 获取基本类型
    Type *baseType = any_cast<Type *>(visitBType(btype));
    Type *pointerType = Type::getPointerType(baseType);

    // 处理初始化值
    Value* init = nullptr;
    if (initVal)
    {
        init = any_cast<Value*>(processConstInit(initVal, baseType, this));
    }

    // 根据作用域创建变量
    if (mTables.isGlobalScope()) {
        // 创建全局常量数组
        GlobalValue *globalVar = module->createGlobalValue(name, pointerType, dims, init);
        globalVar->setConstant(true);  // 设置为常量
        mTables.insert(name, globalVar);
        return globalVar;
    }
    else {
        // 创建局部数组（局部常量在 IR 层面就是局部变量）
        AllocaInst *localVar = builder.createAllocaInst(pointerType, dims, name);
        if (init) {
            builder.createStoreInst(init, localVar);
        }
        mTables.insert(name, localVar);
        return localVar;
    }
}*/

std::any SysYIRGenerator::visitGlobalDecl(SysYParser::DeclContext *ctx)
{
    bool                      isConst;
    SysYParser::BTypeContext *btype = nullptr;
    std::vector<Value *>      vs;

    try
    {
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

                try
                {
                    vs.push_back(any_cast<Value *>(processConstDef(btype, name, initVal, isConst)));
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

                try
                {
                    vs.push_back(any_cast<Value *>(processVarDef(btype, name, initVal, false)));
                }
                catch (...)
                {
                    continue;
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

                // 处理常量初始化
                try
                {
                    Value *var = any_cast<Value *>(processConstDef(btype, name, initVal, isConst));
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

                // 处理变量初始化
                try
                {
                    Value *var = any_cast<Value *>(processVarDef(btype, name, initVal, isConst));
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