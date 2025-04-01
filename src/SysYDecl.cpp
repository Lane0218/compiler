#include"SysYIRGenerator.h"

/*----------------------------------*/
/*----------全局变量声明-------------*/
/*----------------------------------*/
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
namespace sysy {

/*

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

*/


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
/*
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
*/
/*
std::any SysYIRGenerator::processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator)
{
    auto getExprValue = [&]() -> Value *
    {
        try
        {
            auto result = ctx->exp()->accept(generator);

            if (result.type() == typeid(Value *))
            {
                return any_cast<Value *>(result);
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

    // if (ctx->exp())
    // {
    //     try
    //     {
    //         Value *value = getExprValue();

    //         if (!value->getType()->isInt() && !value->getType()->isFloat())
    //         {
    //             throw std::runtime_error("Initializer type mismatch");
    //         }

    //         if (type != value->getType())
    //         {
    //             return type->isInt() ? builder.createFtoIInst(value) : builder.createIToFInst(value);
    //         }
    //         return value;
    //     }
    //     catch (...)
    //     {
    //         return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
    //     }
    // }
    else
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
    }
}*/

// 安全转换工具函数
/*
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
}

// 处理数组变量
std::any SysYIRGenerator::processArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool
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
}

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
    }
    catch (...)
    {
        return vs;
    }
    return vs;
}

Value *SysYIRGenerator::createLocalArray(Type *type, const std::vector<Value *> &elements)
{
    // 获取当前基本块
    BasicBlock *currentBlock = builder.getBasicBlock();

    if (!currentBlock)
    {
        return nullptr;
    }

    // 创建数组分配指令
    AllocaInst *alloca = builder.createAllocaInst(type, {}, "array");

    // 存储数组元素
    for (size_t i = 0; i < elements.size(); i++)
    {
        // 创建数组索引常量
        Value *index = ConstantValue::get(static_cast<int>(i));

        // 计算元素地址
        std::vector<Value *> indices = { index };
        Value               *elementPtr = builder.createLoadInst(alloca, indices);

        // 存储元素值
        builder.createStoreInst(elements[i], elementPtr);
    }

    return alloca;
}

std::any SysYIRGenerator::processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator)
{
    auto acceptFunc = [generator](SysYParser::ConstExpContext *expCtx) { return expCtx->accept(generator); };
    if (ctx->constExp())
    { // 标量常量初始化
        return any_cast<Value *>(acceptFunc(ctx->constExp())); // 使用 lambda
    }
    else
    {
        // 数组常量初始化
        std::vector<Value *> elements;
        for (auto initVal : ctx->constInitVal())
        {
            elements.push_back(any_cast<Value *>(processConstInit(initVal, type, generator))); // 递归调用
        }

        // 如果是全局作用域，创建全局常量数组
        if (mTables.isGlobalScope())
        {
            return module->createGlobalValue("", type, {}, elements[0]);
        }
        // 如果是局部作用域，创建局部常量数组
        else
        {
            return createLocalArray(type, elements);
        }
    }
}


*/
}