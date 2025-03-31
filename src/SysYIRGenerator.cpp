#include "SysYIRGenerator.h"
using namespace std;
#include <cxxabi.h>
namespace sysy
{

std::any SysYIRGenerator::visitModule(SysYParser::ModuleContext *ctx)
{
    // create the IR module
    auto pModule = new Module();
    assert(pModule);
    module.reset(pModule);
    // generates globals and functions
    visitCompUnit(ctx->compUnit());
    // return the IR module
    return pModule;
}

/**
 * @brief 访问编译单元节点，处理全局声明和函数定义
 * @param ctx 编译单元的语法上下文
 * @details 该函数遍历编译单元中的所有声明和函数定义:
 *          1. 首先处理所有全局变量声明
 *          2. 然后处理所有函数定义
 * @return nullptr
 */
/*
std::any SysYIRGenerator::visitCompUnit(SysYParser::CompUnitContext *ctx)
{
  // 需要增加符号表
  SymbolTable::GlobalScope scope(mTables);
  // 递归访问全局变量和函数
  for(auto decl : ctx->decl()){
    visit(decl);
  }
  for(auto funcDef : ctx->funcDef()){
    visit(funcDef);
  }
  return nullptr;
}

*/
std::any SysYIRGenerator::visitCompUnit(SysYParser::CompUnitContext *ctx)
{
    std::cerr << "===== ENTER visitCompUnit =====\n";

    // 进入全局作用域
    SymbolTable::GlobalScope scope(mTables);
    std::cerr << "Global scope entered. SymbolTable address: " << &mTables << "\n";

    try
    {
        // 处理全局声明
        std::cerr << "Processing " << ctx->decl().size() << " global declarations...\n";
        for (auto decl : ctx->decl())
        {
            std::cerr << "--- Processing declaration ---\n";
            auto result = visit(decl);

            if (!result.has_value())
            {
                std::cerr << "WARNING: decl returned empty value\n";
                continue;
            }

            try
            {
                auto values = std::any_cast<std::vector<Value *>>(result);
                std::cerr << "Decl added " << values.size() << " globals:\n";
                for (auto *val : values)
                {
                    std::cerr << "  " << val->getName() << " at " << val << " (type: "
                              << ")\n";
                }
            }
            catch (const std::bad_any_cast &e)
            {
                std::cerr << "ERROR: Invalid decl return type: " << e.what() << "\n";
            }
        }

        // 处理函数定义
        std::cerr << "\nProcessing " << ctx->funcDef().size() << " functions...\n";
        for (auto funcDef : ctx->funcDef())
        {
            std::cerr << "--- Processing function: " << funcDef->IDENT()->getText() << " ---\n";
            visit(funcDef); // 函数定义的返回值通常可忽略
        }
    }
    catch (const std::exception &e)
    {
        std::cerr << "CRASH in visitCompUnit: " << e.what() << "\n";
        throw; // 重新抛出以便外部捕获
    }

    std::cerr << "===== EXIT visitCompUnit =====\n";
    return nullptr;
}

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

    } /*
     else
     {
         return visitLocalDecl(ctx);
     }*/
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

     if (ctx->exp())
    {
        try
        {
            Value *value = getExprValue();

            if (!value->getType()->isInt() && !value->getType()->isFloat())
            {
                throw std::runtime_error("Initializer type mismatch");
            }

            if (type != value->getType())
            {
                return type->isInt() ? builder.createFtoIInst(value) : builder.createItoFInst(value);
            }
            return value;
        }
        catch (...)
        {
            return type->isInt() ? ConstantValue::get(0) : ConstantValue::get(0.0f);
        }
    }
>>>>>>> 3d96ff4034a98c756cc71073fa2fe1ff6022894d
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
}

std::any SysYIRGenerator::processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator)
{
    auto getConstExpr = [&]() -> Value* {
        // 常量表达式必须能静态求值
        auto result = ctx->constExp()->accept(generator);
        //auto result = ctx->exp()->accept(generator);
        
        // 处理字面量直接返回常量
        if (result.type() == typeid(int)) {
            return ConstantValue::get(any_cast<int>(result));
        } else if (result.type() == typeid(float)) {
            return ConstantValue::get(any_cast<float>(result));
        }
        
        // 处理常量表达式计算结果
        if (Value* v = any_cast<Value*>(result)) {
            // 验证是否为编译期常量
            if (!v->isConstant()) {
                throw std::runtime_error("Non-constant in const initialization");
            }
            return v;
        }
        
        throw std::runtime_error("Invalid const initializer");
    };

    // 标量初始化
    if (ctx->constExp()) {
        Value* value = getConstExpr();
        
        // 类型严格匹配检查
        if (type != value->getType()) {
            // 允许整型和浮点字面量隐式转换
            if (ConstantValue* cv = dynamic_cast<ConstantValue*>(value)) {
                if (type->isInt() && cv->isFloat()) {
                    return ConstantValue::get(static_cast<int>(cv->getFloat()));
                } else if (type->isFloat() && cv->isInt()) {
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
    Type *baseType = safeResolveType(btype);
    Type *pointerType = Type::getPointerType(baseType);
    Value *init = nullptr;
    // 必须提供初始化值
    if (initVal)
    {
        init = any_cast<Value *>(processConstInit(initVal, baseType, this));
    }


    // 全局常量处理
    if (mTables.isGlobalScope()) {
        GlobalValue *globalConst = module->createGlobalValue(
            name,
            pointerType,
            {},  // 关键区别：标记为只读
            init
        );
        globalConst->setConstant(true); // 设置为常量
        mTables.insert(name, globalConst);
        return std::make_any<Value*>(static_cast<Value*>(globalConst));
    }
    // 局部常量处理
    else {
        // 创建常量存储空间（编译器可能优化为直接使用常量值）
        AllocaInst *constStorage = builder.createAllocaInst(
            pointerType,
            {},
            name + ".const"
        );

        // 生成初始化指令（禁止后续修改）
        builder.createStoreInst(init, constStorage, {}); 

        // 插入符号表并标记为常量
        mTables.insert(name, constStorage);
        return std::make_any<Value*>(static_cast<Value*>(constStorage));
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
    }
    catch (...)
    {
        return vs;
    }
    return vs;
}

// zlyTODO:FUNCDEF
/**
 * @brief 访问函数定义节点，生成IR中的函数定义
 * @param ctx 函数定义的语法树节点上下文
 * @return nullptr
 *
 * 该函数实现以下功能:
 * 1. 创建新的Function对象
 * 2. 设置函数返回类型
 * 3. 设置函数名称
 * 4. 将函数添加到模块中
 * 5. 访问函数体block节点
 */
std::any SysYIRGenerator::visitFuncDef(SysYParser::FuncDefContext *ctx)
{
    assert(module && "Error: module is not initialized.");

    //收集函数信息（名称、参数类型）
    const auto funcName = ctx->IDENT()->getText();
    //函数签名
    Function      *func = module->getFunction(funcName);
    vector<Type *> paramTypes;

    if (!func)
    {
        if (ctx->funcFParams())
        {
            paramTypes = any_cast<vector<Type *>>(visitFuncFParams(ctx->funcFParams()));
        }
        const auto retType = any_cast<Type *>(visitFuncType(ctx->funcType()));
        const auto FunctionType = Type::getFunctionType(retType, paramTypes);
        func = module->createFunction(funcName, FunctionType);
    }
    // mTables.insert(funcName, func);
    if (not ctx->block())
        return func;
    SymbolTable::LocalScope scope(mTables);
    // entry块在函数createFunction时已经创建了
    auto exitBlock = func->addBasicBlock("exit");
    auto entryBlock = func->getEntryBlock();
    builder.setPosition(entryBlock, entryBlock->begin());
    //创建返回值的内存
    Value *retValuePtr = nullptr;
    auto   retType = func->getReturnType();

    if (!retType->isVoid())
    {
        std::vector<Value *> dims; // 确保为空向量
        retValuePtr = builder.createAllocaInst(retType, dims, "retValuePtr");

        // 添加类型验证
        if (!retValuePtr || !retValuePtr->getType()->isPointer())
        {
            std::cerr << "ERROR: Failed to create return value storage" << std::endl;
            return nullptr;
        }
    }
    func->setRetValPtr(retValuePtr);

    //把函数的参数插入到局部符号表中
    if (ctx->funcFParams())
    {
        auto params = ctx->funcFParams()->funcFParam();
        // auto paramTypes = func->getParamTypes();
        for (size_t i = 0; i < paramTypes.size(); ++i)
        {
            auto paramType = paramTypes[i];
            auto paramName = params[i]->IDENT()->getText();
            // 创建 Argument 类型的 Value，提供所有必需的参数
            auto paramValue = new Argument(paramType, func->getEntryBlock(), i, paramName);
            //在栈上分配空间存参数
            std::vector<Value *> dims;
            if (retType->isPointer())
            {
                // dims.push_back(ConstantInteger::get(retType->getArraySize()));
            }
            auto paramAlloca = builder.createAllocaInst(paramType, dims, paramName + ".addr");
            // 存储参数到分配的空间
            builder.createStoreInst(paramValue, paramAlloca);
            // 将参数值插入符号表
            mTables.insert(paramName, paramValue);
        }
    }
    //创建next block
    auto nextBlock = func->addBasicBlock("next");
    builder.createUncondBrInst(nextBlock, {});
    builder.setPosition(nextBlock, nextBlock->begin());
    //访问函数体
    visitBlock(ctx->block());
    //创建exit块
    builder.setPosition(exitBlock, exitBlock->begin());

    // 在 exit 块中处理返回
    if (not retType->isVoid())
    {
        printf("270!!!\n");
        if (!retValuePtr || !retValuePtr->getType()->isPointer())
        {
            std::cerr << "ERROR: Invalid return value pointer!" << std::endl;
            return nullptr;
        }
        auto retVal = builder.createLoadInst(retValuePtr);
        printf("272");
        builder.createReturnInst(retVal);
        printf("ok");
    }
    else
    {
        builder.createReturnInst(nullptr);
    }

    // printf("\nAll Basic Blocks in function %s:\n", funcName.c_str());
    // for (const auto &block : func->getBasicBlocks())
    // {
    //     printf("Block: %s\n", block->getName().c_str());
    //     printf("  Instructions:\n");
    //     for (const auto &inst : block->getInstructions())
    //     {
    //         switch (inst->getKind())
    //         {
    //         case Instruction::kAdd:
    //             printf("    add\n");
    //             break;
    //         case Instruction::kSub:
    //             printf("    sub\n");
    //             break;
    //         case Instruction::kMul:
    //             printf("    mul\n");
    //             break;
    //         case Instruction::kDiv:
    //             printf("    div\n");
    //             break;
    //         case Instruction::kRem:
    //             printf("    rem\n");
    //             break;
    //         case Instruction::kFAdd:
    //             printf("    fadd\n");
    //             break;
    //         case Instruction::kFSub:
    //             printf("    fsub\n");
    //             break;
    //         case Instruction::kFMul:
    //             printf("    fmul\n");
    //             break;
    //         case Instruction::kFDiv:
    //             printf("    fdiv\n");
    //             break;
    //         case Instruction::kFRem:
    //             printf("    frem\n");
    //             break;
    //         case Instruction::kAlloca:
    //             printf("    alloca\n");
    //             break;
    //         case Instruction::kLoad:
    //             printf("    load\n");
    //             break;
    //         case Instruction::kStore:
    //             printf("    store\n");
    //             break;
    //         case Instruction::kBr:
    //             printf("    br\n");
    //             break;
    //         case Instruction::kCondBr:
    //             printf("    condbr\n");
    //             break;
    //         case Instruction::kReturn:
    //             printf("    ret\n");
    //             break;
    //         default:
    //             printf("    unknown\n");
    //             break;
    //         }
    //     }
    //     printf("\n");
    // }
    return func;
}

/**
 * @brief 访问函数返回值类型节点,生成对应的 LLVM IR 类型
 * @param ctx 函数返回值类型的语法树节点
 * @return 返回对应的 LLVM IR 类型:
 *         - void 类型
 *         - int 类型
 *         - float 类型
 * @throw 当返回值类型无效时会触发断言
 */
std::any SysYIRGenerator::visitFuncType(SysYParser::FuncTypeContext *ctx)
{
    if (ctx->VOID())
    {
        return Type::getVoidType();
    }
    else if (ctx->INT())
    {
        return Type::getIntType();
    }
    else if (ctx->FLOAT())
    {
        return Type::getFloatType();
    }
    std::cerr << "invalid function type: " << ctx->getText() << std::endl;
    assert(false && "invalid return type");
    return Type::getVoidType(); // 返回一个有效的类型而不是 nullptr
}

std::any SysYIRGenerator::visitFuncFParams(SysYParser::FuncFParamsContext *ctx)
{
    vector<Type *> paramTypes;
    auto           params = ctx->funcFParam();
    //遍历参数
    for (auto param : params)
    {
        bool isArray = not param->LBRACK().empty();
        //获取参数类型，和名称
        auto base_type = any_cast<Type *>(visit(param->bType()));
        auto paramName = param->IDENT()->getText();

        if (!isArray)
        {
            paramTypes.push_back(base_type);
            continue;
        }
        //处理数组参数:TODO
        // Type* arrayType = Type::getArrayType(base_type);
        // paramTypes.push_back(arrayType);
    }
    return paramTypes;
}

std::any SysYIRGenerator::visitFuncRParams(SysYParser::FuncRParamsContext *ctx)
{
    return visitChildren(ctx);
}

/**
 * @brief 访问并处理SysY语言中的代码块（Block）。
 *
 * 该函数遍历并处理给定的SysYParser::BlockContext中的所有blockItem。
 * 对于每个blockItem，调用visit函数进行访问和处理。
 *
 * @param ctx 指向SysYParser::BlockContext的指针，表示要处理的代码块上下文。
 * @return 返回std::any类型的空指针，表示该函数不返回具体值。
 * @author ljc
 */

std::any SysYIRGenerator::visitBlock(SysYParser::BlockContext *ctx)
{
    SymbolTable::LocalScope scope(mTables);
    for (auto blockItem : ctx->blockItem())
    {
        visitBlockItem(blockItem);
    }
    return builder.getBasicBlock();
}

std::any SysYIRGenerator::visitBlockItem(SysYParser::BlockItemContext *ctx)
{

    return visitStmt(ctx->stmt());
}
/**
 * @brief 访问并处理SysY语言中的语句节点。
 *
 * 该函数用于处理SysY语言中的各种语句节点，包括返回语句。根据语句类型，执行相应的访问操作。
 *
 * @param ctx 指向SysYParser生成的语句上下文对象的指针。
 * @return 返回一个std::any类型的值，用于存储访问结果。
 * @author ljc
 */

<<<<<<< HEAD

std::any SysYIRGenerator::visitReturnStmt(SysYParser::ReturnStmtContext *ctx)

=======
std::any SysYIRGenerator::visitReturnStmt(SysYParser::ReturnStmtContext *ctx)
>>>>>>> 3d96ff4034a98c756cc71073fa2fe1ff6022894d
{
    // 获取当前基本块和父函数
    auto *currBlock = builder.getBasicBlock();
    auto *func = currBlock->getParent();
    if (!func)
    {
        cerr << "Error: Return statement outside a function." << endl;
        exit(EXIT_FAILURE);
    }

    // 检查返回值与函数类型是否匹配
    bool hasExp = ctx->exp() ? any_cast<Value *>(ctx->exp()->accept(this)) : nullptr;
    if (func->getReturnType()->isVoid())
    {
        if (hasExp)
        {
            cerr << "Error: Void function cannot return a value." << endl;
            exit(EXIT_FAILURE);
        }
        // 跳转到 exit 块
        builder.createUncondBrInst(func->getExitBlock(), {});
        return nullptr;
    }
    else
    {
        if (!hasExp)
        {
            cerr << "Error: Non-void function must return a value." << endl;
            exit(EXIT_FAILURE);
        }
    }
    printf("1\n");
    // 处理返回值表达式
    std::any result = visitExp(ctx->exp());
    Value   *exp = std::any_cast<Value *>(result);
    printf("1\n");
    auto *retType = func->getReturnType();
    // 类型转换处理
    printf("1\n");
    if (exp->getType()->isFloat() && retType->isInt())
    {
        if (auto *cst = dyncast<ConstantValue>(exp))
        {
            exp = ConstantValue::get(static_cast<int>(cst->getFloat()));
        }
        else
        {
            exp = builder.createFtoIInst(exp);
        }
    }
    else if (exp->getType()->isInt() && retType->isFloat())
    {
        if (auto *cst = dyncast<ConstantValue>(exp))
        {
            exp = ConstantValue::get(static_cast<float>(cst->getInt()));
        }
        else
        {
            exp = builder.createItoFInst(exp);
        }
    }
    printf("beforestore\n");
    // 将结果存储到返回值指针
    builder.createStoreInst(exp, func->getRetValPtr());
    printf("afterstore\n");
    // 跳转到 exit 块
    builder.createUncondBrInst(func->getExitBlock(), {});
    printf("ok\n");
    return nullptr;
}

/**
 * @brief 访问 Exp 节点并生成相应的中间表示（IR）。
 *
 * 该函数用于处理 SysY 语法树中的 Exp 节点，通过调用 visit 函数来访问 Exp 节点中的 addExp 子节点，
 * 并返回 addExp 子节点的访问结果。这里的 Exp 节点表示一个表达式，而 addExp 节点表示一个加法表达式。
 *
 * @param ctx 指向 SysYParser 中的 ExpContext 对象的指针，表示当前正在访问的 Exp 节点。
 * @return std::any 返回 addExp 子节点的访问结果，类型为 std::any，可以包含任意类型的数据。
 * @author ljc
 */

std::any SysYIRGenerator::visitExp(SysYParser::ExpContext *ctx)
{
    return visitAddExp(ctx->addExp()); // 直接返回 addExp 的结果
}

/**
 * @brief 访问并处理加法表达式（AddExp）的语法节点。
 *
 * 该函数用于处理SysY语言中的加法表达式。由于加法表达式在语法上可以简化为乘法表达式
 * 的组合，因此该函数直接调用visit函数来处理乘法表达式（MulExp）。
 *
 * @param ctx 指向SysYParser生成的AddExpContext对象的指针，表示加法表达式的语法节点。
 * @return 返回一个std::any类型的值，表示处理后的结果。
 * @author ljc
 */

std::any SysYIRGenerator::visitAddExp(SysYParser::AddExpContext *ctx)
{
    return visitMulExp(ctx->mulExp()); // 直接返回 mulExp 的结果
}

/**
 * @brief 访问并处理乘法表达式（MulExp）。
 *
 * 该函数用于处理SysY语言中的乘法表达式。它通过调用visit函数来访问并处理
 * 乘法表达式中的单目表达式（unaryExp）。最终返回处理后的结果。
 *
 * @param ctx 指向SysYParser生成的MulExpContext的指针，表示当前的乘法表达式上下文。
 * @return 返回一个std::any类型的值，表示处理后的结果。
 * @author ljc
 */

std::any SysYIRGenerator::visitMulExp(SysYParser::MulExpContext *ctx)
{
    return visitUnaryExp(ctx->unaryExp()); // 直接返回 unaryExp 的结果
}

/**
 * @brief 访问一元表达式节点
 * @param ctx 一元表达式的语法树节点
 * @return 返回访问结果
 */

std::any SysYIRGenerator::visitUnaryExp(SysYParser::UnaryExpContext *ctx)
{
    return visitPrimaryExp(ctx->primaryExp()); // 直接返回 primaryExp 的结果
}

/**
 * @brief 访问条件表达式节点
 * @param ctx 条件表达式的语法树节点
 * @return 返回访问结果
 */

std::any SysYIRGenerator::visitCond(SysYParser::CondContext *ctx)
{
    return visitChildren(ctx);
}

std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx)
{
    return visitChildren(ctx);
}

std::any SysYIRGenerator::visitPrimaryExp(SysYParser::PrimaryExpContext *ctx)
{
    std::any result = nullptr;
    if (ctx->number())
    {
        // 处理数值常量
        std::string numStr = ctx->number()->getText();
        if (numStr.find('.') != std::string::npos || numStr.find('e') != std::string::npos || numStr.find('E') != std::string::npos)
        {
            float val = std::stof(numStr);
            result = static_cast<Value *>(ConstantValue::get(val));
            return result;
        }
        else
        {
            int val = std::stoi(numStr);
            result = static_cast<Value *>(ConstantValue::get(val));
            return result;
        }
    }
    else if (ctx->lParen())
    {
        // 处理括号表达式 (exp)
        return visitExp(ctx->lParen()->exp()); // 递归处理内部表达式
    }
    else if (ctx->lVal())
    {
        // 处理变量访问
        std::string varName = ctx->lVal()->getText();
        Value      *var = mTables.lookup(varName);
        if (!var)
        {
            //throw SemanticError("Undefined variable: " + varName);
        }
        return var;
    }

    // 若所有分支未覆盖，抛出错误
    //throw SemanticError("Invalid primary expression syntax");
}

std::any SysYIRGenerator::visitNumber(SysYParser::NumberContext *ctx)
{
    return visitChildren(ctx);
}

std::any SysYIRGenerator::visitString(SysYParser::StringContext *ctx)
{
    return visitChildren(ctx);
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
/*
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
} // namespace sysy