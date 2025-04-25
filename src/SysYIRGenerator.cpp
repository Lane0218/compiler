#include "SysYIRGenerator.h"
using namespace std;
#include <cxxabi.h>
namespace sysy
{
/**
 * @brief 访问模块节点，创建IR模块
 * @param ctx 模块的语法上下文
 * @return 返回创建的IR模块
 * @author zly
 */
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
 * @author zly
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
            auto result = visitDecl(decl);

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
            visitFuncDef(funcDef); // 函数定义的返回值通常可忽略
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
 * @author zly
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
        // std::cerr << "Function param count: " << paramTypes.size() << std::endl;
        const auto retType = any_cast<Type *>(visitFuncType(ctx->funcType()));
        const auto FunctionType = Type::getFunctionType(retType, paramTypes);
        func = module->createFunction(funcName, FunctionType);
    }

    if (not ctx->block())
        return func;
    SymbolTable::LocalScope scope(mTables);
    // entry块在函数createFunction时已经创建了
    auto entryBlock = func->getEntryBlock();
    builder.setPosition(entryBlock, entryBlock->begin());

    //把函数的参数插入到局部符号表中
    if (ctx->funcFParams())
    {
        auto params = ctx->funcFParams()->funcFParam();
        assert(params.size() == paramTypes.size() && "Parameter count mismatch");

        for (size_t i = 0; i < paramTypes.size(); ++i)
        {
            auto paramType = paramTypes[i];
            auto paramName = params[i]->IDENT()->getText();
            auto paramValue = entryBlock->createArgument(paramType, paramName);
            //在栈上分配空间存参数
            /*
             std::vector<Value *> dims;
            if (isArray)
            {
                dims.push_back(0);
                if (!params[i]->exp().empty()) {
                    for (auto exp : params[i]->exp()) {
                        auto dimVal = any_cast<Value *>(exp->accept(this));
                        auto cval = dynamic_cast<ConstantValue *>(dimVal);
                        assert(cval && "Expected constant for array size");
                        dims.push_back(cval);
                    }
                }
                //for (auto exp : params[i]->exp())
                //    dims.push_back(dynamic_cast<ConstantValue *>(any_cast<Value *>(exp->accept(this))));
            }
            */
            bool  isArray = !params[i]->LBRACK().empty(); // 注意从语法节点判断
            Type *realType = paramType;
            if (!isArray)
            {
                realType = Type::getPointerType(paramType); // 普通变量需要指针包装
            }
            auto paramAlloca = builder.createAllocaInst(realType, {}, paramName + ".addr");
            builder.createStoreInst(paramValue, paramAlloca);
            mTables.insert(paramName, paramAlloca);
        }
    }
    //创建next block
    auto nextBlock = func->addBasicBlock("next");
    builder.createUncondBrInst(nextBlock, {});
    builder.setPosition(nextBlock, nextBlock->begin());
    //访问函数体
    visitBlock(ctx->block());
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
 * @author zly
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

/**
 * @brief 访问函数参数列表节点，生成对应的 LLVM IR 类型
 * @param ctx 函数参数列表的语法树节点
 * @return 返回对应的 LLVM IR 类型:
 *         - 参数类型列表
 * @author zly
 */
std::any SysYIRGenerator::visitFuncFParams(SysYParser::FuncFParamsContext *ctx)
{
    vector<Type *> paramTypes;
    auto           params = ctx->funcFParam();
    std::cerr << "FuncFParams size: " << params.size() << std::endl;
    //遍历参数
    for (auto param : params)
    {
        std::cerr << "Processing param: " << param->IDENT()->getText() << std::endl;
        bool isArray = not param->LBRACK().empty();
        //获取参数类型，和名称
        auto baseType = any_cast<Type *>(visitBType(param->bType()));
        auto paramName = param->IDENT()->getText();
        if (baseType == nullptr)
        {
            std::cerr << "Error: base type is null for param " << param->IDENT()->getText() << std::endl;
        }
        if (!isArray)
        {
            paramTypes.push_back(baseType);
        }
        //处理数组参数:TODO
        else
        {
            // 每多一个 [], 就是一个指针级别
            Type *ptrType = Type::getPointerType(baseType);
            for (size_t i = 1; i < param->LBRACK().size(); ++i)
            {
                ptrType = Type::getPointerType(ptrType);
            }
            paramTypes.push_back(ptrType);
        }
        // Type* arrayType = Type::getArrayType(base_type);
        // paramTypes.push_back(arrayType);
    }
    return paramTypes;
}

/**
 * @brief 访问基本类型节点，生成对应的 LLVM IR 类型
 * @param ctx 基本类型的语法树节点
 * @return 返回对应的 LLVM IR 类型:
 *         - int 类型
 *         - float 类型
 * @author zly
 */
std::any SysYIRGenerator::visitBType(SysYParser::BTypeContext *ctx)
{
    if (ctx->INT())
    {
        return Type::getIntType();
    }
    else if (ctx->FLOAT())
    {
        return Type::getFloatType();
    }
    else
    {
        cerr << "Error: Invalid base type: " << ctx->getText() << endl;
        exit(EXIT_FAILURE);
    }
}

/**
 * @brief 访问函数调用参数列表节点，生成对应的 LLVM IR 类型
 * @param ctx 函数调用参数列表的语法树节点
 * @return 返回对应的 LLVM IR 类型:
 *         - 参数值列表
 * @author zly
 */
std::any SysYIRGenerator::visitFuncRParams(SysYParser::FuncRParamsContext *ctx)
{
    vector<Value *> paramValues;
    if (!ctx)
        return paramValues;
    auto params = ctx->funcRParam();

    // 遍历参数
    for (auto param : params)
    {
        auto exp = param->exp();
        auto result = exp->accept(this);

        // 如果参数是局部变量，考虑参数是数组地址的情况。

        if (result.has_value() && result.type() == typeid(Value *))
        {
            Value *paramValue = std::any_cast<Value *>(result);

            // 如果它是局部变量（在符号表中查找）
            if (paramValue->getType()->isPointer())
            { // 检查是否是栈上分配的局部变量
                // 对局部变量进行加载操作
                paramValue = builder.createLoadInst(paramValue);
            }
            paramValues.push_back(paramValue);
        }
        else
        {
            cerr << "Error: Invalid parameter type in function call." << endl;
            exit(EXIT_FAILURE);
        }
    }
    return paramValues;
}

/**
 * @brief 访问函数调用节点，生成相应的中间表示（IR）。
 *
 * 该函数用于处理SysY语言中的函数调用语句，通过调用visitChildren函数来访问函数调用节点中的所有子节点，
 * 并返回这些子节点的访问结果。
 *
 * @param ctx 指向SysYParser生成的CallContext的指针，表示当前正在访问的函数调用节点。
 * @return 返回visitChildren函数的返回值，类型为std::any，可以包含任意类型的数据。
 *
 *call: IDENT '(' funcRParams? ')';
 * @author zly
 */
std::any SysYIRGenerator::visitCall(SysYParser::CallContext *ctx)
{
    const auto funcName = ctx->IDENT()->getText();
    auto       func = module->getFunction(funcName);
    if (!func)
    {
        cerr << "Error: Function " << funcName << " is called before    defined." << endl;
        exit(EXIT_FAILURE);
    }

    auto                 paramTypes = func->getParamTypes();
    auto                 funcRParams = ctx->funcRParams();
    std::vector<Value *> paramValues = std::any_cast<std::vector<Value *>>(visitFuncRParams(funcRParams));

    if (paramValues.size() != paramTypes.size())
    {
        cerr << "Error: Parameter number mismatch in function call." << endl;
        exit(EXIT_FAILURE);
    }

    for (size_t i = 0; i < paramValues.size(); i++)
    {
        auto arg = paramValues[i];
        auto it = paramTypes.begin(); // 获取开始迭代器
        std::advance(it, i); // 将迭代器向前推进 i 位
        auto expectedType = *it; // 访问 i 位元素

        // 使用 tryAutoCast 封装逻辑
        auto castedArg = tryAutoCast(arg, expectedType);
        if (!castedArg)
        {
            cerr << "Error: Cannot cast argument " << i << " to expected type in function call." << endl;
            exit(EXIT_FAILURE);
        }
        paramValues[i] = castedArg;
    }

    auto *callInst = builder.createCallInst(func, paramValues);
    assert(callInst && "Failed to generate call instruction");
    return static_cast<Value *>(callInst);
}

/**
 * @brief 尝试自动转换值的类型
 * @param from 源值
 * @param to 目标类型
 * @return 转换后的值
 * @author zly
 */
Value *SysYIRGenerator::tryAutoCast(Value *from, Type *to)
{
    if (from->getType() == to)
        return from;
    if (from->getType()->isFloat() && to->isInt())
    {
        return builder.createFtoIInst(from);
    }
    if (from->getType()->isInt() && to->isFloat())
        return builder.createItoFInst(from);
    throw SemanticError("Type mismatch: cannot convert");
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
    // 创建新的作用域
    SymbolTable::LocalScope scope(mTables);

    // 遍历所有blockItem
    for (auto blockItem : ctx->blockItem())
    {
        visitBlockItem(blockItem);
    }
    return builder.getBasicBlock();
}

/**
 * @brief 访问并处理块级项目（BlockItem）。
 *
 * 该函数用于访问并处理SysY语言中的块级项目，块级项目可以是声明语句或普通语句。
 * 根据上下文中的具体内容，调用相应的访问函数进行处理。
 *
 * @param ctx 指向SysYParser生成的BlockItemContext的指针，包含块级项目的解析信息。
 * @return 返回处理结果，类型为std::any，根据具体的语句类型返回相应的结果。
 *
 * @details
 * - 如果块级项目是声明语句（decl），则调用visitDecl函数进行处理。
 * - 如果块级项目是普通语句（stmt），则调用visitStmt函数进行处理。
 * - 如果块级项目既不是声明语句也不是普通语句，则返回nullptr。
 * @author ljc
 */
std::any SysYIRGenerator::visitBlockItem(SysYParser::BlockItemContext *ctx)
{
    if (ctx->decl())
    {
        // 处理声明语句
        return visitDecl(ctx->decl());
    }
    else if (ctx->stmt())
    {
        // 处理普通语句
        return visitStmt(ctx->stmt());
    }
    return nullptr;
}

} // namespace sysy