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
    Function *func = module->getFunction(funcName);
    vector<Type *> paramTypes;

    if (!func)
    {
        if (ctx->funcFParams())
        {
            paramTypes = any_cast<vector<Type *>>(visitFuncFParams(ctx->funcFParams()));
        }
        //std::cerr << "Function param count: " << paramTypes.size() << std::endl;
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
            //bool isArray = !params[i]->LBRACK().empty();
            //std::cerr << "Inserting param: " << paramName << ", type: " << paramType << std::endl;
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
            Type* ptrType = Type::getPointerType(paramType);
            auto paramAlloca = builder.createAllocaInst(ptrType, {}, paramName + ".addr");
            // 存储参数到分配的空间
            builder.createStoreInst(paramValue, paramAlloca);
            // 将参数值插入符号表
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
    std::cerr << "FuncFParams size: " << params.size() << std::endl;
    //遍历参数
    for (auto param : params)
    {
         std::cerr << "Processing param: " << param->IDENT()->getText() << std::endl;
        bool isArray = not param->LBRACK().empty();
        //获取参数类型，和名称
        auto baseType = any_cast<Type *>(visitBType(param->bType()));
        auto paramName = param->IDENT()->getText();
        if (baseType == nullptr) {
            std::cerr << "Error: base type is null for param " << param->IDENT()->getText() << std::endl;
        }
        if (!isArray)
        {
            paramTypes.push_back(baseType);
            
        }
        //处理数组参数:TODO
        else {
            // 每多一个 [], 就是一个指针级别
            Type *ptrType = Type::getPointerType(baseType);
            for (size_t i = 1; i < param->LBRACK().size(); ++i) {
                ptrType = Type::getPointerType(ptrType);
            }
            paramTypes.push_back(ptrType);
        }
        // Type* arrayType = Type::getArrayType(base_type);
        // paramTypes.push_back(arrayType);
    }
    return paramTypes;
}

std::any SysYIRGenerator::visitBType(SysYParser::BTypeContext *ctx)
{
    if(ctx->INT())
    {
        return Type::getIntType();
    }
    else if(ctx->FLOAT())
    {
        return Type::getFloatType();
    }
    else
    {
        cerr << "Error: Invalid base type: " << ctx->getText() << endl;
        exit(EXIT_FAILURE);
    }
}

std::any SysYIRGenerator::visitFuncRParams(SysYParser::FuncRParamsContext *ctx)
{
    vector<Value*> paramValues;
    if (!ctx)
        return paramValues;
    auto params = ctx->funcRParam();

    // 遍历参数
    for (auto param : params)
    {
        auto exp = param->exp();
        auto result = exp->accept(this);

        // 如果参数是局部变量
        if (result.has_value() && result.type() == typeid(Value*))
        {
            Value *paramValue = std::any_cast<Value*>(result);

            // 如果它是局部变量（在符号表中查找）
            if (paramValue->getType()->isPointer()) { // 检查是否是栈上分配的局部变量
                // 对局部变量进行加载操作
                paramValue = builder.createLoadInst(paramValue);
            }
            paramValues.push_back(paramValue);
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
**/
std::any SysYIRGenerator::visitCall(SysYParser::CallContext *ctx)
{
    const auto funcName = ctx->IDENT()->getText();
    auto func = module->getFunction(funcName);
    if(!func)
    {
        cerr << "Error: Function " << funcName << " is called before    defined." << endl;
        exit(EXIT_FAILURE);
    }

    auto paramTypes = func->getParamTypes();
    auto funcRParams = ctx->funcRParams();
    std::vector<Value*> paramValues = std::any_cast<std::vector<Value*>>(visitFuncRParams(funcRParams));

    if(paramValues.size() != paramTypes.size())
    {
        cerr << "Error: Parameter number mismatch in function call." << endl;
        exit(EXIT_FAILURE);
    }
    
    for (size_t i = 0; i < paramValues.size(); i++) {
        auto arg = paramValues[i];
        auto it = paramTypes.begin();  // 获取开始迭代器
        std::advance(it, i);           // 将迭代器向前推进 i 位
        auto expectedType = *it;       // 访问 i 位元素

        // 使用 tryAutoCast 封装逻辑
        auto castedArg = tryAutoCast(arg, expectedType);
        if (!castedArg) {
            cerr << "Error: Cannot cast argument " << i << " to expected type in function call." << endl;
            exit(EXIT_FAILURE);
        }
        paramValues[i] = castedArg;
    }

    auto *callInst = builder.createCallInst(func, paramValues);
    assert(callInst && "Failed to generate call instruction");
    return static_cast<Value*>(callInst);

}

Value * SysYIRGenerator::tryAutoCast(Value *from, Type *to) {
    if (from->getType() == to)
        return from;
    if (from->getType()->isFloat() && to->isInt()){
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
/**
 * @brief 访问并处理SysY语言中的语句节点。
 *
 * 该函数用于处理SysY语言中的各种语句节点，包括返回语句。根据语句类型，执行相应的访问操作。
 *
 * @param ctx 指向SysYParser生成的语句上下文对象的指针。
 * @return 返回一个std::any类型的值，用于存储访问结果。
 * @author ljc
 */
std::any SysYIRGenerator::visitReturnStmt(SysYParser::ReturnStmtContext *ctx)
{
    // 获取当前基本块和父函数
    auto *currBlock = builder.getBasicBlock();
    auto *func = currBlock->getParent();
    if (!func)
    {
        cerr << "Error: Return statement outside a function." << endl;
        exit(EXIT_FAILURE);
    }

    // 检查返回值表达式是否存在
    bool   hasExp = ctx->exp() != nullptr;
    Value *exp = nullptr;

    if (hasExp)
    {
        // 获取返回值表达式
        auto expResult = ctx->exp()->accept(this);
        
        if (expResult.has_value())
        {
            try
            {
                exp = std::any_cast<Value *>(expResult);
                // 确保返回值不是指针
                if (exp->getType()->isPointer())
                {
                    exp = builder.createLoadInst(exp);
                }
            }
            catch (const std::bad_any_cast &)
            {
                // 处理字面量情况
                if (expResult.type() == typeid(int))
                {
                    exp = ConstantValue::get(std::any_cast<int>(expResult));
                }
                else if (expResult.type() == typeid(float))
                {
                    exp = ConstantValue::get(std::any_cast<float>(expResult));
                }
            }
        }
    }

    // 处理void函数情况
    if (func->getReturnType()->isVoid())
    {
        if (hasExp)
        {
            cerr << "Error: Void function cannot return a value." << endl;
            exit(EXIT_FAILURE);
        }
        // 跳转到 exit 块
        auto exitBlock = func->addBasicBlock("exit");
        builder.createUncondBrInst(exitBlock, {});
        builder.setPosition(exitBlock, exitBlock->begin());
        builder.createReturnInst(nullptr);
        return nullptr;
    }
    // 处理非void函数但没有返回值的情况
    else if (!hasExp)
    {
        cerr << "Error: Non-void function must return a value." << endl;
        exit(EXIT_FAILURE);
    }

    // 类型转换处理
    auto *retType = func->getReturnType();
    if (exp->getType() != retType)
    {
        // 浮点到整型转换
        if (exp->getType()->isFloat() && retType->isInt())
        {
            if (auto *cst = dynamic_cast<ConstantValue *>(exp))
            {
                exp = ConstantValue::get(static_cast<int>(cst->getFloat()));
            }
            else
            {
                exp = builder.createFtoIInst(exp);
            }
        }
        // 整型到浮点转换
        else if (exp->getType()->isInt() && retType->isFloat())
        {
            if (auto *cst = dynamic_cast<ConstantValue *>(exp))
            {
                exp = ConstantValue::get(static_cast<float>(cst->getInt()));
            }
            else
            {
                exp = builder.createItoFInst(exp);
            }
        }
        // 其他类型不匹配情况
        else
        {
            cerr << "Error: Return type mismatch. Expected " << retType->kind << ", got " << exp->getType()->kind << endl;
            exit(EXIT_FAILURE);
        }
    }

    // 创建退出块并返回
    auto exitBlock = func->addBasicBlock("exit");
    builder.createUncondBrInst(exitBlock, {});
    builder.setPosition(exitBlock, exitBlock->begin());
    return builder.createReturnInst(exp);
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
    // 检查是否是加法表达式
    if (ctx->addExp()) {
        auto result = visitAddExp(ctx->addExp());

        // 如果结果是 Value* 类型，检查是否需要加载
        if (result.has_value() && result.type() == typeid(Value *))
        {
            Value *val = std::any_cast<Value *>(result);

            // 如果值是指针类型且不是函数指针，生成加载指令
            if (val->getType()->isPointer() && !val->getType()->isPointer())
            {
                return builder.createLoadInst(val);
            }
        }

        return result;
    }

    // 其他处理情况
    return {};
}

/**
 * @brief 访问并处理AddExpContext节点，生成相应的中间表示（IR）。
 *
 * 该函数用于处理加法表达式（AddExp），包括处理单个mulExp的情况（没有加减运算符），
 * 以及处理包含加减运算符的表达式。根据运算符类型（ADD或SUB），递归处理左操作数
 * 和右操作数，并进行类型检查和处理。最终生成相应的加法或减法运算指令。
 *
 * @param ctx AddExpContext节点指针，表示要处理的加法表达式。
 * @return std::any 包含生成的中间表示（IR）的Value*对象。
 * @author ljc
 */
std::any SysYIRGenerator::visitAddExp(SysYParser::AddExpContext *ctx)
{
    // 处理单个mulExp的情况（没有加减运算符）
    if (ctx->addExp() == nullptr)
    {
        return visitMulExp(ctx->mulExp());
    }

    // 确定运算符类型（ADD或SUB）
    bool isAddition = ctx->ADD() != nullptr;

    // 处理左操作数（递归处理addExp）
    Value *leftVal = nullptr;
    auto   left = ctx->addExp()->accept(this);
    if (left.type() == typeid(Value *))
    {
        leftVal = std::any_cast<Value *>(left);
        // 自动解引用指针（排除函数类型）
        if (leftVal->getType()->isPointer() && !leftVal->getType()->isFunction())
        {
            leftVal = builder.createLoadInst(leftVal);
        }
    }
    else if (left.type() == typeid(int))
    {
        leftVal = ConstantValue::get(std::any_cast<int>(left));
    }
    else if (left.type() == typeid(float))
    {
        leftVal = ConstantValue::get(std::any_cast<float>(left));
    }

    // 处理右操作数（mulExp）
    Value *rightVal = nullptr;
    auto   right = ctx->mulExp()->accept(this);
    if (right.type() == typeid(Value *))
    {
        rightVal = std::any_cast<Value *>(right);
        // 自动解引用指针（排除函数类型）
        if (rightVal->getType()->isPointer() && !rightVal->getType()->isFunction())
        {
            rightVal = builder.createLoadInst(rightVal);
        }
    }
    else if (right.type() == typeid(int))
    {
        rightVal = ConstantValue::get(std::any_cast<int>(right));
    }
    else if (right.type() == typeid(float))
    {
        rightVal = ConstantValue::get(std::any_cast<float>(right));
    }

    // 类型检查和处理
    if (!leftVal || !rightVal)
    {
        throw std::runtime_error("Invalid operands for arithmetic operation");
    }

    // 处理类型转换
    if (leftVal->getType() != rightVal->getType())
    {
        if (leftVal->getType()->isFloat() && rightVal->getType()->isInt())
        {
            rightVal = builder.createItoFInst(rightVal);
        }
        else if (leftVal->getType()->isInt() && rightVal->getType()->isFloat())
        {
            leftVal = builder.createItoFInst(leftVal);
        }
        else
        {
            throw std::runtime_error("Type mismatch in arithmetic operation");
        }
    }

    // 生成运算指令并确保返回Value*类型
    Value *result = nullptr;
    if (leftVal->getType()->isInt())
    {
        result = isAddition ? builder.createAddInst(leftVal, rightVal) : builder.createSubInst(leftVal, rightVal);
    }
    else if (leftVal->getType()->isFloat())
    {
        result = isAddition ? builder.createFAddInst(leftVal, rightVal) : builder.createFSubInst(leftVal, rightVal);
    }
    else
    {
        throw std::runtime_error("Unsupported type for arithmetic operation");
    }

    return static_cast<Value *>(result); // 显式转换为Value*再封装为any
}

/**
 * @brief 访问并处理乘法表达式 (MulExp)。
 *
 * 该函数用于处理SysY语言中的乘法表达式，包括单个unaryExp的情况以及乘法链（a * b * c...）。
 * 它首先递归处理左操作数（mulExp），然后处理右操作数（unaryExp），并进行类型检查和转换。
 * 最后，根据操作数的类型生成相应的乘法指令。
 *
 * @param ctx 指向SysYParser生成的MulExpContext的指针，表示当前的乘法表达式上下文。
 * @return 返回一个std::any类型的值，表示乘法表达式的结果。
 * @author ljc
 */
std::any SysYIRGenerator::visitMulExp(SysYParser::MulExpContext *ctx)
{
    // 处理单个unaryExp的情况（没有运算符）
    if (ctx->mulExp() == nullptr)
    {
        return visitUnaryExp(ctx->unaryExp());
    }

    // 确定运算符类型（MUL/DIV/MOD）
    enum
    {
        MUL,
        DIV,
        MOD
    } opType
        = ctx->MUL() ? MUL
        : ctx->DIV() ? DIV
                     : MOD;

    // 处理左操作数（递归处理mulExp）
    Value *leftVal = nullptr;
    auto   left = ctx->mulExp()->accept(this);
    if (left.type() == typeid(Value *))
    {
        leftVal = std::any_cast<Value *>(left);
        // 自动解引用指针（排除函数类型）
        if (leftVal->getType()->isPointer() && !leftVal->getType()->isFunction())
        {
            leftVal = builder.createLoadInst(leftVal);
        }
    }
    else if (left.type() == typeid(int))
    {
        leftVal = ConstantValue::get(std::any_cast<int>(left));
    }
    else if (left.type() == typeid(float))
    {
        leftVal = ConstantValue::get(std::any_cast<float>(left));
    }

    // 处理右操作数（unaryExp）
    Value *rightVal = nullptr;
    auto   right = ctx->unaryExp()->accept(this);
    if (right.type() == typeid(Value *))
    {
        rightVal = std::any_cast<Value *>(right);
        // 自动解引用指针（排除函数类型）
        if (rightVal->getType()->isPointer() && !rightVal->getType()->isFunction())
        {
            rightVal = builder.createLoadInst(rightVal);
        }
    }
    else if (right.type() == typeid(int))
    {
        rightVal = ConstantValue::get(std::any_cast<int>(right));
    }
    else if (right.type() == typeid(float))
    {
        rightVal = ConstantValue::get(std::any_cast<float>(right));
    }

    // 类型检查和处理
    if (!leftVal || !rightVal)
    {
        throw std::runtime_error("Invalid operands for arithmetic operation");
    }

    // 处理类型转换
    if (leftVal->getType() != rightVal->getType())
    {
        if (leftVal->getType()->isFloat() && rightVal->getType()->isInt())
        {
            rightVal = builder.createItoFInst(rightVal);
        }
        else if (leftVal->getType()->isInt() && rightVal->getType()->isFloat())
        {
            leftVal = builder.createItoFInst(leftVal);
        }
        else
        {
            throw std::runtime_error("Type mismatch in arithmetic operation");
        }
    }

    // 生成运算指令
    Value *result = nullptr;
    if (leftVal->getType()->isInt())
    {
        switch (opType)
        {
        case MUL:
            result = builder.createMulInst(leftVal, rightVal);
            break;
        case DIV:
            result = builder.createDivInst(leftVal, rightVal);
            break;
        case MOD:
            result = builder.createRemInst(leftVal, rightVal);
            break;
        }
    }
    else if (leftVal->getType()->isFloat())
    {
        switch (opType)
        {
        case MUL:
            result = builder.createFMulInst(leftVal, rightVal);
            break;
        case DIV:
            result = builder.createFDivInst(leftVal, rightVal);
            break;
        case MOD:
            throw std::runtime_error("Modulo operation not supported for float");
        }
    }
    else
    {
        throw std::runtime_error("Unsupported type for arithmetic operation");
    }

    return static_cast<Value *>(result);
}

/**
 * @brief 访问一元表达式节点
 * @param ctx 一元表达式的语法树节点
 * @return 返回访问结果
 */

std::any SysYIRGenerator::visitUnaryExp(SysYParser::UnaryExpContext *ctx)
{
    // 检查是否是函数调用表达式
    if (ctx->call()) {
        auto result = visitCall(ctx->call());

        // 处理调用返回值，如果需要加载，类似于之前的检查
        if (result.has_value() && result.type() == typeid(Value *))
        {
            Value *val = std::any_cast<Value *>(result);

            if (val->getType()->isPointer())
            {
                return builder.createLoadInst(val);
            }
        }

        return result;
    }
    // 返回 primaryExp 的结果
    if(ctx->primaryExp()){
        return visitPrimaryExp(ctx->primaryExp()); 
    }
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

/**
 * @brief 访问并处理LVal节点，生成相应的中间表示（IR）。
 *
 * 该函数用于处理SysY语言中的LVal（左值）节点，根据其是否为赋值语句的左值来决定生成不同的中间表示。
 *
 * @param ctx 指向SysYParser生成的LValContext的指针，表示当前处理的LVal节点。
 * @return 返回一个std::any类型的值，根据LVal是否为赋值语句的左值，返回变量指针或加载指令的结果。
 * @author ljc
 */
std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx)
{
    // 1. 获取变量名
    std::string varName = ctx->IDENT()->getText();

    // 2. 在符号表中查找变量
    Value *var = mTables.lookup(varName);
    if (!var)
    {
        throw std::runtime_error("Undefined variable: " + varName);
    }

    // 3. 判断是否是赋值语句的左值
    bool isLeftValue = false;
    if (ctx->parent)
    {
        // 检查父节点是否是赋值语句
        if (auto assignStmt = dynamic_cast<SysYParser::AssignStmtContext *>(ctx->parent))
        {
            if (assignStmt->lVal() == ctx)
            {
                isLeftValue = true;
            }
        }
    }

    // 4. 如果是赋值语句的左值，直接返回指针
    if (isLeftValue)
    {
        return var;
    }

    // 5. 否则生成加载指令并返回值
    return builder.createLoadInst(var);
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
             throw SemanticError("Undefined variable: " + varName);
        }
        return var;
    }

    return nullptr;
}

std::any SysYIRGenerator::visitNumber(SysYParser::NumberContext *ctx)
{
    return visitChildren(ctx);
}

std::any SysYIRGenerator::visitString(SysYParser::StringContext *ctx)
{
    return visitChildren(ctx);
}

/**
 * @brief 访问赋值语句，生成相应的中间表示（IR）代码。
 *
 * 该函数处理SysY语言中的赋值语句，将左值（变量）和右值（表达式）转换为中间表示，
 * 并进行类型检查和必要的类型转换。最后生成存储指令以完成赋值操作。
 *
 * @param ctx 赋值语句的语法上下文。
 * @return std::any 返回值为空，因为该函数主要用于生成中间表示代码。
 * @throws std::runtime_error 如果左值不是指针类型或类型不匹配时抛出异常。
 * @author ljc
 */
std::any SysYIRGenerator::visitAssignStmt(SysYParser::AssignStmtContext *ctx)
{
    // 获取左值（变量）
    auto   lval = ctx->lVal()->accept(this);
    Value *var = nullptr;
    if (lval.type() == typeid(Value *))
    {
        var = std::any_cast<Value *>(lval);
    }
    else
    {
        throw std::runtime_error("Invalid lvalue in assignment");
    }

    // 验证左值必须是指针类型
    if (!var->getType()->isPointer())
    {
        throw std::runtime_error("Lvalue must be a pointer type");
    }

    // 获取指针的基础类型
    Type *varElementType = nullptr;
    if (auto ptrType = var->getType()->as<PointerType>())
    {
        varElementType = ptrType->getBaseType();
    }
    else
    {
        throw std::runtime_error("Invalid pointer type in assignment");
    }

    // 获取右值（表达式）
    auto   exp = ctx->exp()->accept(this);
    Value *value = nullptr;
    if (exp.type() == typeid(Value *))
    {
        value = std::any_cast<Value *>(exp);

        // 自动解引用指针（如果是变量访问结果）
        if (value->getType()->isPointer() && !value->getType()->isFunction())
        {
            if (auto valPtrType = value->getType()->as<PointerType>())
            {
                // 只有指针类型匹配时才解引用
                if (valPtrType->getBaseType() == varElementType)
                {
                    value = builder.createLoadInst(value);
                }
            }
        }
    }
    else if (exp.type() == typeid(int))
    {
        value = ConstantValue::get(std::any_cast<int>(exp));
    }
    else if (exp.type() == typeid(float))
    {
        value = ConstantValue::get(std::any_cast<float>(exp));
    }

    if (!value)
    {
        throw std::runtime_error("Invalid right value in assignment");
    }

    // 类型检查与转换
    Type *valueType = value->getType();
    if (varElementType != valueType)
    {
        // 允许int和float之间的隐式转换
        if (varElementType->isInt() && valueType->isFloat())
        {
            value = builder.createFtoIInst(value);
        }
        else if (varElementType->isFloat() && valueType->isInt())
        {
            value = builder.createItoFInst(value);
        }
        else
        {
            std::ostringstream oss;
            oss << "Type mismatch in assignment. Expected: ";
            varElementType->print(oss);
            oss << ", Got: ";
            valueType->print(oss);
            throw std::runtime_error(oss.str());
        }
    }

    // 生成存储指令
    builder.createStoreInst(value, var);
    return nullptr;
}

} // namespace sysy