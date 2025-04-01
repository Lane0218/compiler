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

//临时放这里
std::any SysYIRGenerator::visitDecl(SysYParser::DeclContext *ctx)
{
    return visitChildren(ctx);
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
        // auto paramTypes = func->getParamTypes();
        for (size_t i = 0; i < paramTypes.size(); ++i)
        {
            auto paramType = paramTypes[i];
            auto paramName = params[i]->IDENT()->getText();
            // 创建 Argument 类型的 Value，提供所有必需的参数
           
            //在栈上分配空间存参数
            std::vector<Value *> dims;
            if (paramType->isPointer())
            {
                dims.push_back(0);
                for (auto exp : params[i]->exp())
                    dims.push_back(dynamic_cast<ConstantValue *>(any_cast<Value *>(exp->accept(this))));
            }
            auto paramValue = entryBlock->createArgument(paramType,paramName);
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
        auto exitBlock = func->addBasicBlock("exit");
        builder.createUncondBrInst(exitBlock, {});
        builder.setPosition(exitBlock, exitBlock->begin());
        builder.createReturnInst(nullptr);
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
    //返回类型不为void且返回值表达式不为空

    // 处理返回值表达式
    Value  *exp = std::any_cast<Value *>(visitExp(ctx->exp()));
    auto *retType = func->getReturnType();
    // 类型转换处理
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

    auto exitBlock = func->addBasicBlock("exit");
    builder.createUncondBrInst(exitBlock, {});
    builder.setPosition(exitBlock, exitBlock->begin());
    builder.createReturnInst(exp);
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

} // namespace sysy