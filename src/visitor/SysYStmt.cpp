#include "visitor/SysYIRGenerator.h"
using namespace std;
namespace sysy
{
/**
 * @brief 访问并处理SysY语言中的语句节点。
 *
 * 该函数用于处理SysY语言中的各种语句节点，包括返回语句。根据语句类型，执行相应的访问操作。
 *
 * @param ctx 指向SysYParser生成的语句上下文对象的指针。
 * @return 返回一个std::any类型的值，用于存储访问结果。
 * @author zly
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
    exp = tryAutoCast(exp, retType);
    /*
    if (exp->getType() != retType)
    {
        // 浮点到整型转换
        if (exp->getType()->isFloat() && retType->isI32())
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
        else if (exp->getType()->isI32() && retType->isFloat())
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
    */

    // 创建退出块并返回
    auto exitBlock = func->addBasicBlock("exit");
    builder.createUncondBrInst(exitBlock, {});
    builder.setPosition(exitBlock, exitBlock->begin());
    return builder.createReturnInst(exp);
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
/*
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

*/
// author:zly
// std::any SysYIRGenerator::visitAssignStmt(SysYParser::AssignStmtContext *ctx)
// {
//     // === 获取左值 ===
//     auto lvalResult = ctx->lVal()->accept(this);
//     auto var = std::any_cast<Value *>(lvalResult);

//     if (!var || !var->getType()->isPointer())
//         throw std::runtime_error("Invalid lvalue in assignment (must be pointer)");

//     auto ptrType = var->getType()->as<PointerType>();
//     if (!ptrType)
//         throw std::runtime_error("Lvalue is not a valid pointer type");

//     auto expectedType = ptrType->getBaseType();

//     // === 获取右值 ===
//     auto   expResult = ctx->exp()->accept(this);
//     Value *rhsValue = nullptr;

//     if (expResult.type() == typeid(Value *))
//     {
//         rhsValue = std::any_cast<Value *>(expResult);
//     }
//     else if (expResult.type() == typeid(int))
//     {
//         rhsValue = ConstantValue::get(std::any_cast<int>(expResult));
//     }
//     else if (expResult.type() == typeid(float))
//     {
//         rhsValue = ConstantValue::get(std::any_cast<float>(expResult));
//     }
//     else
//     {
//         throw std::runtime_error("Invalid right value in assignment");
//     }

//     // === 类型检查与隐式转换 ===
//     rhsValue = tryAutoCast(rhsValue, expectedType);

//     // === 生成store指令 ===
//     builder.createStoreInst(rhsValue, var);
//     return nullptr;
// }

std::any SysYIRGenerator::visitAssignStmt(SysYParser::AssignStmtContext *ctx)
{
    // 1. 处理左值
    auto lvalResult = ctx->lVal()->accept(this);

    if (!lvalResult.has_value())
    {
        throw std::runtime_error("LHS expression returned empty value");
    }

    Value *lval = nullptr;
    try
    {
        lval = std::any_cast<Value *>(lvalResult);
    }
    catch (const std::bad_any_cast &e)
    {
        throw std::runtime_error("LHS must be a variable");
    }

    if (!lval || !lval->getType()->isPointer())
    {
        throw std::runtime_error("LHS must be a variable");
    }

    // 2. 获取左值的基类型
    auto ptrType = lval->getType()->as<PointerType>();
    if (!ptrType)
    {
        throw std::runtime_error("LHS is not a valid pointer type");
    }
    Type *targetType = ptrType->getBaseType();

    // 3. 处理右值表达式
    Value *rval = nullptr;
    auto   expResult = ctx->exp()->accept(this);

    // 3.1 尝试直接转换
    if (auto val = std::any_cast<Value *>(&expResult))
    {
        rval = *val;
    }
    // 3.2 处理字面量
    else if (expResult.type() == typeid(int))
    {
        rval = ConstantValue::get(std::any_cast<int>(expResult));
    }
    else if (expResult.type() == typeid(float))
    {
        rval = ConstantValue::get(std::any_cast<float>(expResult));
    }
    // 3.3 处理UnaryInst等指令类型
    else
    {
        try
        {
            rval = std::any_cast<UnaryInst *>(expResult);
        }
        catch (...)
        {
            throw std::runtime_error("Unsupported RHS expression type");
        }
    }

    if (!rval)
    {
        throw std::runtime_error("Invalid RHS expression");
    }

    // 3.4 自动解引用指针
    if (rval->getType()->isPointer() && !rval->getType()->isFunction())
    {
        rval = builder.createLoadInst(rval);
    }

    // 4. 类型检查和转换
    if (rval->getType() != targetType)
    {
        if (targetType->isI32() && rval->getType()->isFloat())
        {
            rval = builder.createFtoIInst(rval);
        }
        else if (targetType->isFloat() && rval->getType()->isI32())
        {
            rval = builder.createItoFInst(rval);
        }
        else
        {
            throw std::runtime_error("Type mismatch in assignment");
        }
    }

    // 5. 生成存储指令
    builder.createStoreInst(rval, lval);
    return nullptr;
}

/**
 * @brief 访问 Break 语句，并生成相应的中间表示（IR）。
 *
 * 该函数用于处理 SysY 语言中的 Break 语句，生成相应的中间表示（IR）。
 * Break 语句用于从循环中跳出，因此需要检查当前是否在循环中。
 * 如果不在循环中使用 Break 语句，则抛出语义错误。
 * 否则，生成跳转到循环退出块的指令，并创建一个不可达的基本块。
 *
 * @param ctx SysYParser::BreakStmtContext* 类型的指针，表示 Break 语句的上下文。
 * @return std::any 返回一个空的 std::any 对象，因为 Break 语句不产生具体的值。
 * @author ljc
 */
std::any SysYIRGenerator::visitBreakStmt(SysYParser::BreakStmtContext *ctx)
{
    // 获取当前函数和基本块
    auto *currentBB = builder.getBasicBlock();
    auto *func = currentBB->getParent();

    // 检查是否在循环中（通过 tfStack 检查）
    if (!func || builder.getFalseTarget() == nullptr)
    {
        throw SemanticError("Used a break statement outside a loop.");
    }

    // 获取当前循环的退出块（false 目标）
    BasicBlock *exitBlock = builder.getFalseTarget();

    // 创建无条件跳转到退出块的指令
    builder.createUncondBrInst(exitBlock, {});

    // 创建一个不可达的基本块（因为 break 是终止指令）
    auto *unreachableBlock = func->addBasicBlock("break.unreachable");
    builder.setPosition(unreachableBlock, unreachableBlock->begin());

    return nullptr;
}

/**
 * @brief 访问 Continue 语句，并生成相应的中间表示（IR）代码。
 *
 * 该函数用于处理 Continue 语句，在中间表示（IR）中生成相应的控制流指令。
 * Continue 语句用于在循环中跳过当前迭代，直接进入下一次迭代。
 * @param ctx SysYParser::ContinueStmtContext* 类型的上下文对象，表示 Continue 语句的解析上下文。
 * @return std::any 返回一个空的 std::any 对象，因为 Continue 语句不产生具体的值。
 * @throws SemanticError 如果 Continue 语句不在循环中使用，则抛出语义错误。
 * @author ljc
 */
std::any SysYIRGenerator::visitContinueStmt(SysYParser::ContinueStmtContext *ctx)
{
    // 获取当前函数和基本块
    auto *currentBB = builder.getBasicBlock(); // 获取当前基本块
    auto *func = currentBB->getParent(); // 获取当前基本块所属的函数

    // 检查是否在循环中（通过 tfStack 检查）
    if (!func || builder.getTrueTarget() == nullptr)
    {
        throw SemanticError("Used a continue statement outside a loop."); // 如果不在循环中，抛出语义错误
    }

    // 获取当前循环的继续目标块（true 目标）
    BasicBlock *continueBlock = builder.getTrueTarget(); // 获取循环的继续目标块

    // 创建无条件跳转到继续块的指令
    builder.createUncondBrInst(continueBlock, {}); // 创建无条件跳转到继续块的指令

    // 创建一个不可达的基本块（因为 continue 是终止指令）
    auto *unreachableBlock = func->addBasicBlock("continue.unreachable"); // 添加一个不可达的基本块
    builder.setPosition(unreachableBlock, unreachableBlock->begin()); // 设置构建器的位置到不可达基本块的开始

    return nullptr; // 返回空的 std::any 对象
}

/**
 * @brief 访问if语句，生成相应的中间表示（IR）代码。
 *
 * 该函数处理SysY语言中的if语句，将条件表达式转换为中间表示，
 * 并根据条件表达式的结果选择执行不同的语句块。
 * @param ctx if语句的语法上下文。
 * @return std::any 返回值为空，因为该函数主要用于生成中间表示代码。
 * @author zyj
 */
std::any SysYIRGenerator::visitIfStmt(SysYParser::IfStmtContext *ctx)
{

    // 1. 获取当前函数（与while完全一致）
    auto *func = builder.getBasicBlock()->getParent();
    if (!func)
    {
        throw SemanticError("If statement outside a function");
    }

    // 2. 生成唯一ID（与while相同的计数器方式）
    static int ifCounter = 0;
    int        currentIfID = ifCounter++;

    // 3. 创建所有基本块（完全仿照while的结构）
    auto       *condBlock = func->addBasicBlock("if.cond." + std::to_string(currentIfID));
    auto       *thenBlock = func->addBasicBlock("if.then." + std::to_string(currentIfID));
    auto       *mergeBlock = func->addBasicBlock("if.merge." + std::to_string(currentIfID));
    BasicBlock *elseBlock = ctx->stmt().size() > 1 ? func->addBasicBlock("if.else." + std::to_string(currentIfID)) : nullptr;

    // 4. 跳转到条件判断块（与while相同的跳转逻辑）
    builder.createUncondBrInst(condBlock, {});

    // 5. 处理条件判断块（与while相同的结构）
    builder.setPosition(condBlock, condBlock->begin());
    Value *condValue = nullptr;
    try
    {

        builder.pushTF(thenBlock, elseBlock ? elseBlock : mergeBlock);
        condValue = std::any_cast<Value *>(visitCond(ctx->cond()));
        builder.popTF();

        if (condValue->getType()->isPointer())
        {
            condValue = builder.createLoadInst(condValue);
        }
    }
    catch (...)
    {
        throw SemanticError("Invalid condition in if statement");
    }

    // 6. 根据是否有else分支处理跳转（保持与while相似的控制流）
    if (ctx->stmt().size() == 1)
    {
        // 只有then块的情况
        builder.createCondBrInst(condValue, thenBlock, mergeBlock, {}, {});
    }
    else
    {
        // if-else情况
        builder.createCondBrInst(condValue, thenBlock, elseBlock, {}, {});
    }

    // 7. 处理then块（与while的body块处理方式一致）
    builder.setPosition(thenBlock, thenBlock->begin());
    ctx->stmt(0)->accept(this);
    if (!thenBlock->getInstructions().empty() && !thenBlock->getInstructions().back()->isTerminator())
    {
        builder.createUncondBrInst(mergeBlock, {});
    }

    // 8. 处理else块（如果有）
    if (elseBlock)
    {
        builder.setPosition(elseBlock, elseBlock->begin());
        ctx->stmt(1)->accept(this);
        if (!elseBlock->getInstructions().empty() && !elseBlock->getInstructions().back()->isTerminator())
        {
            builder.createUncondBrInst(mergeBlock, {});
        }
    }

    // 9. 设置合并块位置（与while的exit块对应）
    builder.setPosition(mergeBlock, mergeBlock->begin());
    return nullptr;
}

/**
 * @brief 访问并生成While语句的中间表示（IR）
 *
 * 该函数用于处理SysY语言中的While语句，并生成相应的中间表示（IR）。
 * 它首先检查当前基本块是否属于某个函数，如果不是，则报错并退出。
 * 然后，它生成唯一ID用于嵌套循环，并创建条件判断块、循环体块和退出块。
 * 接着，它处理条件判断块，获取条件值，并根据条件值跳转到相应的块。
 * 然后，它处理循环体，并检查循环体是否以终止指令结束。
 * 如果循环体没有终止指令，则跳回条件判断块。
 * 最后，它设置退出块并返回空指针。
 *
 * @param ctx 指向SysYParser生成的WhileStmtContext的指针
 * @return std::any 返回空指针
 * @author ljc
 */
std::any SysYIRGenerator::visitWhileStmt(SysYParser::WhileStmtContext *ctx)
{
    // 获取当前基本块所属的函数
    auto *func = builder.getBasicBlock()->getParent();
    if (!func)
    {
        // 如果当前基本块不属于任何函数，报错并退出
        cerr << "Error: While statement outside a function." << endl;
        exit(EXIT_FAILURE);
    }

    // 生成唯一ID用于嵌套循环
    static int whileCounter = 0;
    int        currentWhileID = whileCounter++;

    // 创建基本块
    auto *condBlock = func->addBasicBlock("while.cond." + std::to_string(currentWhileID));
    auto *bodyBlock = func->addBasicBlock("while.body." + std::to_string(currentWhileID));
    auto *exitBlock = func->addBasicBlock("while.exit." + std::to_string(currentWhileID));

    // 跳转到条件判断块（添加空参数列表）
    builder.createUncondBrInst(condBlock, {});

    // 处理条件判断块
    builder.setPosition(condBlock, condBlock->begin());
    builder.pushTF(condBlock, exitBlock); // 设置break/continue目标

    // 获取条件值（已经是i1类型）
    Value *condValue = std::any_cast<Value *>(visitCond(ctx->cond()));

    // 直接使用比较结果跳转
    builder.createCondBrInst(condValue, bodyBlock, exitBlock, {}, {});

    // 处理循环体
    builder.setPosition(bodyBlock, bodyBlock->begin());
    ctx->stmt()->accept(this);

    // 检查循环体是否以终止指令结束
    bool isTerminated = !bodyBlock->getInstructions().empty() && bodyBlock->getInstructions().back()->isTerminator();

    // 如果循环体没有终止指令，跳回条件判断块（添加空参数列表）
    if (!isTerminated)
    {
        builder.createUncondBrInst(condBlock, {});
    }

    // 设置退出块
    builder.popTF();
    builder.setPosition(exitBlock, exitBlock->begin());
    return nullptr;
}

}