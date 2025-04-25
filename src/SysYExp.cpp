#include "SysYIRGenerator.h"
using namespace std;

namespace sysy
{

/*

exp: addExp;
cond: lOrExp;
lVal: IDENT ('[' exp ']')*;
lParen:'(' exp ')';
primaryExp: lParen | lVal | number;
number: ILITERAL | FLITERAL;
unaryExp:
    primaryExp
    | call
    | unaryOp unaryExp;
unaryOp: '+' | '-' | '!';

mulExp: unaryExp | mulExp ('*' | '/' | '%') unaryExp;
addExp: mulExp | addExp ('+' | '-') mulExp;
relExp: addExp | relExp ('<' | '>' | '<=' | '>=') addExp;
eqExp: relExp | eqExp ('==' | '!=') relExp;
lAndExp: eqExp | lAndExp '&&' eqExp;
lOrExp: lAndExp | lOrExp '||' lAndExp;
constExp: addExp;
string: STRING;

*/

// exp: addExp;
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
    if (ctx->addExp())
    {
        auto result = visitAddExp(ctx->addExp());

        // 不能粗暴地全部load，因为可能是左值，可能是右值：by zly
        /*
         if (result.has_value() && result.type() == typeid(Value *))
        {
            Value *val = std::any_cast<Value *>(result);

            // 如果值是指针类型且不是函数指针，生成加载指令
            if (val->getType()->isPointer())
            {
                return builder.createLoadInst(val);
            }
        }
        */
        return result;
    }

    // 其他处理情况
    cerr << "visitExp error: no addExp!" << endl;
    exit(-1);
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
 * @brief 访问条件表达式节点，生成相应的中间表示（IR）。
 * cond: lOrExp;
 * @author zly
 */
std::any SysYIRGenerator::visitCond(SysYParser::CondContext *ctx)
{
    auto result = visitLOrExp(ctx->lOrExp());

    if (!result.has_value())
    {
        throw std::runtime_error("visitLOrExp returned empty result");
    }

    try
    {
        Value *val = std::any_cast<Value *>(result);

        if (val->getType()->isPointer())
        {
            val = builder.createLoadInst(val);
        }

        return val;
    }
    catch (const std::bad_any_cast &e)
    {
        throw std::runtime_error("Failed to cast result to BinaryInst*: " + std::string(e.what()));
    }
}

/**
 * @brief 访问逻辑或表达式。
 *
 * lOrExp: lAndExp | lOrExp '||' lAndExp
 *
 * 控制流管理如下：
 * Visit a logical OR expression.
 *
 * This function handles the logical OR operation in SysY. The logical OR expression
 * has the form: lOrExp: lAndExp | lOrExp '||' lAndExp
 *
 * The control flow is managed as follows:
 * - If the left operand is true, jump to the true target
 * - If the left operand is false, evaluate the right operand
 * - The right operand's result determines the final outcome
 *
 * @param ctx The context of the logical OR expression
 * @return The result of the logical OR operation
 * @author zly
 **/
std::any SysYIRGenerator::visitLOrExp(SysYParser::LOrExpContext *ctx)
{
    if (!ctx->OR())
    {
        auto result = visitLAndExp(ctx->lAndExp());

        if (!result.has_value() || result.type() != typeid(Value *))
        {
            throw std::runtime_error("eqExp 生成失败");
        }

        Value *val = std::any_cast<Value *>(result);

        if (val->getType()->isPointer())
        {
            LoadInst *loadInst = builder.createLoadInst(val);
            return static_cast<Value *>(loadInst); // 显式类型转换
        }

        return val;
    }
    //为右侧exp创建基本块
    auto Func = builder.getBasicBlock()->getParent();
    auto rhsBB = Func->addBasicBlock("lor.rhs");
    rhsBB->getPredecessors().push_back(builder.getBasicBlock());
    builder.getBasicBlock()->getSuccessors().push_back(rhsBB);
    //处理左侧lOrExp
    builder.pushTF(builder.getTrueTarget(), rhsBB);
    // get lhs value
    auto lhs = any_cast<Value *>(ctx->lOrExp()->accept(this));

    if (lhs->getType()->isInt())
    {
        int zero = 0;
        lhs = builder.createICmpNEInst(lhs, ConstantValue::get(zero));
    }
    if (lhs->getType()->isFloat())
    {
        float zero = 0.0;
        lhs = builder.createFCmpNEInst(lhs, ConstantValue::get(zero));
    }

    // create condbr instr
    builder.createCondBrInst(lhs, builder.getTrueTarget(), builder.getFalseTarget(), {}, {});
    builder.popTF();
    // Func->resetVariableID();
    //  generate code for rhs block
    builder.setPosition(rhsBB, rhsBB->begin());
    return (ctx->lAndExp()->accept(this));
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
/*
std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx){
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
*/
// author:zly
std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx)
{
    std::string varName = ctx->IDENT()->getText();
    Value      *var = mTables.lookup(varName);
    if (!var)
    {
        throw std::runtime_error("Undefined variable: " + varName);
    }

    // 判断是否是左值（出现在 AssignStmt 的 lVal 部分）
    bool isLeftValue = false;
    if (ctx->parent)
    {
        if (auto assignStmt = dynamic_cast<SysYParser::AssignStmtContext *>(ctx->parent))
        {
            // 关键判断：当前 LVal 是否就是 assignStmt->lVal()
            if (assignStmt->lVal() == ctx)
            {
                isLeftValue = true;
            }
        }
    }

    if (isLeftValue)
    {
        return var; // 返回左值
    }
    else
    {
        return builder.createLoadInst(var); // 返回右值
    }
}

/**
 * @brief 访问并处理PrimaryExp节点，生成相应的中间表示（IR）。
 *
 * primaryExp: number | '(' exp ')' | lVal;
 *
 * @param ctx 指向SysYParser生成的PrimaryExpContext的指针，表示当前处理的PrimaryExp节点。
 * @return 返回一个std::any类型的值，表示PrimaryExp的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitPrimaryExp(SysYParser::PrimaryExpContext *ctx)
{
    std::any result = nullptr;
    if (ctx->number())
    {
        return visitNumber(ctx->number());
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

/**
 * @brief 访问数字节点，生成相应的中间表示（IR）。
 *
 * number: ILITERAL | FLITERAL;
 *
 * @param ctx 指向SysYParser生成的NumberContext的指针，表示当前处理的Number节点。
 * @return 返回一个std::any类型的值，表示Number的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitNumber(SysYParser::NumberContext *ctx)
{
    /*
    std::string numStr = ctx->getText();
    if (numStr.find('.') != std::string::npos || numStr.find('e') != std::string::npos || numStr.find('E') != std::string::npos)
    {
        float val = std::stof(numStr);
        return static_cast<Value *>(ConstantValue::get(val));
    }
    else
    {
        int val = std::stoi(numStr);
        return static_cast<Value *>(ConstantValue::get(val));
    }
    */

    Value *res = nullptr;
    if (ctx->ILITERAL())
    {
        const auto text = ctx->ILITERAL()->getText();
        int        base = 10;
        if (text.find("0x") == 0 || text.find("0X") == 0)
        {
            base = 16;
        }
        else if (text.find("0b") == 0 || text.find("0B") == 0)
        {
            base = 2;
        }
        else if (text.find("0") == 0)
        {
            base = 8;
        }
        int val = std::stol(text, 0, base);
        res = ConstantValue::get(val);
    }
    else if (ctx->FLITERAL())
    {
        const auto text = ctx->FLITERAL()->getText();
        float      val = std::stof(text);
        res = ConstantValue::get(val);
    }
    return static_cast<Value *>(res);
}

/**
 * @brief 访问一元表达式节点
 *
 * unaryExp: call | primaryExp | '(' exp ')' | unaryOp unaryExp;
 *
 * @param ctx 一元表达式的语法树节点
 * @return 返回访问结果
 * @author zly
 */
std::any SysYIRGenerator::visitUnaryExp(SysYParser::UnaryExpContext *ctx)
{
    // 检查是否是函数调用表达式
    if (ctx->call())
    {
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
    if (ctx->primaryExp())
    {
        return visitPrimaryExp(ctx->primaryExp());
    }
    if (ctx->unaryOp())
    {
        std::string op = ctx->unaryOp()->getText();
        auto        operand_any = ctx->unaryExp()->accept(this);
        Value      *operand = std::any_cast<Value *>(operand_any);
        if (op == "+")
        {
            return operand;
        }
        else if (op == "-")
        {
            if (operand->getType()->isInt())
            {
                return builder.createNegInst(operand);
            }
            else if (operand->getType()->isFloat())
            {
                return builder.createFNegInst(operand);
            }
        }
        else if (op == "!")
        {
            //只要把true_target和false_target交换位置，就可以实现取反，因为没有bool类型
            cerr << "poccess not operator" << endl;
            auto true_target = builder.getTrueTarget();
            auto false_target = builder.getFalseTarget();
            builder.popTF();
            builder.pushTF(false_target, true_target);
            return operand;
        }
        else
        {
            assert(false && "Unknown unary operator");
        }
    }

    assert(false && "Unhandled unaryExp case");
    return nullptr;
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
 * @brief 访问关系表达式节点，生成相应的中间表示（IR）。
 *
 * relExp: addExp | relExp ('<' | '>' | '<=' | '>=') addExp;
 *
 * @param ctx 指向SysYParser生成的RelExpContext的指针，表示当前的关系表达式上下文。
 * @return 返回一个std::any类型的值，表示关系表达式的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitRelExp(SysYParser::RelExpContext *ctx)
{
    if (!ctx->relExp())
        return visitAddExp(ctx->addExp());

    enum
    {
        LT,
        GT,
        LE,
        GE
    } opType
        = ctx->LT() ? LT
        : ctx->GT() ? GT
        : ctx->LE() ? LE
                    : GE;

    Value *lhs = std::any_cast<Value *>(ctx->relExp()->accept(this));
    Value *rhs = std::any_cast<Value *>(ctx->addExp()->accept(this));

    if (!lhs || !rhs)
        throw SemanticError("RelExp operand is null");

    //指针，解引用
    if (lhs->getType()->isPointer())
    {
        lhs = builder.createLoadInst(lhs);
    }
    if (rhs->getType()->isPointer())
    {
        rhs = builder.createLoadInst(rhs);
    }
    // 类型对齐
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getIntType();

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);
    BinaryInst *result = nullptr;
    if (targetType->isInt())
    {
        switch (opType)
        {
        case LT:
            result = builder.createICmpLTInst(lhs, rhs);
            break;
        case GT:
            result = builder.createICmpGTInst(lhs, rhs);
            break;
        case LE:
            result = builder.createICmpLEInst(lhs, rhs);
            break;
        case GE:
            result = builder.createICmpGEInst(lhs, rhs);
            break;
        }
    }
    else
    {
        switch (opType)
        {
        case LT:
            result = builder.createFCmpLTInst(lhs, rhs);
            break;
        case GT:
            result = builder.createFCmpGTInst(lhs, rhs);
            break;
        case LE:
            result = builder.createFCmpLEInst(lhs, rhs);
            break;
        case GE:
            result = builder.createFCmpGEInst(lhs, rhs);
            break;
        }
    }

    Value *val = result;
    return val;
}

/**
 * @brief 访问等式表达式节点，生成相应的中间表示（IR）。
 *
 * eqExp: relExp | eqExp ('==' | '!=') relExp;
 *
 * @param ctx 指向SysYParser生成的EqExpContext的指针，表示当前的等式表达式上下文。
 * @return 返回一个std::any类型的值，表示等式表达式的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitEqExp(SysYParser::EqExpContext *ctx)
{
    if (!ctx->eqExp())
        return visitRelExp(ctx->relExp());

    enum
    {
        EQ,
        NE
    } opType
        = ctx->EQ() ? EQ : NE;

    Value *lhs = std::any_cast<Value *>(ctx->eqExp()->accept(this));
    Value *rhs = std::any_cast<Value *>(ctx->relExp()->accept(this));

    if (!lhs || !rhs)
        throw SemanticError("RelExp operand is null");
    //指针，解引用
    if (lhs->getType()->isPointer())
    {
        lhs = builder.createLoadInst(lhs);
    }
    if (rhs->getType()->isPointer())
    {
        rhs = builder.createLoadInst(rhs);
    }

    // 类型对齐
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getIntType();

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);

    BinaryInst *result = nullptr;
    if (targetType->isInt())
    {
        switch (opType)
        {
        case EQ:
            result = builder.createICmpEQInst(lhs, rhs);
            break;
        case NE:
            result = builder.createICmpNEInst(lhs, rhs);
            break;
        }
    }
    else
    {
        switch (opType)
        {
        case EQ:
            result = builder.createFCmpEQInst(lhs, rhs);
            break;
        case NE:
            result = builder.createFCmpNEInst(lhs, rhs);
            break;
        }
    }
    Value *val = result;
    return val;
}

/**
 * @brief 访问逻辑与表达式节点，生成相应的中间表示（IR）。
 *
 * lAndExp: eqExp | lAndExp '&&' eqExp;
 *
 * @param ctx 指向SysYParser生成的LAndExpContext的指针，表示当前的逻辑与表达式上下文。
 * @return 返回一个std::any类型的值，表示逻辑与表达式的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitLAndExp(SysYParser::LAndExpContext *ctx)
{
    if (!ctx->AND())
    {
        auto result = visitEqExp(ctx->eqExp());

        if (!result.has_value() || result.type() != typeid(Value *))
        {
            throw std::runtime_error("eqExp 生成失败");
        }

        Value *val = std::any_cast<Value *>(result);

        if (val->getType()->isPointer())
        {
            LoadInst *loadInst = builder.createLoadInst(val);
            return static_cast<Value *>(loadInst); // 显式类型转换
        }

        return val;
    }
    //为右侧exp创建基本块
    auto Func = builder.getBasicBlock()->getParent();
    auto rhsBB = Func->addBasicBlock("land.rhs");
    rhsBB->getPredecessors().push_back(builder.getBasicBlock());
    builder.getBasicBlock()->getSuccessors().push_back(rhsBB);
    //处理左侧lAndExp
    builder.pushTF(rhsBB, builder.getFalseTarget());
    // get lhs value
    auto lhs = any_cast<Value *>(ctx->lAndExp()->accept(this));
    if (lhs->getType()->isInt())
    {
        int zero = 0;
        lhs = builder.createICmpNEInst(lhs, ConstantValue::get(zero));
    }
    if (lhs->getType()->isFloat())
    {
        float zero = 0.0;
        lhs = builder.createFCmpNEInst(lhs, ConstantValue::get(zero));
    }

    // create condbr instr
    builder.createCondBrInst(lhs, builder.getTrueTarget(), builder.getFalseTarget(), {}, {});
    builder.popTF();
    // Func->resetVariableID();
    //  generate code for rhs block
    builder.setPosition(rhsBB, rhsBB->begin());
    return (ctx->eqExp()->accept(this));
}

/**
 * @brief 访问常量表达式节点，生成相应的中间表示（IR）。
 *
 * constExp: addExp;
 *
 * @param ctx 指向SysYParser生成的ConstExpContext的指针，表示当前的常量表达式上下文。
 * @return 返回一个std::any类型的值，表示常量表达式的结果。
 * @author zly
 */
std::any SysYIRGenerator::visitConstExp(SysYParser::ConstExpContext *ctx)
{
    return (ctx->addExp()->accept(this));
}

/*
//string: STRING;
std::any SysYIRGenerator::visitString(SysYParser::StringContext *ctx) {
    std::string rawText = ctx->STRING()->getText(); // 包含双引号和转义符
    std::string parsedStr = parseEscapedString(rawText); // 去掉引号并处理转义字符

    // 创建全局字符串常量（放在 .rodata 区）
    Value *strGlobal = module->createGlobalString(parsedStr); // 返回类型为 i8*

    return strGlobal;
}

std::string parseEscapedString(const std::string &raw) {
    std::string result;
    for (size_t i = 1; i + 1 < raw.size(); ++i) { // 去掉首尾引号
        if (raw[i] == '\\') {
            ++i;
            switch (raw[i]) {
                case 'n': result += '\n'; break;
                case 'r': result += '\r'; break;
                case 't': result += '\t'; break;
                case '\\': result += '\\'; break;
                case '\"': result += '\"'; break;
                default: result += raw[i]; break;
            }
        } else {
            result += raw[i];
        }
    }
    return result;
}
*/

std::any SysYIRGenerator::visitCond(SysYParser::CondContext *ctx)
{
    auto result = visitLOrExp(ctx->lOrExp());
    return result;
    // 方法1：直接尝试转换（推荐）
    try
    {
        // 尝试转换为Instruction*（BinaryInst的基类）
        if (auto *inst = std::any_cast<Instruction *>(&result))
        {
            return *inst;
        }
        // 尝试转换为ConstantValue*
        else if (auto *const_val = std::any_cast<ConstantValue *>(&result))
        {
            return *const_val;
        }
    }
    catch (...)
    {
    }
    throw SemanticError("Condition must evaluate to a value (got " + std::string(result.type().name()) + ")");
}

std::any SysYIRGenerator::visitLOrExp(SysYParser::LOrExpContext *ctx)
{
    if (!ctx->OR())
    {
        return visitLAndExp(ctx->lAndExp());
    }

    // 短路逻辑处理
    auto *func = builder.getBasicBlock()->getParent();
    auto *rhsBB = func->addBasicBlock("lor.rhs");

    // 获取左操作数（已经是int类型）
    Value *lhs = std::any_cast<Value *>(ctx->lOrExp()->accept(this));

    // 创建比较指令：lhs != 0
    Value *lhsBool = builder.createICmpNEInst(lhs, ConstantValue::get(0));

    builder.createCondBrInst(lhsBool, builder.getTrueTarget(), rhsBB, {}, {});

    // 处理右操作数
    builder.setPosition(rhsBB, rhsBB->begin());
    Value *rhs = std::any_cast<Value *>(ctx->lAndExp()->accept(this));

    // 直接返回右操作数（保持int类型）
    return rhs;
}

std::any SysYIRGenerator::visitLAndExp(SysYParser::LAndExpContext *ctx)
{
    if (!ctx->AND())
    {
        return visitEqExp(ctx->eqExp());
    }

    // 短路逻辑处理
    auto *func = builder.getBasicBlock()->getParent();
    auto *rhsBB = func->addBasicBlock("land.rhs");

    // 获取左操作数（已经是int类型）
    Value *lhs = std::any_cast<Value *>(ctx->lAndExp()->accept(this));

    // 创建比较指令：lhs != 0
    Value *lhsBool = builder.createICmpNEInst(lhs, ConstantValue::get(0));

    builder.createCondBrInst(lhsBool, rhsBB, builder.getFalseTarget(), {}, {});

    // 处理右操作数
    builder.setPosition(rhsBB, rhsBB->begin());
    Value *rhs = std::any_cast<Value *>(ctx->eqExp()->accept(this));

    // 直接返回右操作数（保持int类型）
    return rhs;
}

/*
Value *SysYIRGenerator::ensureValue(std::any &result)
{
    if (!result.has_value())
    {
        cerr << "Error: Expected a value but got nothing" << endl;
        exit(EXIT_FAILURE);
    }

    if (result.type() == typeid(Value *))
    {
        Value *val = std::any_cast<Value *>(result);
        // 如果是指针类型，需要加载
        if (val->getType()->isPointer())
        {
            return builder.createLoadInst(val);
        }
        return val;
    }
    else if (result.type() == typeid(int))
    {
        return ConstantValue::get(std::any_cast<int>(result) != 0);
    }
    else if (result.type() == typeid(float))
    {
        return ConstantValue::get(std::any_cast<float>(result) != 0.0f);
    }

    cerr << "Error: Expected a value but got " << result.type().name() << endl;
    exit(EXIT_FAILURE);
}
Value *SysYIRGenerator::getLoadedValue(std::any &result)
{
    if (!result.has_value())
    {
        cerr << "Error: Missing operand value" << endl;
        exit(EXIT_FAILURE);
    }

    Value *val = nullptr;

    // 处理Value*类型
    if (result.type() == typeid(Value *))
    {
        val = std::any_cast<Value *>(result);
    }
    // 处理常量
    else if (result.type() == typeid(int))
    {
        return ConstantValue::get(std::any_cast<int>(result));
    }
    else if (result.type() == typeid(float))
    {
        return ConstantValue::get(std::any_cast<float>(result));
    }
    else
    {
        cerr << "Error: Invalid operand type" << endl;
        exit(EXIT_FAILURE);
    }

    // 如果是指针类型，需要加载
    if (val->getType()->isPointer())
    {
        return builder.createLoadInst(val);
    }

    return val;
}
*/

std::any SysYIRGenerator::visitEqExp(SysYParser::EqExpContext *ctx)
{
    if (!ctx->eqExp())
    {
        return visitRelExp(ctx->relExp());
    }

    enum
    {
        EQ,
        NE
    } opType
        = ctx->EQ() ? EQ : NE;

    Value *lhs = std::any_cast<Value *>(ctx->eqExp()->accept(this));
    Value *rhs = std::any_cast<Value *>(ctx->relExp()->accept(this));

    // 类型对齐
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getIntType();

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);

    Value *cmpResult = nullptr;
    // 生成比较指令（返回int类型的0/1）
    if (targetType->isInt())
    {
        cmpResult = opType == EQ ? builder.createICmpEQInst(lhs, rhs) : builder.createICmpNEInst(lhs, rhs);
    }
    else
    {
        cmpResult = opType == EQ ? builder.createFCmpEQInst(lhs, rhs) : builder.createFCmpNEInst(lhs, rhs);
    }

    // 将i1转换为int32（SysY要求）
    return builder.createZExtInst(cmpResult, Type::getIntType());
}

std::any SysYIRGenerator::visitRelExp(SysYParser::RelExpContext *ctx)
{
    // 情况1: relExp → addExp (无比较运算符)
    if (!ctx->relExp())
    {
        return visitAddExp(ctx->addExp());
    }

    // 情况2: relExp → relExp ('<'|'>'|'<='|'>=') addExp
    enum
    {
        LT,
        GT,
        LE,
        GE
    } opType
        = ctx->LT() ? LT
        : ctx->GT() ? GT
        : ctx->LE() ? LE
                    : GE;

    // 获取操作数（假设accept()已正确处理指针加载）
    Value *lhs = std::any_cast<Value *>(ctx->relExp()->accept(this));
    Value *rhs = std::any_cast<Value *>(ctx->addExp()->accept(this));

    // 类型对齐（int或float）
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getIntType();

    // 类型转换
    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);

    // 生成比较指令（返回i1类型结果）
    if (targetType->isInt())
    {
        switch (opType)
        {
        case LT:
            return builder.createICmpLTInst(lhs, rhs);
        case GT:
            return builder.createICmpGTInst(lhs, rhs);
        case LE:
            return builder.createICmpLEInst(lhs, rhs);
        case GE:
            return builder.createICmpGEInst(lhs, rhs);
        }
    }
    else
    {
        switch (opType)
        {
        case LT:
            return builder.createFCmpLTInst(lhs, rhs);
        case GT:
            return builder.createFCmpGTInst(lhs, rhs);
        case LE:
            return builder.createFCmpLEInst(lhs, rhs);
        case GE:
            return builder.createFCmpGEInst(lhs, rhs);
        }
    }

    assert(false && "Unreachable code");
    return nullptr;
}

}
