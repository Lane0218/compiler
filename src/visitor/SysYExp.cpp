#include "SysYIRGenerator.h"
#include <charconv>
#include <iomanip>
#include <cmath>
#include "Debug.h"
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
        auto expResult = ctx->addExp()->accept(this);
        Value *exp = nullptr;

       if (expResult.type() == typeid(Value*)) {
            Value* exp = std::any_cast<Value*>(expResult);
            return exp;
        } else {
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Unexpected expResult type: " + std::string(expResult.type().name()));
            exit(-1);
        }
        
        return exp; // 正常情况 return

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

// 增加常量求值模式（处理全局变量初始化），此时不生产load-store指令，常量折叠
//发现bug，无法处理a+b+c这种表达式,给注释掉了
Value *SysYIRGenerator::derefIfPointer(Value *val)
{
    if (val->getType()->isPointer() && !val->getType()->isFunction())
    {
        LoadInst* load = builder.createLoadInst(val);
        return static_cast<Value*>(load);
    }
    return val;
}

Type *SysYIRGenerator::getCommonType(Type *a, Type *b) {
    if (a == b)
        return a;
    // 如果有一个是 i1 类型，另一个是数值类型，应该提升为数值类型
    if (a->isI1() && (b->isI32() || b->isFloat()))
        return b;
    if (b->isI1() && (a->isI32() || a->isFloat()))
        return a;
    // 其他情况按照原来的逻辑处理
    if (a->isFloat() || b->isFloat())
        return Type::getFloatType();  // 优先提升为 float
    return Type::getI32Type();     // 否则为 i32
}

std::any SysYIRGenerator::visitAddExp(SysYParser::AddExpContext *ctx)
{
    // 基础情况：AddExp → MulExp
    if (!ctx->addExp()) {
        return ctx->mulExp()->accept(this);
    }

    auto leftAny = ctx->addExp()->accept(this);
    auto rightAny = ctx->mulExp()->accept(this);

    bool isAdd = ctx->ADD() != nullptr;
    std::string opStr = isAdd ? "+" : "-";  // 操作符字符串

    Value* lval = std::any_cast<Value*>(leftAny);
    Value* rval = std::any_cast<Value*>(rightAny);

    // 调试输出：显示操作符和操作数类型

    if(lval->isConstant() && rval->isConstant()) {
        auto* lconst = dynamic_cast<ConstantValue*>(lval);
        auto* rconst = dynamic_cast<ConstantValue*>(rval);

        if (lconst && rconst) {
            // 调试输出：进入常量折叠

            if (lconst->getType()->isI32() && rconst->getType()->isI32()) {
                int l = lconst->getInt();
                int r = rconst->getInt();
                int result = isAdd ? (l + r) : (l - r);
                
                // 调试输出：整型操作详情
                
                ConstantValue* res = ConstantValue::get(result);
                // 设置常量值的名称
                res->setName("const_" + std::to_string(result));
                return static_cast<Value*>(res);
            } 
            else if ((lconst->getType()->isI32() || lconst->getType()->isFloat()) &&
                    (rconst->getType()->isI32() || rconst->getType()->isFloat())) 
            {
                float l = lconst->getType()->isI32() ? 
                          static_cast<float>(lconst->getInt()) : lconst->getFloat();
                float r = rconst->getType()->isI32() ? 
                          static_cast<float>(rconst->getInt()) : rconst->getFloat();
                float result = isAdd ? (l + r) : (l - r);
                
                // 调试输出：浮点操作详情
                
                ConstantValue* res = ConstantValue::get(result);
                // 设置常量值的名称
                res->setName("const_" + std::to_string(result));
                return static_cast<Value*>(res);
            }
        }
    }
    else{
        if(mTables.isGlobalScope())
            throw SemanticError("Operands must be constant in global scope for AddExp");
    }
    


    // IR生成：转换 any → Value*
    Value* left = nullptr;
    Value* right = nullptr;

    if (leftAny.type() == typeid(Value*))
        left = std::any_cast<Value*>(leftAny);
    else if (leftAny.type() == typeid(int)) {
        int val = std::any_cast<int>(leftAny);
        left = ConstantValue::get(val);
        left->setName("const_" + std::to_string(val));
    }
    else if (leftAny.type() == typeid(float)) {
        float val = std::any_cast<float>(leftAny);
        left = ConstantValue::get(val);
        left->setName("const_" + std::to_string(val));
    }
    else
        throw SemanticError("Invalid left operand in AddExp");

    if (rightAny.type() == typeid(Value*))
        right = std::any_cast<Value*>(rightAny);
    else if (rightAny.type() == typeid(int)) {
        int val = std::any_cast<int>(rightAny);
        right = ConstantValue::get(val);
        right->setName("const_" + std::to_string(val));
    }
    else if (rightAny.type() == typeid(float)) {
        float val = std::any_cast<float>(rightAny);
        right = ConstantValue::get(val);
        right->setName("const_" + std::to_string(val));
    }
    else
        throw SemanticError("Invalid right operand in AddExp");

    // 解引用指针
    left = derefIfPointer(left);
    right = derefIfPointer(right);

    // 类型对齐 & 运算
    Type* commonType = getCommonType(left->getType(), right->getType());
    left = tryAutoCast(left, commonType);
    right = tryAutoCast(right, commonType);

    Value* result = nullptr;
    if (commonType->isI32())
        result = isAdd ? builder.createAddInst(left, right)
                       : builder.createSubInst(left, right);
    else if (commonType->isFloat())
        result = isAdd ? builder.createFAddInst(left, right)
                       : builder.createFSubInst(left, right);
    else
        throw SemanticError("Unsupported type in AddExp");

    return result;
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
// author:zly
std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx)
{
    std::string varName = ctx->IDENT()->getText();
    Value      *var = mTables.lookup(varName);
    if (!var)
    {
        throw std::runtime_error("Undefined variable: " + varName);
    }
    if(varName=="f"){
        cout<<1;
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

    // 处理数组访问:TODO
    if (mTables.isArray(varName)) {

        ArrayType* arrType =mTables.getArrayType(varName) ;
        if (!arrType) {
            throw SemanticError("Expected array type");
        }

        const auto& dims = arrType->getDimensions();
        std::vector<Value*> indices;
        int dimIdx = 0;
        
        // 处理每一维的 exp，生成索引
        for (auto expCtx : ctx->exp()) {
            Value* index = std::any_cast<Value*>(expCtx->accept(this));
            index= derefIfPointer(index);
            index = tryAutoCast(index, Type::getI32Type());
            
            if (dimIdx > dims.size()) {
                throw SemanticError("Too many indices for array " + varName);
            }

            int currentDimSize = dims[dimIdx];
            // 如果是常量，直接进行编译时边界检查
            if (auto constIndex = dynamic_cast<ConstantValue*>(index)) {
                int indexValue = constIndex->getInt();
                
                // 检查负数
                if (indexValue < 0) {
                    throw SemanticError("Array index cannot be negative: " + 
                                    std::to_string(indexValue) + " for array " + varName + 
                                    "[" + std::to_string(dimIdx) + "]");
                }
                
                // 检查上界（如果维度大小已知）
                if (currentDimSize > 0 && indexValue >= currentDimSize) {
                    throw SemanticError("Array index out of bounds: " + 
                                    std::to_string(indexValue) + " >= " + 
                                    std::to_string(currentDimSize) + " for array " + varName + 
                                    "[" + std::to_string(dimIdx) + "]");
                }
                
            }
            else {
                // 非常量索引，只能在运行时检查
            }

            indices.push_back(index);
            dimIdx++;
        }
        
        // 计算结果类型
        Type* resultType;
        int numIndicesUsed = indices.size();
        
        if (numIndicesUsed == 0) {
            // 没有索引，表示数组名直接使用（如 func(arr)）
            // 返回指向首元素的指针：[n x T]* -> T* (一维) 或 [m x [n x T]]* -> [n x T]* (多维)
            if (dims.size() == 1) {
                // 一维数组退化为元素指针
                resultType = Type::getPointerType(arrType->getBaseElementType());
            } else {
                // 多维数组退化为指向子数组的指针
                std::vector<size_t> subDims(dims.begin() + 1, dims.end());
                Type* subArrayType = Type::getArrayType(arrType->getBaseElementType(), subDims);
                resultType = Type::getPointerType(subArrayType);
            }
        } else if (numIndicesUsed < dims.size()) {
            // 部分索引，返回指向子数组的指针
            std::vector<size_t> remainingDims(dims.begin() + numIndicesUsed, dims.end());
            Type* subArrayType = Type::getArrayType(arrType->getBaseElementType(), remainingDims);
            resultType = Type::getPointerType(subArrayType);
        } else if (numIndicesUsed == dims.size()) {
            // 完全索引，返回指向元素的指针
            resultType = Type::getPointerType(arrType->getBaseElementType());
        } else {
            throw SemanticError("Too many indices for array " + varName);
        }

        if(!mTables.isFunctionParam(varName)){
            if (indices.empty()) {
                // 没有任何索引时，说明自动退化了，要插入两个 0
                indices.push_back(ConstantValue::get(0));
                indices.push_back(ConstantValue::get(0));
            } else {
                // 至少用了一个索引，只插入一个前导 0
                indices.insert(indices.begin(), ConstantValue::get(0));
            }
        }

        var = builder.createGetElementPtrInst(resultType, var, indices);
        return static_cast<Value*>(var);
     
    }
    else{

       // 统一处理常量：全局和局部都返回ConstantValue对象
        if (var->isConstant()) {
            if (isLeftValue) {
                throw SemanticError("Cannot assign to constant value " + varName);
            }
            
            // 全局常量：直接返回初始化值
            if (auto globalVar = dynamic_cast<GlobalValue*>(var)) {
                return static_cast<Value*>(globalVar->init());
            }
            // 局部常量：返回ConstantValue对象本身
            else if (auto constantVal = dynamic_cast<ConstantValue*>(var)) {
                return static_cast<Value*>(constantVal);
            }
            // 其他常量类型
            else {
                return var;
            }
        }

        if (var->getType()->isPointer()) {
        // var 是地址类型，load取值           
            if (isLeftValue) {
                return var;
            } else {
                LoadInst* load = builder.createLoadInst(var);
                return static_cast<Value*>(load);
            }
        } 
        else {
            // var 是值类型，直接返回
            if (isLeftValue) {
                throw SemanticError("Cannot assign to non-pointer value " + varName);
            }
            return var;
        }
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
        return visitLVal(ctx->lVal());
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
    Value *res = nullptr;
    if (ctx->ILITERAL())
    {
        const auto text = ctx->ILITERAL()->getText();
        int        base = 10;
        std::string valText = text;
        if (text.find("0x") == 0 || text.find("0X") == 0)
        {
            base = 16;
            valText = text.substr(2);
        }
        else if (text.find("0b") == 0 || text.find("0B") == 0)
        {
            base = 2;
            valText = text.substr(2);
        }
        else if (text.find("0") == 0&&text.size()>1)
        {
            base = 8;
            valText = text.substr(1);
        }
        

        int val = std::stol(valText, 0, base);
        res = ConstantValue::get(val);
        res->setName("const_" + std::to_string(val));
    }
    else if (ctx->FLITERAL())
    {
        const auto text = ctx->FLITERAL()->getText();
        float val;

        if (text.find("0x") == 0 || text.find("0X") == 0) {
            // 处理十六进制浮点数，如 0x1.921fb6p+1
            std::string hex_part = text.substr(2); // 去掉 0x 前缀
            size_t p_pos = hex_part.find('p');
            if (p_pos == std::string::npos) {
                p_pos = hex_part.find('P');
            }
            
            if (p_pos != std::string::npos) {
                // 分离尾数和指数
                std::string mantissa = hex_part.substr(0, p_pos);
                std::string exponent = hex_part.substr(p_pos + 1);
                
                // 计算尾数
                float m = 0.0f;
                size_t dot_pos = mantissa.find('.');
                if (dot_pos != std::string::npos) {
                    // 整数部分
                    std::string int_part = mantissa.substr(0, dot_pos);
                    m = std::stof("0x" + int_part, nullptr);
                    
                    // 小数部分
                    std::string frac_part = mantissa.substr(dot_pos + 1);
                    float frac = 0.0f;
                    for (size_t i = 0; i < frac_part.length(); ++i) {
                        int digit = (frac_part[i] >= 'a') ? (frac_part[i] - 'a' + 10) :
                                  (frac_part[i] >= 'A') ? (frac_part[i] - 'A' + 10) :
                                  (frac_part[i] - '0');
                        frac = frac * 16.0f + digit;
                    }
                    frac /= std::pow(16.0f, frac_part.length());
                    m += frac;
                } else {
                    m = std::stof("0x" + mantissa, nullptr);
                }
                
                // 计算指数
                int exp = std::stoi(exponent);
                val = m * std::pow(2.0f, exp);
            } else {
                // 没有指数部分，直接转换
                val = std::stof(text, nullptr);
            }
        } else {
            val = std::stof(text);
        }

        res = ConstantValue::get(val);
        // 使用原始文本作为名称，保持精度信息
        res->setName("const_float_" + text);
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
        return visitCall(ctx->call());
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
        else if (op == "-") {
            if (mTables.isGlobalScope()) {
                if (operand->isConstant()) {
                    if (operand->getType()->isI32()) {
                        int opr = static_cast<ConstantValue*>(operand)->getInt();
                        ConstantValue* negated = ConstantValue::get(-opr);
                        return static_cast<Value*>(negated);
                    }
                    else if (operand->getType()->isFloat()) {
                        float opr = static_cast<ConstantValue*>(operand)->getFloat();
                        ConstantValue* negated = ConstantValue::get(-opr);
                        return static_cast<Value*>(negated);
                    }
                }
                else {
                    cerr << "Error: Cannot negate a non-constant value in global scope." << endl;
                    exit(-1);
                }
            }
            else {
                operand=derefIfPointer(operand);
                if (operand->getType()->isI32()) {
                    UnaryInst* neg = builder.createNegInst(operand);
                    return static_cast<Value*>(neg);
                }
                else if (operand->getType()->isFloat()) {
                    UnaryInst* fneg = builder.createFNegInst(operand);
                    return static_cast<Value*>(fneg);
                }
                else {
                    // 尝试将操作数转换为i32类型再取负
                    operand = tryAutoCast(operand, Type::getI32Type());
                    UnaryInst* neg = builder.createNegInst(operand);
                    return static_cast<Value*>(neg);
                }
            }
        }

        else if (op == "!")
        {
            // 对操作数进行解引用和类型转换
            operand = derefIfPointer(operand);
            operand = tryAutoCast(operand, Type::getI1Type());

            // 创建逻辑取反指令：result = operand == false
            Value* falseValue = ConstantValue::get(false);  // i1 类型的 false
            Value* notResult = builder.createICmpEQInst(operand, falseValue, "not_result");

            return notResult;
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
    enum { MUL, DIV, MOD } opType =
        ctx->MUL() ? MUL :
        ctx->DIV() ? DIV :
        MOD;

    // 处理左操作数（递归处理mulExp）
    auto leftAny = ctx->mulExp()->accept(this);
    Value* leftVal = nullptr;
    
    // 处理右操作数（unaryExp）
    auto rightAny = ctx->unaryExp()->accept(this);
    Value* rightVal = nullptr;

    Value* lval = std::any_cast<Value*>(leftAny);
    Value* rval = std::any_cast<Value*>(rightAny);


    if(lval->isConstant() && rval->isConstant()) {
        auto* lconst = dynamic_cast<ConstantValue*>(lval);
        auto* rconst = dynamic_cast<ConstantValue*>(rval);

        if (lconst && rconst) {
            if (lconst->getType()->isI32() && rconst->getType()->isI32()) {
                int l = lconst->getInt();
                int r = rconst->getInt();
                int result;
                switch (opType)
                {
                case MUL:
                    result=l*r;
                    break;
                case DIV:
                    result=l/r;
                    break;
                case MOD:
                    result=l%r;
                    break;
                default:
                    break;
                }
                ConstantValue * res= ConstantValue::get(result);
                // 设置常量值的名称
                res->setName("const_" + std::to_string(result));
                return  static_cast<Value*>(res);
            } 
            else if ((lconst->getType()->isI32() || lconst->getType()->isFloat()) &&
                    (rconst->getType()->isI32() || rconst->getType()->isFloat())) {
                float l = lconst->getType()->isI32() ? static_cast<float>(lconst->getInt()) : lconst->getFloat();
                float r = rconst->getType()->isI32() ? static_cast<float>(rconst->getInt()) : rconst->getFloat();
                float result;
                switch (opType)
                {
                case MUL:
                    result=l*r;
                    break;
                case DIV:
                    result=l/r;
                    break;
                case MOD:
                    throw std::runtime_error("Modulo operation not supported for float");
                    break;
                default:
                    break;
                }
                ConstantValue * res= ConstantValue::get(result);
                // 设置常量值的名称
                res->setName("const_" + std::to_string(result));
                return  static_cast<Value*>(res);
            }
        }
    }
    else{
        if (mTables.isGlobalScope())
            throw SemanticError("Operands must be constant in global scope for MulExp");
    }


    if (leftAny.type() == typeid(Value*))
        leftVal = std::any_cast<Value*>(leftAny);
    else if (leftAny.type() == typeid(int))
        leftVal = ConstantValue::get(std::any_cast<int>(leftAny));
    else if (leftAny.type() == typeid(float))
        leftVal = ConstantValue::get(std::any_cast<float>(leftAny));


    if (rightAny.type() == typeid(Value*))
        rightVal = std::any_cast<Value*>(rightAny);
    else if (rightAny.type() == typeid(int))
        rightVal = ConstantValue::get(std::any_cast<int>(rightAny));
    else if (rightAny.type() == typeid(float))
        rightVal = ConstantValue::get(std::any_cast<float>(rightAny));

    // 解引用指针
    leftVal = derefIfPointer(leftVal);
    rightVal = derefIfPointer(rightVal);

    // 类型检查
    if (!leftVal || !rightVal)
        throw std::runtime_error("Invalid operands for arithmetic operation");

    // 类型提升
    Type* targetType = (leftVal->getType()->isFloat() || rightVal->getType()->isFloat())
                         ? Type::getFloatType()
                         : Type::getI32Type();

    leftVal = tryAutoCast(leftVal, targetType);
    rightVal = tryAutoCast(rightVal, targetType);

    // 生成 IR 指令
    BinaryInst* result = nullptr;

    if (targetType->isI32())
    {
        switch (opType)
        {
        case MUL:
            result = builder.createMulInst(leftVal, rightVal); break;
        case DIV:
            result = builder.createDivInst(leftVal, rightVal); break;
        case MOD:
            result = builder.createRemInst(leftVal, rightVal); break;
        }
    }
    else if (targetType->isFloat())
    {
        switch (opType)
        {
        case MUL:
            result = builder.createFMulInst(leftVal, rightVal); break;
        case DIV:
            result = builder.createFDivInst(leftVal, rightVal); break;
        case MOD:
            throw std::runtime_error("Modulo operation not supported for float");
        }
    }
    else
    {
        throw std::runtime_error("Unsupported type for arithmetic operation");
    }

    return static_cast<Value*>(result);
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
        Value *val = nullptr;
        if (result.type() == typeid(Value*)) {
            val = std::any_cast<Value*>(result);
        } else {
            DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "visitLOrExp returned type: " + std::string(result.type().name()));
            throw std::runtime_error("visitLOrExp returned non-Value* type");
        }

        if (!val) {
            throw std::runtime_error("visitLOrExp returned null Value*");
        }


        // 如果是指针类型，需要先加载值
        val = derefIfPointer(val);

        // 使用 tryAutoCast 转换为 i1 类型
        return tryAutoCast(val, Type::getI1Type());
    }
    catch (const std::bad_any_cast &e)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Failed to cast result to Value*: " + std::string(e.what()));
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Result type: " + std::string(result.type().name()));
        throw;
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
 * @author zly, ljc
 **/
std::any SysYIRGenerator::visitLOrExp(SysYParser::LOrExpContext *ctx)
{
    if (!ctx->OR())
    {
        return ctx->lAndExp()->accept(this);
    }

    // 生成唯一ID用于基本块命名
    static int orCounter = 0;
    int currentOrID = orCounter++;

    auto *func = builder.getBasicBlock()->getParent();
    auto rhsBB = std::make_unique<BasicBlock>("lor.rhs." + std::to_string(currentOrID));
    auto mergeBB = std::make_unique<BasicBlock>("lor.merge." + std::to_string(currentOrID));
    auto mergeTrueBB = std::make_unique<BasicBlock>("lor.merge_true." + std::to_string(currentOrID));

    BasicBlock *rhsPtr = rhsBB.get();
    BasicBlock *mergePtr = mergeBB.get();
    BasicBlock *mergeTruePtr = mergeTrueBB.get();

    // 获取当前的true/false目标
    auto *originalTrueTarget = builder.getTrueTarget();
    auto *originalFalseTarget = builder.getFalseTarget();

    // 计算左侧表达式，如果为真跳转到merge_true，为假跳转到rhs
    builder.pushTF(mergeTruePtr, rhsPtr);
    Value *lhs = std::any_cast<Value *>(ctx->lOrExp()->accept(this));
    builder.popTF();

    lhs = derefIfPointer(lhs);
    lhs = tryAutoCast(lhs, Type::getI1Type());

    // 条件跳转：如果左侧为真，跳转到merge_true；否则跳转到右侧表达式
    std::vector<Value*> emptyArgs;
    builder.createCondBrInst(lhs, mergeTruePtr, rhsPtr, emptyArgs, emptyArgs);
    auto *lhsBB = builder.getBasicBlock();
    lhsBB->addSuccessor(mergeTruePtr);
    lhsBB->addSuccessor(rhsPtr);
    mergeTruePtr->addPredecessor(lhsBB);
    rhsPtr->addPredecessor(lhsBB);

    // 创建merge_true块：直接跳转到merge
    func->addBasicBlock(std::move(mergeTrueBB));
    builder.setPosition(mergeTruePtr, mergeTruePtr->begin());
    builder.createUncondBrInst(mergePtr, emptyArgs);
    mergeTruePtr->addSuccessor(mergePtr);
    mergePtr->addPredecessor(mergeTruePtr);

    // 处理右侧表达式
    func->addBasicBlock(std::move(rhsBB));
    builder.setPosition(rhsPtr, rhsPtr->begin());

    // 右侧表达式计算完后跳转到merge
    Value *rhs = std::any_cast<Value *>(ctx->lAndExp()->accept(this));
    rhs = derefIfPointer(rhs);
    rhs = tryAutoCast(rhs, Type::getI1Type());

    // 获取当前实际所在的基本块（可能因为嵌套表达式而改变）
    BasicBlock *actualRhsEndBlock = builder.getBasicBlock();

    builder.createUncondBrInst(mergePtr, emptyArgs);
    actualRhsEndBlock->addSuccessor(mergePtr);
    mergePtr->addPredecessor(actualRhsEndBlock);

    // 创建merge块：使用PHI节点合并结果
    func->addBasicBlock(std::move(mergeBB));
    builder.setPosition(mergePtr, mergePtr->begin());

    // 创建PHI节点：从merge_true来的是true，从实际的rhs结束块来的是rhs的值
    Value *trueValue = ConstantValue::get(true);
    auto phi = builder.createPhiInst(Type::getI1Type(), "lor.result." + std::to_string(currentOrID));
    phi->addIncoming(trueValue, mergeTruePtr);
    phi->addIncoming(rhs, actualRhsEndBlock);

    return static_cast<Value*>(phi);
}

/**
 * @brief 访问逻辑与表达式节点，生成相应的中间表示（IR）。
 *
 * lAndExp: eqExp | lAndExp '&&' eqExp;
 *
 * @param ctx 指向SysYParser生成的LAndExpContext的指针，表示当前的逻辑与表达式上下文。
 * @return 返回一个std::any类型的值，表示逻辑与表达式的结果。
 * @author zly, ljc
 */
std::any SysYIRGenerator::visitLAndExp(SysYParser::LAndExpContext *ctx)
{
    if (!ctx->AND())
    {
        return visitEqExp(ctx->eqExp());
    }

    // 生成唯一ID用于基本块命名
    static int andCounter = 0;
    int        currentAndID = andCounter++;

    auto *func = builder.getBasicBlock()->getParent();
    auto rhsBB = std::make_unique<BasicBlock>("land.rhs." + std::to_string(currentAndID));
    auto mergeBB = std::make_unique<BasicBlock>("land.merge." + std::to_string(currentAndID));
    auto mergeFalseBB = std::make_unique<BasicBlock>("land.merge_false." + std::to_string(currentAndID));

    BasicBlock *rhsPtr = rhsBB.get();
    BasicBlock *mergePtr = mergeBB.get();
    BasicBlock *mergeFalsePtr = mergeFalseBB.get();

    // 获取当前的true/false目标
    auto *originalTrueTarget = builder.getTrueTarget();
    auto *originalFalseTarget = builder.getFalseTarget();

    // 计算左侧表达式，如果为假跳转到merge_false，为真跳转到rhs
    builder.pushTF(rhsPtr, mergeFalsePtr);
    Value *lhs = std::any_cast<Value *>(ctx->lAndExp()->accept(this));
    builder.popTF();

    lhs = derefIfPointer(lhs);
    lhs = tryAutoCast(lhs, Type::getI1Type());

    // 条件跳转：如果左侧为真，跳转到右侧表达式；否则跳转到merge_false
    std::vector<Value*> emptyArgs;
    builder.createCondBrInst(lhs, rhsPtr, mergeFalsePtr, emptyArgs, emptyArgs);
    auto *lhsBB = builder.getBasicBlock();
    lhsBB->addSuccessor(rhsPtr);
    lhsBB->addSuccessor(mergeFalsePtr);
    rhsPtr->addPredecessor(lhsBB);
    mergeFalsePtr->addPredecessor(lhsBB);

    // 创建merge_false块：直接跳转到merge
    func->addBasicBlock(std::move(mergeFalseBB));
    builder.setPosition(mergeFalsePtr, mergeFalsePtr->begin());
    builder.createUncondBrInst(mergePtr, emptyArgs);
    mergeFalsePtr->addSuccessor(mergePtr);
    mergePtr->addPredecessor(mergeFalsePtr);

    // 处理右侧表达式
    func->addBasicBlock(std::move(rhsBB));
    builder.setPosition(rhsPtr, rhsPtr->begin());

    // 右侧表达式计算完后跳转到merge
    Value *rhs = std::any_cast<Value *>(ctx->eqExp()->accept(this));
    rhs = derefIfPointer(rhs);
    rhs = tryAutoCast(rhs, Type::getI1Type());

    // 获取当前实际所在的基本块（可能因为嵌套表达式而改变）
    BasicBlock *actualRhsEndBlock = builder.getBasicBlock();

    builder.createUncondBrInst(mergePtr, emptyArgs);
    actualRhsEndBlock->addSuccessor(mergePtr);
    mergePtr->addPredecessor(actualRhsEndBlock);

    // 创建merge块：使用PHI节点合并结果
    func->addBasicBlock(std::move(mergeBB));
    builder.setPosition(mergePtr, mergePtr->begin());

    // 创建PHI节点：从merge_false来的是false，从实际的rhs结束块来的是rhs的值
    Value *falseValue = ConstantValue::get(false);
    auto phi = builder.createPhiInst(Type::getI1Type(), "land.result." + std::to_string(currentAndID));
    phi->addIncoming(falseValue, mergeFalsePtr);
    phi->addIncoming(rhs, actualRhsEndBlock);

    return static_cast<Value*>(phi);
}

/**
 * @brief 访问等式表达式节点，生成相应的中间表示（IR）。
 *
 * eqExp: relExp | eqExp ('==' | '!=') relExp;
 *
 * @param ctx 指向SysYParser生成的EqExpContext的指针，表示当前的等式表达式上下文。
 * @return 返回一个std::any类型的值，表示等式表达式的结果。
 * @author zly, ljc
 */
std::any SysYIRGenerator::visitEqExp(SysYParser::EqExpContext *ctx)
{
    if (!ctx->eqExp())
    {
        return visitRelExp(ctx->relExp());
    }

    // 确定操作类型（== 或 !=）
    enum
    {
        EQ,
        NE
    } opType
        = ctx->EQ() ? EQ : NE;

    // 获取左右操作数
    Value *lhs = std::any_cast<Value *>(ctx->eqExp()->accept(this));
    Value *rhs = std::any_cast<Value *>(ctx->relExp()->accept(this));
    lhs = derefIfPointer(lhs);
    rhs = derefIfPointer(rhs);
    if (!lhs || !rhs)
    {
        throw SemanticError("Comparison operands cannot be null");
    }


    // 类型对齐（统一为int或float）
    Type *targetType = getCommonType(lhs->getType(),rhs->getType());

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);

    // 生成比较指令
    Value *result = nullptr;
    // 检查是否都是常量值
    if (auto lconst = dynamic_cast<ConstantValue*>(lhs), rconst = dynamic_cast<ConstantValue*>(rhs); lconst && rconst) {
        bool boolResult = false;
        if (targetType->isI1()) {
            boolResult = (opType == EQ) ? (lconst->getBool() == rconst->getBool()) : (lconst->getBool() != rconst->getBool());
        } else if (targetType->isI32()) {
            boolResult = (opType == EQ) ? (lconst->getInt() == rconst->getInt()) : (lconst->getInt() != rconst->getInt());
        } else if (targetType->isFloat()) {
            boolResult = (opType == EQ) ? (lconst->getFloat() == rconst->getFloat()) : (lconst->getFloat() != rconst->getFloat());
        }
        result = ConstantValue::get(boolResult);
    } else {
        if (targetType->isI32())
        {   
            result = opType == EQ ? builder.createICmpEQInst(lhs, rhs) : builder.createICmpNEInst(lhs, rhs);
        }
        else
        {
            result = opType == EQ ? builder.createFCmpEQInst(lhs, rhs) : builder.createFCmpNEInst(lhs, rhs);
        }
    }

    // 必须显式转换为Value*类型返回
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
    lhs = derefIfPointer(lhs);
    rhs = derefIfPointer(rhs);
    if (!lhs || !rhs)
        throw SemanticError("RelExp operand is null");

    // 类型对齐
    Type *targetType = getCommonType(lhs->getType(),rhs->getType());

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);
    BinaryInst *result = nullptr;
    if (targetType->isI32())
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

    return static_cast<Value *>(result);

}

}
