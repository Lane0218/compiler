#include "visitor/SysYIRGenerator.h"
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
        if (expResult.has_value())
        {
            try
            {
                exp = std::any_cast<Value *>(expResult);
                //cerr<<"expResult:"<<exp->getType()->kind<<endl;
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
        return exp;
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
/*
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

    // 处理类型转换,如果任意操作数是float，则将所有操作数转换为float，类型提升
    Type *targetType = (leftVal->getType()->isFloat() || rightVal->getType()->isFloat()) ? Type::getFloatType() : Type::getI32Type();

    leftVal = tryAutoCast(leftVal, targetType);
    rightVal = tryAutoCast(rightVal, targetType);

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
*/
// 增加常量求值模式（处理全局变量初始化），此时不生产load-store指令，常量折叠
//发现bug，无法处理a+b+c这种表达式,给注释掉了
/*
std::any SysYIRGenerator::visitAddExp(SysYParser::AddExpContext *ctx)
{
    // 常量求值模式

if (mTables.isGlobalScope()) {
    // 检查当前addExp节点是否有运算符（ADD或SUB）
    bool hasOp = ctx->ADD() || ctx->SUB();
    if (hasOp) {
        // 处理有运算符的情况：左操作数是addExp，右操作数是mulExp
        ConstantValue* leftVal = nullptr;
        ConstantValue* rightVal = nullptr;

        // 递归处理左操作数（addExp子节点）
        auto leftResult = visitAddExp(ctx->addExp());
        Value* leftValue = std::any_cast<Value*>(leftResult);
        leftVal = dynamic_cast<ConstantValue*>(leftValue);
        if (!leftVal) {
            throw std::runtime_error("Left operand is not a constant in addExp");
        }

        // 处理右操作数（mulExp子节点）
        auto rightResult = visit(ctx->mulExp());
        Value* rightValue = std::any_cast<Value*>(rightResult);

        if (auto load = dynamic_cast<LoadInst*>(rightVal)) {
            rightValue = load->getOperand(0); // 处理全局常量引用
        }
        
        rightVal = dynamic_cast<ConstantValue*>(rightValue);
        if (!rightVal) {
            throw std::runtime_error("Right operand is not a constant in addExp");
        }

        // 确定运算符类型（加法或减法）
        bool isAdd = ctx->ADD() != nullptr;

        // 执行加法或减法运算
        if (leftVal->getType()->isFloat() || rightVal->getType()->isFloat()) {
            float l = leftVal->getType()->isI32() ? static_cast<float>(leftVal->getInt()) 
                                                : leftVal->getFloat();
            float r = rightVal->getType()->isI32() ? static_cast<float>(rightVal->getInt())
                                                : rightVal->getFloat();
            float result = isAdd ? (l + r) : (l - r);
            return static_cast<Value*>(ConstantValue::get(result));
        } else {
            int l = leftVal->getInt();
            int r = rightVal->getInt();
            int result = isAdd ? (l + r) : (l - r);
            return static_cast<Value*>(ConstantValue::get(result));
        }
    } else {
        // 无运算符，直接返回mulExp的值
        auto result = visitMulExp(ctx->mulExp());
        Value* value = std::any_cast<Value*>(result);
        ConstantValue* val = dynamic_cast<ConstantValue*>(value);
        if (!val) {
            throw std::runtime_error("Operand is not a constant in mulExp");
        }
        return static_cast<Value*>(val);
    }
}


    //-------------------------------------------
    // 动态代码生成模式（局部变量/函数内逻辑）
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
        if (leftVal->getType()->isFloat() && rightVal->getType()->isI32())
        {
            rightVal = builder.createItoFInst(rightVal);
        }
        else if (leftVal->getType()->isI32() && rightVal->getType()->isFloat())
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
    if (leftVal->getType()->isI32())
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
*/
//author:zly
Value *SysYIRGenerator::tryConvertAnyToValue(const std::any &val)
{
    if (val.type() == typeid(int))
        return ConstantValue::get(std::any_cast<int>(val));
    if (val.type() == typeid(float))
        return ConstantValue::get(std::any_cast<float>(val));
     // 显式尝试所有常见 Value 子类型
    if (val.type() == typeid(Value *))
        return std::any_cast<Value *>(val);
    if (val.type() == typeid(ConstantValue *))
        return std::any_cast<ConstantValue *>(val);
    if (val.type() == typeid(LoadInst *))
        return std::any_cast<LoadInst *>(val);
    if (val.type() == typeid(AllocaInst *))
        return std::any_cast<AllocaInst *>(val);
    if (val.type() == typeid(BinaryInst *))
        return std::any_cast<BinaryInst *>(val);
    if (val.type() == typeid(CallInst *))
        return std::any_cast<CallInst *>(val);
    if (val.type() == typeid(GetElementPtrInst *))
        return std::any_cast<GetElementPtrInst *>(val);

    // fallback：尝试使用 void* -> dynamic_cast 成 Value*
    try {
        auto raw = std::any_cast<void *>(val);
        if (auto v = dynamic_cast<Value *>(static_cast<Value *>(raw))) {
            return v;
        }
    } catch (...) {
        throw SemanticError("Unsupported or invalid value for Value* conversion");
    }

    throw SemanticError("Unsupported any type to convert to Value*");
}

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

    // 有左子树，说明是 AddExp → AddExp ('+' | '-') MulExp
    auto left = ctx->addExp()->accept(this);
    auto right = ctx->mulExp()->accept(this);
    bool isAdd = ctx->ADD() != nullptr;

    // 常量表达式折叠，仅在全局作用域
    if (mTables.isGlobalScope())
    {
        if (left.type() == typeid(int) && right.type() == typeid(int))
        {
            int l = std::any_cast<int>(left), r = std::any_cast<int>(right);
            return isAdd ? l + r : l - r;
        }
        else
        {
            float l = left.type() == typeid(int) ? static_cast<float>(std::any_cast<int>(left)) : std::any_cast<float>(left);
            float r = right.type() == typeid(int) ? static_cast<float>(std::any_cast<int>(right)) : std::any_cast<float>(right);
            return isAdd ? l + r : l - r;
        }
    }

    // 局部作用域生成 IR
    Value *leftVal = tryConvertAnyToValue(left);
    Value *rightVal = tryConvertAnyToValue(right);

    leftVal = derefIfPointer(leftVal);
    rightVal = derefIfPointer(rightVal);

    Type *commonType = getCommonType(leftVal->getType(), rightVal->getType());
    leftVal = tryAutoCast(leftVal, commonType);
    rightVal = tryAutoCast(rightVal, commonType);

    Value *result = nullptr;
    if (commonType->isI32())
    {
        result = isAdd ? builder.createAddInst(leftVal, rightVal)
                       : builder.createSubInst(leftVal, rightVal);
    }
    else if (commonType->isFloat())
    {
        result = isAdd ? builder.createFAddInst(leftVal, rightVal)
                       : builder.createFSubInst(leftVal, rightVal);
    }
    else
    {
        throw SemanticError("Unsupported type in AddExp");
    }

    return static_cast<Value *>(result);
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

    // 处理数组访问:TODO
    //lVal: IDENT ('[' exp ']')*;
    cerr<<"var->getName():"<<var->getName()<<endl;
   
    // 假设 var 是指向 int[4][2] 的指针
    if (var->getType()->isPointer()) {
        // 2. 显式转换为 PointerType
        PointerType* ptrType = (PointerType*)var->getType();
        // 3. 获取指针指向的类型
        Type* pointeeType = ptrType->getBaseType(); // 假设已实现此方法
        /*
        if (pointeeType->isArray()) {
            cout << "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhharraay!!!!!!!!!!!!!!!!!!!!!!!" << endl;
            //是数组类型
            //如果是左值，给地址；如果是右值，load值出来。
            ArrayType* arrType = dynamic_cast<ArrayType*>(var->getType());
            if (!arrType) {
                throw SemanticError("Expected array type");
            }

            auto baseType=arrType->getElementType();
            const auto& dims = arrType->getDimensions();

            std::vector<Value*> indices;
            int dimIdx = 0;

            // 处理每一维的 exp，生成索引
            for (auto expCtx : ctx->exp()) {
                Value* index = std::any_cast<Value*>(expCtx->accept(this));
                index = tryAutoCast(index, Type::getI32Type());
                indices.push_back(index);
                if (indices.size() > dims.size()) {
                    throw SemanticError("Too many indices for array " + varName);
                }
                dimIdx++;
            }

            // 如果索引维度小于数组维度，说明取的是子数组（例如 a 是 int[2][3]，a[1] 是 int[3]）
            // 所以我们每次都往 baseType 里面降维
            Type* curType = arrType;
            for (int i = 0; i < indices.size(); ++i) {
                if (auto* arrayT = dynamic_cast<ArrayType*>(curType)) {
                    curType = arrayT->getElementType(); // 每降一维
                }
            }

            // 最终获取目标元素的地址
            //var = builder.createGetElementPtrInst(curType, var, indices);
            Value* addr = builder.createGetElementPtrInst(baseType, var, indices);
            cout << addr << endl;
            std::cout << "DEBUG [GEP]: Generated address=" << addr 
                    << " (type=" << addr->getType() << ")\n";
            
            
            if (isLeftValue){
                cout << "return var!!!\n";
                return var;
            }
            else
            {
                LoadInst* load = builder.createLoadInst(addr);
                std::cout << "DEBUG [Load]: Loaded value=" << load
                        << " (type=" << load->getType() << ")\n";
                return static_cast<Value*>(load);

            }
        }*/
        if (pointeeType->isArray()) {
            std::cout << "DEBUG [ArrayType]: Detected array type: " 
                    << pointeeType->isPointer() << "\n";

            ArrayType* arrType = dynamic_cast<ArrayType*>(pointeeType); // 注意：这里应该是pointeeType
            if (!arrType) {
                std::cerr << "ERROR: Expected array type but got: " 
                        << typeid(*pointeeType).name() << "\n";
                throw SemanticError("Expected array type");
            }

            auto baseType = arrType->getElementType();
            const auto& dims = arrType->getDimensions();
            
            // 调试信息2：打印数组维度信息
            std::cout << "DEBUG [ArrayDims]: Dimensions=[";
            for (auto dim : dims) std::cout << dim << ",";
            std::cout << "], BaseType=" << baseType->isInt() << "\n";

            std::vector<Value*> indices;
            int dimIdx = 0;

            // 处理每一维的 exp
            for (auto expCtx : ctx->exp()) {
                Value* index = std::any_cast<Value*>(expCtx->accept(this));
                std::cout << "DEBUG [Index" << dimIdx << "]: Raw index value=" 
                        << index << "\n";
                
                index = tryAutoCast(index, Type::getI32Type());
                std::cout << "DEBUG [Index" << dimIdx << "]: After cast to i32=" 
                        << index << "\n";
                
                indices.push_back(index);
                if (indices.size() > dims.size()) {
                    std::cerr << "ERROR: Too many indices (have " << indices.size() 
                            << ", max " << dims.size() << ")\n";
                    throw SemanticError("Too many indices for array " + varName);
                }
                dimIdx++;
            }

            // 调试信息3：打印实际使用的索引值
            std::cout << "DEBUG [Indices]: Using indices=[";
            for (auto idx : indices) std::cout << idx << ",";
            std::cout << "]\n";


            // 2. 计算存储位置（使用 CreateGEP）
            // CreateGEP 计算指针偏移，得到目标地址
            //std::string regName = name + "_" + std::to_string(index);  
           // Value* addr = builder.createGetElementPtrInst(baseType, alloca, {indexValue}, {}, {}, regName);

            // 计算地址
            /*std::vector<Value*> gepIndices;
            gepIndices.push_back(ConstantValue::get(0)); // 必须的初始0索引
            for(size_t i = 0; i < indices.size(); i++ )
                gepIndices.push_back(indices[i]);*/
            GetElementPtrInst* addr = builder.createGetElementPtrInst(ptrType, var, indices, arrType->getDimensions(), {0});

            if (isLeftValue) {
                std::cout << "DEBUG [Result]: Returning address (LValue)\n";
                return static_cast<Value*>(addr);  // 注意：这里应该返回addr而不是var
            } else {
                LoadInst* load = builder.createLoadInst(static_cast<Value*>(addr));
                std::cout << "DEBUG [Load]: Loaded value=" << load
                        << " (type=" << load->getType() << ")\n";
                return static_cast<Value*>(load);
            }
        }
        else{
            // var 是地址类型，load取值
            if (isLeftValue) {
                return var;
            } else {
                LoadInst* load = builder.createLoadInst(var);
                return static_cast<Value*>(load);
            }
        }
    }
    else{
        // var 是值类型，直接返回
        if (isLeftValue) {
            throw SemanticError("Cannot assign to non-pointer value " + varName);
        }
        return var;
    }
    /*
    if(var->getType()->isArray()){
        cout << "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhharraay!!!!!!!!!!!!!!!!!!!!!!!" << endl;
        //是数组类型
        //如果是左值，给地址；如果是右值，load值出来。
        ArrayType* arrType = dynamic_cast<ArrayType*>(var->getType());
        if (!arrType) {
            throw SemanticError("Expected array type");
        }

        auto baseType=arrType->getElementType();
        const auto& dims = arrType->getDimensions();

        std::vector<Value*> indices;
        int dimIdx = 0;

        // 处理每一维的 exp，生成索引
        for (auto expCtx : ctx->exp()) {
            Value* index = std::any_cast<Value*>(expCtx->accept(this));
            index = tryAutoCast(index, Type::getI32Type());
            indices.push_back(index);
            if (indices.size() > dims.size()) {
                throw SemanticError("Too many indices for array " + varName);
            }
            dimIdx++;
        }

        // 如果索引维度小于数组维度，说明取的是子数组（例如 a 是 int[2][3]，a[1] 是 int[3]）
        // 所以我们每次都往 baseType 里面降维
        Type* curType = arrType;
        for (int i = 0; i < indices.size(); ++i) {
            if (auto* arrayT = dynamic_cast<ArrayType*>(curType)) {
                curType = arrayT->getElementType(); // 每降一维
            }
        }

        // 最终获取目标元素的地址
        var = builder.createGetElementPtrInst(curType, var, indices);

        
        if (isLeftValue){
            return var;
        }
        else
        {
            LoadInst* load = builder.createLoadInst(var);
            return static_cast<Value*>(load);

        }
    }
    else{
        // 普通变量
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
    }*/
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
        else if (op == "-")
        {
            if (operand->getType()->isI32())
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

    // 处理类型转换,如果任意操作数是float，则将所有操作数转换为float，类型提升
    Type *targetType = (leftVal->getType()->isFloat() || rightVal->getType()->isFloat()) ? Type::getFloatType() : Type::getI32Type();

    leftVal = tryAutoCast(leftVal, targetType);
    rightVal = tryAutoCast(rightVal, targetType);

    // 生成运算指令
    Value *result = nullptr;
    if (leftVal->getType()->isI32())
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
 * @author zly, ljc
 **/
std::any SysYIRGenerator::visitLOrExp(SysYParser::LOrExpContext *ctx)
{
    if (!ctx->OR())
    {
        return visitLAndExp(ctx->lAndExp());
    }

    // 生成唯一ID用于基本块命名
    static int orCounter = 0;
    int        currentOrID = orCounter++;

    auto *func = builder.getBasicBlock()->getParent();
    auto *rhsBB = func->addBasicBlock("lor.rhs." + std::to_string(currentOrID));

    // 设置控制流关系
    rhsBB->getPredecessors().push_back(builder.getBasicBlock());
    builder.getBasicBlock()->getSuccessors().push_back(rhsBB);

    // 处理左侧表达式
    builder.pushTF(builder.getTrueTarget(), rhsBB);
    Value *lhs = std::any_cast<Value *>(ctx->lOrExp()->accept(this));

    // 条件跳转
    builder.createCondBrInst(lhs, builder.getTrueTarget(), rhsBB, {}, {});
    builder.popTF();

    // 处理右侧表达式
    builder.setPosition(rhsBB, rhsBB->begin());
    return ctx->lAndExp()->accept(this);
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
    auto *rhsBB = func->addBasicBlock("land.rhs." + std::to_string(currentAndID));

    // 设置控制流关系
    rhsBB->getPredecessors().push_back(builder.getBasicBlock());
    builder.getBasicBlock()->getSuccessors().push_back(rhsBB);

    // 处理左侧表达式
    builder.pushTF(rhsBB, builder.getFalseTarget());
    Value *lhs = std::any_cast<Value *>(ctx->lAndExp()->accept(this));

    // 条件跳转
    builder.createCondBrInst(lhs, rhsBB, builder.getFalseTarget(), {}, {});
    builder.popTF();

    // 处理右侧表达式
    builder.setPosition(rhsBB, rhsBB->begin());
    return ctx->eqExp()->accept(this);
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

    if (!lhs || !rhs)
    {
        throw SemanticError("Comparison operands cannot be null");
    }


    // 类型对齐（统一为int或float）
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getI32Type();

    lhs = tryAutoCast(lhs, targetType);
    rhs = tryAutoCast(rhs, targetType);

    // 生成比较指令
    Value *result = nullptr;
    if (targetType->isI32())
    {   
        result = opType == EQ ? builder.createICmpEQInst(lhs, rhs) : builder.createICmpNEInst(lhs, rhs);
    }
    else
    {
        result = opType == EQ ? builder.createFCmpEQInst(lhs, rhs) : builder.createFCmpNEInst(lhs, rhs);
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

    if (!lhs || !rhs)
        throw SemanticError("RelExp operand is null");

    // 类型对齐
    Type *targetType = (lhs->getType()->isFloat() || rhs->getType()->isFloat()) ? Type::getFloatType() : Type::getI32Type();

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
