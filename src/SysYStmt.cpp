#include "SysYIRGenerator.h"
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
//author:zly
std::any SysYIRGenerator::visitAssignStmt(SysYParser::AssignStmtContext *ctx)
{
    // === 获取左值 ===
    auto lvalResult = ctx->lVal()->accept(this);
    auto var = std::any_cast<Value *>(lvalResult);

    if (!var || !var->getType()->isPointer())
        throw std::runtime_error("Invalid lvalue in assignment (must be pointer)");

    auto ptrType = var->getType()->as<PointerType>();
    if (!ptrType)
        throw std::runtime_error("Lvalue is not a valid pointer type");

    auto expectedType = ptrType->getBaseType();

    // === 获取右值 ===
    auto expResult = ctx->exp()->accept(this);
    Value *rhsValue = nullptr;

    if (expResult.type() == typeid(Value *)) {
        rhsValue = std::any_cast<Value *>(expResult);

        // 如果右值是指针且基础类型匹配，进行load
        if (rhsValue->getType()->isPointer() && !rhsValue->getType()->isFunction()) {
            auto rhsPtrType = rhsValue->getType()->as<PointerType>();
            if (rhsPtrType && rhsPtrType->getBaseType() == expectedType) {
                rhsValue = builder.createLoadInst(rhsValue);
            }
        }

    } else if (expResult.type() == typeid(int)) {
        rhsValue = ConstantValue::get(std::any_cast<int>(expResult));
    } else if (expResult.type() == typeid(float)) {
        rhsValue = ConstantValue::get(std::any_cast<float>(expResult));
    } else {
        throw std::runtime_error("Invalid right value in assignment");
    }

    // === 类型检查与隐式转换 ===
    rhsValue = tryAutoCast(rhsValue, expectedType);

    // === 生成store指令 ===
    builder.createStoreInst(rhsValue, var);
    return nullptr;
}


/*
std::any SysYIRGenerator::visitBreakStmt(SysYParser::BreakStmtContext *ctx)
{
    auto *breakBlock = builder.getBasicBlock();
    auto *func = breakBlock->getParent();
    if (!func)
    {
        cerr << "Error: Break statement outside a loop." << endl;
        exit(EXIT_FAILURE);
    }
    auto *exitBlock = func->addBasicBlock("exit");
    builder.createUncondBrInst(exitBlock, {});
    return nullptr;
}
/*
std::any SysYIRGenerator::visitContinueStmt(SysYParser::ContinueStmtContext *ctx)
{
    auto *continueBlock = builder.getBasicBlock();
    auto *func = continueBlock->getParent();
    if (!func)
    {
        cerr << "Error: Continue statement outside a loop." << endl;
        exit(EXIT_FAILURE);
    }
    auto *loopBlock = func->getLoopBlock();
    if (!loopBlock)
    {
        cerr << "Error: Continue statement not in a loop." << endl;
        exit(EXIT_FAILURE);
    }
    builder.createUncondBrInst(loopBlock, {});
    return nullptr;
}
*/
/////////////////////////////////////if语句/////////////////////////////////////////


std::any SysYIRGenerator::visitIfStmt(SysYParser::IfStmtContext *ctx) {
    std::cerr << "=== Entering visitIfStmt ===" << std::endl;
    
    // 初始化计数器
    BasicBlock* curblock = builder.getBasicBlock();
    std::cerr << "Current block: " << curblock << std::endl;
    
    Function* curfunc = curblock->getParent();
    std::cerr << "Current function: " << curfunc << std::endl;

    // 创建基本块
    const auto thenblock = curfunc->addBasicBlock();   // THEN 分支
    const auto mergeblock = curfunc->addBasicBlock();  // 合并块
    std::cerr << "Created blocks - then: " << thenblock << ", merge: " << mergeblock << std::endl;

    // 处理条件表达式
    std::cerr << "Processing condition..." << std::endl;
    auto cond = any_cast<Value*>(ctx->cond()->accept(this));
    std::cerr << "Condition value: " << cond << std::endl;

    // if-then语句
    if(ctx->stmt().size() == 1) {
        std::cerr << "Processing if-then case..." << std::endl;
        
        // 连接当前块 → then
        curblock->getSuccessors().push_back(thenblock);
        thenblock->getPredecessors().push_back(curblock);
        std::cerr << "Connected current->then" << std::endl;

        // 连接 then → merge
        mergeblock->getPredecessors().push_back(thenblock);
        thenblock->getSuccessors().push_back(mergeblock);
        std::cerr << "Connected then->merge" << std::endl;

        // 连接当前块 → merge (直接跳转)
        curblock->getSuccessors().push_back(mergeblock);
        mergeblock->getPredecessors().push_back(curblock);
        std::cerr << "Connected current->merge" << std::endl;

        // 创建条件分支指令
        std::cerr << "Creating conditional branch..." << std::endl;
        builder.createCondBrInst(
            cond,           // 条件值
            thenblock,      // true目标
            mergeblock,     // false目标
            {},             // true参数
            {}              // false参数
        );

        // 处理then块
        std::cerr << "Processing then block..." << std::endl;
        builder.setPosition(thenblock, thenblock->begin());
        visitStmt(ctx->stmt()[0]);
        std::cerr << "Creating unconditional branch from then to merge..." << std::endl;
        Value* then_br = builder.createUncondBrInst(mergeblock, {});

        //设置插入点到退出块
        std::cerr << "Setting insertion point to merge block..." << std::endl;
        builder.setPosition(mergeblock, mergeblock->begin());
    }
    else if(ctx->stmt().size() == 2) { //if-then-else语句
        std::cerr << "Processing if-then-else case..." << std::endl;
        const auto elseblock = curfunc->addBasicBlock();  // ELSE 分支
        std::cerr << "Created else block: " << elseblock << std::endl;
        
        // 连接当前块 → then 和 else
        curblock->getSuccessors().push_back(thenblock);
        thenblock->getPredecessors().push_back(curblock);
        curblock->getSuccessors().push_back(elseblock);
        elseblock->getPredecessors().push_back(curblock);
        std::cerr << "Connected current->then and current->else" << std::endl;

        // 连接 then/else → merge
        thenblock->getSuccessors().push_back(mergeblock);
        elseblock->getSuccessors().push_back(mergeblock);
        mergeblock->getPredecessors().push_back(thenblock);
        mergeblock->getPredecessors().push_back(elseblock);
        std::cerr << "Connected then->merge and else->merge" << std::endl;

        // 创建条件分支指令
        std::cerr << "Creating conditional branch..." << std::endl;
        builder.createCondBrInst(
            cond,           // 条件值
            thenblock,      // true目标
            elseblock,      // false目标 (应该是elseblock而不是mergeblock)
            {},             // true参数
            {}              // false参数
        );

        // 处理 then 块
        std::cerr << "Processing then block..." << std::endl;
        builder.setPosition(thenblock, thenblock->begin());
        visitStmt(ctx->stmt(0));
        std::cerr << "Creating unconditional branch from then to merge..." << std::endl;
        builder.createUncondBrInst(mergeblock, {});

        // 处理 else 块
        std::cerr << "Processing else block..." << std::endl;
        builder.setPosition(elseblock, elseblock->begin());
        visitStmt(ctx->stmt(1));
        std::cerr << "Creating unconditional branch from else to merge..." << std::endl;
        builder.createUncondBrInst(mergeblock, {});

        // 设置插入点到 mergeblock
        std::cerr << "Setting insertion point to merge block..." << std::endl;
        builder.setPosition(mergeblock, mergeblock->begin());
    }

    std::cerr << "=== Exiting visitIfStmt ===" << std::endl;
    return nullptr;
}
    

    


///////////////////////////////////////////////////////////////////////////////////
}