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
            exp = std::any_cast<Value *>(expResult);
            cerr<<"expResult:"<<exp->getType()->kind<<endl;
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
    exp = derefIfPointer(exp);
    exp = tryAutoCast(exp, retType);

    // 创建退出块并返回
    //auto exitBlock = func->addBasicBlock("exit");
    //builder.createUncondBrInst(exitBlock, {});
    //builder.setPosition(exitBlock, exitBlock->begin());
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
// author:zly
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
    
     if(lval->isConstant()){
        std::cerr << "Invalid LValue - Constant value" << std::endl;
        throw std::runtime_error("A constant can't be assigned.");
    }
    
    if (!lval->getType()->isPointer()) {
        std::cerr << "Invalid LValue - Type: " << lval->getType()<< ", Kind: " << lval->getKind() << std::endl;
        throw std::runtime_error("LHS must be a variable");
    }

   std::string varName = ctx->lVal()->IDENT()->getText();
    Type *targetType = nullptr;

    // 根据左值类型获取目标类型
    if (lval->getKind() == Value::kGetElementPtr) {
        if (mTables.isArray(varName)) {
            ArrayType* arrayType = mTables.getArrayType(varName);
            targetType = arrayType->getBaseElementType();
        }
        
        // 如果从符号表获取失败，尝试从指令类型推断
        if (!targetType && lval->getType()->isPointer()) {
            auto ptrType = lval->getType()->as<PointerType>();
            if (ptrType) {
                targetType = ptrType->getBaseType();
            }
        }
    }
    else if (lval->getType()->isPointer()) {
        // 普通指针类型：直接获取基类型
        auto ptrType = lval->getType()->as<PointerType>();
        if (ptrType) {
            targetType = ptrType->getBaseType();
        }
        if(targetType&&targetType->isArray()){
            targetType = targetType->as<ArrayType>()->getBaseElementType();
        }
    }

    // 检查是否成功获取目标类型
    if (!targetType) {
        std::cerr << "Failed to determine target type:" << std::endl;
        std::cerr << "  Variable: " << varName << std::endl;
        std::cerr << "  LVal kind: " << lval->getKind() << std::endl;
        std::cerr << "  LVal type: " << lval->getType() << std::endl;
        std::cerr << "  Is array: " << mTables.isArray(varName) << std::endl;
        throw std::runtime_error("Cannot determine target type for assignment");
    }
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
/*
std::any SysYIRGenerator::visitIfStmt(SysYParser::IfStmtContext *ctx)
{
    // 1. 获取当前函数
    auto *func = builder.getBasicBlock()->getParent();
    if (!func) {
        throw SemanticError("If statement outside a function");
    }

    // 2. 生成唯一ID
    static int ifCounter = 0;
    int currentIfID = ifCounter++;

    // 3. 创建基本块但不立即添加到函数中
    auto condBlock = std::make_unique<BasicBlock>("if.cond." + std::to_string(currentIfID));
    auto thenBlock = std::make_unique<BasicBlock>("if.then." + std::to_string(currentIfID));
    auto mergeBlock = std::make_unique<BasicBlock>("if.merge." + std::to_string(currentIfID));
    
    std::unique_ptr<BasicBlock> elseBlock = nullptr;
    if (ctx->stmt().size() > 1) {
        elseBlock = std::make_unique<BasicBlock>("if.else." + std::to_string(currentIfID));
    }

    // 4. 获取裸指针用于后续操作
    BasicBlock *condPtr = condBlock.get();
    BasicBlock *thenPtr = thenBlock.get();
    BasicBlock *mergePtr = mergeBlock.get();
    BasicBlock *elsePtr = elseBlock ? elseBlock.get() : nullptr;

    // 5. 按正确顺序添加基本块到函数中
    func->addBasicBlock(std::move(condBlock));
    
    // 跳转到条件判断块
    builder.createUncondBrInst(condPtr, {});

    // 6. 处理条件判断块
    builder.setPosition(condPtr, condPtr->begin());
    Value *condValue = nullptr;
    try {
        BasicBlock *falseTarget = elsePtr ? elsePtr : mergePtr;
        builder.pushTF(thenPtr, falseTarget);
        condValue = std::any_cast<Value *>(visitCond(ctx->cond()));
        builder.popTF();
    }
    catch (...) {
        throw SemanticError("Invalid condition in if statement");
    }

    BasicBlock *falseTarget = elsePtr ? elsePtr : mergePtr;
    builder.createCondBrInst(condValue, thenPtr, falseTarget, {}, {});

    // 7. 添加并处理then块
    func->addBasicBlock(std::move(thenBlock));
    builder.setPosition(thenPtr, thenPtr->begin());
    ctx->stmt(0)->accept(this);
    
    // 确保then块跳转到merge块
    if (thenPtr->getInstructions().empty() || 
        !thenPtr->getInstructions().back()->isTerminator()) {
        builder.setPosition(thenPtr, thenPtr->end());
        builder.createUncondBrInst(mergePtr, {});
    }

    // 8. 处理else块（如果存在）
    if (elseBlock) {
        func->addBasicBlock(std::move(elseBlock));
        builder.setPosition(elsePtr, elsePtr->begin());
        ctx->stmt(1)->accept(this);
        
        // 确保else块跳转到merge块
        if (elsePtr->getInstructions().empty() || 
            !elsePtr->getInstructions().back()->isTerminator()) {
            builder.setPosition(elsePtr, elsePtr->end());
            builder.createUncondBrInst(mergePtr, {});
        }
    }

    // 9. 最后添加merge块
    func->addBasicBlock(std::move(mergeBlock));
    builder.setPosition(mergePtr, mergePtr->begin());
    return nullptr;
}

*/
bool usedExternalMerge = false;

std::any SysYIRGenerator::visitIfStmt(SysYParser::IfStmtContext *ctx)
{
    std::cout << "=== visitIfStmt DEBUG ===" << std::endl;
    std::cout << "Current merge target: " << 
        (builder.getCurrentMergeTarget() ? 
         builder.getCurrentMergeTarget()->getName() : "nullptr") << std::endl;
    std::cout << "Has merge target: " << builder.hasMergeTarget() << std::endl;
    auto *func = builder.getBasicBlock()->getParent();
    static int ifCounter = 0;
    int currentIfID = ifCounter++;
    
    // 创建基本块
    auto condBlock = std::make_unique<BasicBlock>("if.cond." + std::to_string(currentIfID));
    auto thenBlock = std::make_unique<BasicBlock>("if.then." + std::to_string(currentIfID));
    
    std::unique_ptr<BasicBlock> elseBlock = nullptr;
    if (ctx->stmt().size() > 1) {
        elseBlock = std::make_unique<BasicBlock>("if.else." + std::to_string(currentIfID));
    }

    // 创建本地merge块
    auto mergeBlock = std::make_unique<BasicBlock>("if.merge." + std::to_string(currentIfID));
    BasicBlock *mergePtr = mergeBlock.get();
    
    // 获取有效的merge目标（可能是外层的merge块）
    BasicBlock *effectiveMerge = builder.getEffectiveMergeTarget(mergePtr);
    bool useLocalMerge = (effectiveMerge == mergePtr);

    BasicBlock *condPtr = condBlock.get();
    BasicBlock *thenPtr = thenBlock.get();
    BasicBlock *elsePtr = elseBlock ? elseBlock.get() : nullptr;

    // 处理条件块
    func->addBasicBlock(std::move(condBlock));
    builder.createUncondBrInst(condPtr, {});
    builder.setPosition(condPtr, condPtr->begin());
    
    BasicBlock *falseTarget = elsePtr ? elsePtr : effectiveMerge;
    builder.pushTF(thenPtr, falseTarget);
    Value *condValue = std::any_cast<Value *>(visitCond(ctx->cond()));
    builder.popTF();
    builder.createCondBrInst(condValue, thenPtr, falseTarget, {}, {});

    // 设置merge目标并处理then块
    if (useLocalMerge) {
        builder.pushMergeTarget(mergePtr);
    }
    
    func->addBasicBlock(std::move(thenBlock));
    builder.setPosition(thenPtr, thenPtr->begin());
    ctx->stmt(0)->accept(this);
    


    bool thenNeedsMerge = thenPtr->getInstructions().empty() ||                            
                      !thenPtr->getInstructions().back()->isTerminator();

    // 处理else块
    bool elseNeedsMerge = false;
    if (elseBlock) {
        func->addBasicBlock(std::move(elseBlock));
        builder.setPosition(elsePtr, elsePtr->begin());
        ctx->stmt(1)->accept(this);
        
        elseNeedsMerge = elsePtr->getInstructions().empty() || 
                        !elsePtr->getInstructions().back()->isTerminator();
                       
    } else {
        elseNeedsMerge = true;
    }

    // 清理merge目标栈
    if (useLocalMerge) {
        builder.popMergeTarget();
    }
    // 只有在需要且使用本地merge时才添加merge块
    if ((thenNeedsMerge || elseNeedsMerge||usedExternalMerge) && useLocalMerge) {
        func->addBasicBlock(std::move(mergeBlock));
    }

    // 添加跳转指令
    if (thenNeedsMerge) {
        usedExternalMerge=true;
        builder.setPosition(thenPtr, thenPtr->end());
        builder.createUncondBrInst(effectiveMerge, {});
        
    }
    
    if (elseNeedsMerge && elsePtr) {
        usedExternalMerge=true;
        builder.setPosition(elsePtr, elsePtr->end());
        builder.createUncondBrInst(effectiveMerge, {});
        
    }
    //正确设置builder位置
    builder.setPosition(mergePtr, mergePtr->begin());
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
    if (!func) {
        // 如果当前基本块不属于任何函数，报错并退出
        cerr << "Error: While statement outside a function." << endl;
        exit(EXIT_FAILURE);
    }

    // 生成唯一ID用于嵌套循环
    static int whileCounter = 0;
    int currentWhileID = whileCounter++;

    // 创建基本块（先创建，后插入）
    auto condBlock = std::make_unique<BasicBlock>("while.cond." + std::to_string(currentWhileID));
    auto bodyBlock = std::make_unique<BasicBlock>("while.body." + std::to_string(currentWhileID));
    auto exitBlock = std::make_unique<BasicBlock>("while.exit." + std::to_string(currentWhileID));

    // 获取指针（在move之前）
    BasicBlock *condPtr = condBlock.get();
    BasicBlock *bodyPtr = bodyBlock.get();
    BasicBlock *exitPtr = exitBlock.get();

    // 跳转到条件判断块
    builder.createUncondBrInst(condPtr, {});

    // 按顺序插入基本块到函数中
    func->addBasicBlock(std::move(condBlock));
    func->addBasicBlock(std::move(bodyBlock));
    func->addBasicBlock(std::move(exitBlock));

    // 处理条件判断块
    builder.setPosition(condPtr, condPtr->begin());
    builder.pushTF(bodyPtr, exitPtr); // 设置break/continue目标

    // 获取条件值（已经是i1类型）
    Value *condValue = std::any_cast<Value *>(visitCond(ctx->cond()));
    builder.popTF();

    // 直接使用比较结果跳转
    builder.createCondBrInst(condValue, bodyPtr, exitPtr, {}, {});

    // 处理循环体
    builder.setPosition(bodyPtr, bodyPtr->begin());
    ctx->stmt()->accept(this);

    // 检查循环体是否以终止指令结束
    bool isTerminated = !bodyPtr->getInstructions().empty() && 
                       bodyPtr->getInstructions().back()->isTerminator();

    // 如果循环体没有终止指令，跳回条件判断块
    if (!isTerminated) {
        builder.createUncondBrInst(condPtr, {});
    }

    // 设置退出块位置
    builder.setPosition(exitPtr, exitPtr->begin());

    return nullptr;
}

}