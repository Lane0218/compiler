#include "SysYIRGenerator.h"
using namespace std;
#include <cxxabi.h>
#include "utils/Debug.h"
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
std::any SysYIRGenerator::visitCompUnit(SysYParser::CompUnitContext *ctx)
{
    DEBUG_INFO_CAT(Utils::DebugCategory::IR_GEN, "===== ENTER visitCompUnit =====");

    // 进入全局作用域
    SymbolTable::GlobalScope scope(mTables);
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Global scope entered. SymbolTable address: " + std::to_string(reinterpret_cast<uintptr_t>(&mTables)));

    // ===== 新增：注册运行时库函数 =====
    addPredefinedFunctions();

    try
    {
        // 处理全局声明
        DEBUG_INFO_CAT(Utils::DebugCategory::IR_GEN, "Processing " + std::to_string(ctx->decl().size()) + " global declarations...");
        for (auto decl : ctx->decl())
        {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "--- Processing declaration ---");
            auto result = visitDecl(decl);

            if (!result.has_value())
            {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "decl returned empty value");
                continue;
            }

            try
            {
                auto values = std::any_cast<std::vector<Value *>>(result);
                DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Decl added " + std::to_string(values.size()) + " globals:");
                for (auto *val : values)
                {
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                                   "  " + val->getName() + " at " + std::to_string(reinterpret_cast<uintptr_t>(val)));
                }
            }
            catch (const std::bad_any_cast &e)
            {
                DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "Invalid decl return type: " + std::string(e.what()));
            }
        }

        // 处理函数定义
        DEBUG_INFO_CAT(Utils::DebugCategory::IR_GEN, "Processing " + std::to_string(ctx->funcDef().size()) + " functions...");
        for (auto funcDef : ctx->funcDef())
        {
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "--- Processing function: " + funcDef->IDENT()->getText() + " ---");
            visitFuncDef(funcDef); // 函数定义的返回值通常可忽略
        }
    }
    catch (const std::exception &e)
    {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "CRASH in visitCompUnit: " + std::string(e.what()));
        throw; // 重新抛出以便外部捕获
    }

    DEBUG_INFO_CAT(Utils::DebugCategory::IR_GEN, "===== EXIT visitCompUnit =====");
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
std::any SysYIRGenerator::visitFuncDef(SysYParser::FuncDefContext *ctx) {
    assert(module && "Error: module is not initialized.");
    const auto funcName = ctx->IDENT()->getText();
    Function *func = module->getFunction(funcName);
    std::vector<Type *> paramTypes;

    // 1. 创建或获取函数
    if (!func) {
        if (ctx->funcFParams())
            paramTypes = std::any_cast<std::vector<Type *>>(visitFuncFParams(ctx->funcFParams()));
        const auto retType = std::any_cast<Type *>(visitFuncType(ctx->funcType()));
        const auto functionType = Type::getFunctionType(retType, paramTypes);
        func = module->createFunction(funcName, functionType);
    }

    if (!ctx->block())
        return func;

    // 2. 创建新的作用域
    SymbolTable::LocalScope scope(mTables);
    auto entryBlock = func->getEntryBlock();
    builder.setPosition(entryBlock, entryBlock->begin());

    // 3. 处理函数参数
    if (ctx->funcFParams()) {
        auto params = ctx->funcFParams()->funcFParam();
        assert(params.size() == paramTypes.size());

        for (size_t i = 0; i < paramTypes.size(); ++i) {
            auto paramType = paramTypes[i];//比如：对于参数 int a[][5]是 int(*)[5]
            auto paramName = params[i]->IDENT()->getText();
            auto paramValue = entryBlock->createArgument(paramType, paramName);

            bool isArray = !params[i]->LBRACK().empty();
            if (isArray) {
                // 数组参数处理
                auto baseType = std::any_cast<Type *>(visitBType(params[i]->bType()));
                std::vector<size_t> dims;
                //第一维空缺了
                dims.push_back(0);
                for (auto exp : params[i]->exp()) {
                    Value *val = std::any_cast<Value *>(exp->accept(this));
                    auto *constVal = dynamic_cast<ConstantValue *>(val);
                    if (!constVal)
                        throw SemanticError("Array parameter dimension must be a constant expression.");
                    dims.push_back(constVal->getInt());
                }
                //arrayType是真实的Type,对于参数int a[][5],Type被设置为int a[0][5]，方便形参的使用。
                ArrayType* arrayType = ArrayType::get(baseType, dims);
                Type* paramPtrType = Type::getPointerType(paramType);  // int(**)[5]
                //auto paramAlloca = builder.createAllocaInst(paramPtrType, {}, paramName + ".addr");
                //builder.createStoreInst(paramValue, paramAlloca);
                mTables.insert(paramName, paramValue,  arrayType ,true);//int (*)[5]
                
            } else {
                // 普通参数：创建 alloca 并存储参数值
                Type *pointerType = Type::getPointerType(paramType);
                auto paramAlloca = builder.createAllocaInst(pointerType, {}, paramName + ".addr");
                builder.createStoreInst(paramValue, paramAlloca);
                mTables.insert(paramName, paramAlloca, paramType,true);
            }
        }
    }

    // 4. 访问函数体
    builder.setPosition(entryBlock, entryBlock->end());
    visitBlock(ctx->block());

    BasicBlock * lastBB=builder.getBasicBlock();
    if (lastBB->getInstructions().empty() || !lastBB->getInstructions().back()->isTerminator()) {
        if (func->getReturnType()->isVoid()) {
            // void 函数自动添加 ret void
            builder.createReturnInst(nullptr,lastBB);
        } else {
            if(funcName=="main"){
                int zero=0;
                float fzero=0;
                if(func->getReturnType()->isI32())
                    builder.createReturnInst(ConstantValue::get(zero),lastBB);
                if(func->getReturnType()->isFloat())
                    builder.createReturnInst(ConstantValue::get(fzero),lastBB);
            }
            // 非void函数,且非main函数缺少return语句，这是错误
            throw SemanticError("Non-void function '" + func->getName() + 
                                "' must end with a return statement");
        }
    
    }
    
    return func;
}

// 辅助函数：收集局部变量声明
void SysYIRGenerator::collectLocalVars(SysYParser::BlockContext *ctx, 
                                     std::vector<std::pair<std::string, Type*>>& localVars) {
    if (!ctx) return;

    // 遍历块中的所有项目
    for (auto blockItem : ctx->blockItem()) {
        if (auto decl = blockItem->decl()) {
            if (auto varDecl = decl->varDecl()) {
                auto type = std::any_cast<Type*>(visitBType(varDecl->bType()));
                for (auto def : varDecl->varDef()) {
                    localVars.emplace_back(def->IDENT()->getText(), type);
                }
            }
        }
        // 递归处理嵌套块
        if (auto stmt = blockItem->stmt()) {
            if (auto blockStmt = stmt->blockStmt()) {
                if (auto block = blockStmt->block()) {
                    collectLocalVars(block, localVars);
                }
            }
        }
    }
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
        return Type::getI32Type();
    }
    else if (ctx->FLOAT())
    {
        return Type::getFloatType();
    }
    DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "invalid function type: " + ctx->getText());
    assert(false && "invalid return type");
    return Type::getVoidType(); // 返回一个有效的类型而不是 nullptr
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
        return Type::getI32Type();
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
 * @brief 访问函数实际参数列表节点，生成对应的 LLVM IR 类型
 * @param ctx 函数实参列表的语法树节点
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
        auto result = exp->accept(this); //这里面已经查了符号表了，返回的是正确的东西，是Value*

        if (result.has_value() && result.type() == typeid(Value *))
        {
            Value *paramValue = std::any_cast<Value *>(result);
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
 * @brief 访问函数形式参数列表节点，生成对应的 LLVM IR 类型
 * @param ctx 函数参数列表的语法树节点
 * @return 返回对应的 LLVM IR 类型:
 *         - 参数类型列表
 * @author zly
 */
//funcFParam: bType IDENT ('[' ']' ('[' exp ']')*)?;
std::any SysYIRGenerator::visitFuncFParams(SysYParser::FuncFParamsContext *ctx)
{
    std::vector<Type *> paramTypes;

    for (auto param : ctx->funcFParam())
    {
        bool isArray = !param->LBRACK().empty();
        auto baseType = std::any_cast<Type *>(visitBType(param->bType()));
        std::string paramName = param->IDENT()->getText();

        if (!baseType)
            throw SemanticError("Base type is null for param " + paramName);

        Type* finalType = baseType;

        if(isArray){
            // 通过LBRACK的数量确定数组维数  
            int numDimensions = param->LBRACK().size();
            auto expList = param->exp();
            
            std::vector<size_t> dims;
            dims.push_back(0);  
            // 处理每个维度的大小表达式
            for (int i = 0; i < numDimensions; i++) {
                if (i < expList.size() && expList[i]) {
                    // 有表达式，计算维度大小
                    Value* index = std::any_cast<Value*>(expList[i]->accept(this));
                    if (auto constVal = dynamic_cast<ConstantValue*>(index)) {
                        dims.push_back(constVal->getInt());
                    } else {
                        throw SemanticError("Array dimension must be a constant expression");
                    }
                } 
            }
            // 函数参数中的数组退化规则
            if (numDimensions == 1) {
                // 一维数组：int a[] 或 int a[10] -> int*
                finalType = Type::getPointerType(baseType);
            } else {
                // 多维数组：int a[][5] 或 int a[10][5] -> int (*)[5]
                // 验证除第一维外的其他维度都必须指定大小
                for (int i = 1; i < numDimensions; i++) {
                    if (dims[i] == 0) {
                        throw SemanticError("Array parameter dimension " + std::to_string(i+1) + 
                                          " must be specified for parameter " + paramName);
                    }
                }
            
                // 构造指向子数组的指针类型
                // 去掉第一维，剩下的维度构成指针指向的数组类型
                std::vector<size_t> remainingDims(dims.begin() + 1, dims.end());
                Type* elementArrayType = Type::getArrayType(baseType, remainingDims);
                finalType = Type::getPointerType(elementArrayType);
            }
        }

        paramTypes.push_back(finalType);
    }

    return std::any(paramTypes);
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
    auto funcName = ctx->IDENT()->getText();
    auto location = getLocationInfo(ctx);
    std::vector<Value *> paramValues;

    // 特别关注starttime和stoptime函数调用,并重命名
    if (funcName == "starttime" || funcName == "stoptime") {
        DEBUG_INFO_CAT(Utils::DebugCategory::IR_GEN,
                      "转换 " + funcName + "() 调用，位置：第" + std::to_string(location.line) +
                      "行，第" + std::to_string(location.charPosition) + "列");
        funcName = "_sysy_" + funcName;
        // 将行号作为参数
        paramValues.push_back(ConstantValue::get(static_cast<int>(location.line)));
    } else {
        auto funcRParams = ctx->funcRParams();
        if (funcRParams) {
            paramValues = std::any_cast<std::vector<Value *>>(visitFuncRParams(funcRParams));
        }
    }
    
    auto func = module->getFunction(funcName);
    if (!func)
    {
        cerr << "Error: Function " << funcName << " is called before defined." << endl;
        exit(EXIT_FAILURE);
    }

    auto paramTypes = func->getParamTypes();

    if (paramValues.size() != paramTypes.size())
    {
        cerr << "Error: Parameter number mismatch in function call to '" << funcName << "'. Expected " << paramTypes.size() << ", got " << paramValues.size() << endl;
        exit(EXIT_FAILURE);
    }
    
    for (size_t i = 0; i < paramValues.size(); i++)
    {
        auto arg = paramValues[i];
        auto it = paramTypes.begin();
        std::advance(it, i);
        auto expectedType = *it;
        auto actualType=arg->getType();
        if (!expectedType->isPointer() && actualType->isPointer()) {
            arg = builder.createLoadInst(arg);
        }
        arg = tryAutoCast(arg, expectedType);
        paramValues[i] = arg;
    }

    CallInst *callInst = builder.createCallInst(func, paramValues);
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
    // 先检查类型是否完全相同 - 修复：使用getKind()比较而不是指针比较
    if (from->getType()->getKind() == to->getKind()&&(to->isI1() || to->isI32() || to->isFloat())) {
        // 对于基本类型（i1, i32, float），如果kind相同就直接返回
            return from;
    }
    
    // 数组退化逻辑
    if (from->getType()->isPointer() && to->isPointer()) {
        auto fromElemType = static_cast<PointerType*>(from->getType())->getBaseType();
        auto toElemType = static_cast<PointerType*>(to)->getBaseType();
        
        // 只处理标准的数组退化：[n x T]* -> T*
        if (fromElemType->isArray()) {
            auto fromArrayType = static_cast<ArrayType*>(fromElemType);
            if(toElemType->isArray()){
                auto toArrayType = static_cast<ArrayType*>(toElemType);
                if(fromArrayType->getdims().size()==17||fromArrayType->getdims().size()==18){
                    std::string fromDims = "[";
                    for (size_t i = 0; i < fromArrayType->getdims().size(); ++i) {
                        fromDims += std::to_string(fromArrayType->getdims()[i]);
                        if (i + 1 != fromArrayType->getdims().size()) fromDims += ", ";
                    }
                    fromDims += "]";

                    std::string toDims = "[";
                    for (size_t i = 0; i < toArrayType->getdims().size(); ++i) {
                        toDims += std::to_string(toArrayType->getdims()[i]);
                        if (i + 1 != toArrayType->getdims().size()) toDims += ", ";
                    }
                    toDims += "]";

                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                                   "  fromArray dims: " + fromDims + "  toArray dims: " + toDims);
                }
                if(fromArrayType->equals(toArrayType)){
                    return from;
                }
                //from 是arrayType {0,0,0}, to 是 arrayType {0,0}
                if (static_cast<ArrayType*>(fromArrayType->getElementType())->equals(toArrayType)) {
                    std::vector<Value*> indices = {
                        ConstantValue::get(0),
                        ConstantValue::get(0)   // 获取第一个元素的地址
                    };
                    return builder.createGetElementPtrInst(to, from, indices);
                }
            }
            else{
                // 检查是否是直接的一层退化
                //如果toElemType是 baseType(int,float等)
                if (fromArrayType->getElementType()->getKind() == toElemType->getKind()) {
                    std::vector<Value*> indices = {
                        ConstantValue::get(0),
                        ConstantValue::get(0)   // 获取第一个元素的地址
                    };
                    return builder.createGetElementPtrInst(to, from, indices);
                }
            }   
        }
        // 如果指针指向的类型也相同，直接返回
        if (fromElemType->getKind() == toElemType->getKind()) {
            return from;
        }
    }

    // 数值类型转换
    if (from->getType()->isFloat() && to->isI32())
        return builder.createFtoIInst(from);
    if (from->getType()->isI32() && to->isFloat())
        return builder.createItoFInst(from);
    
    if (from->getType()->isI1()) {
        if (to->isI32()) {
            if (auto constVal = dynamic_cast<ConstantValue*>(from)) {
                return ConstantValue::get(constVal->getBool() ? 1 : 0);
            }
            // 非常量，使用 zext 指令转换 i1 -> i32
            return builder.createZextInst(from, Type::getI32Type());
        }
        else if (to->isFloat()) {
            if (auto constVal = dynamic_cast<ConstantValue*>(from)) {
                return ConstantValue::get(constVal->getBool() ? 1.0f : 0.0f);
            }
            // 先 zext i1 -> i32, 再 i2f
            Value* i32Val = builder.createZextInst(from, Type::getI32Type());
            return builder.createItoFInst(i32Val);
        }
    }

    if (to->isI1()) {
        // 如果是常量值，直接创建 i1 类型的常量
        if (auto constVal = dynamic_cast<ConstantValue*>(from)) {
            bool boolVal = false;
            if (constVal->getType()->isI32()) {
                boolVal = constVal->getInt() != 0;
            } else if (constVal->getType()->isFloat()) {
                boolVal = constVal->getFloat() != 0.0f;
            }
            return ConstantValue::get(boolVal);
        }
        // 对于非常量值，创建比较指令
        if (from->getType()->isI32()) {
            ConstantValue* zero = ConstantValue::get(0);
            Value* zerov = static_cast<Value*>(zero);
            BinaryInst* cmpne = builder.createICmpNEInst(from, zerov);
            return static_cast<Value*>(cmpne);
        } else if (from->getType()->isFloat()) {
            ConstantValue* zero = ConstantValue::get(0.0f);
            Value* zerov = static_cast<Value*>(zero);
            BinaryInst* cmpne = builder.createFCmpNEInst(from, zerov);
            return static_cast<Value*>(cmpne);
        }
    }
    
    return nullptr; // 无法转换，返回nullptr而不是抛异常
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
// 简单版本（修正了原始问题）
std::any SysYIRGenerator::visitBlock(SysYParser::BlockContext *ctx) {
    SymbolTable::BlockScope scope(mTables);
    
    Function *func = builder.getBasicBlock()->getParent();
    if (!func) {
        throw SemanticError("Block outside a function");
    }
    
    BasicBlock *curBlock = builder.getBasicBlock();
    
    for (auto blockItem : ctx->blockItem()) {
        if (!curBlock) break;
        
        // 安全检查终结符
        const auto &instructions = curBlock->getInstructions();
        if (!instructions.empty() && instructions.back()->isTerminator()) {
            break;
        }
        
        builder.setPosition(curBlock, curBlock->end());
        visitBlockItem(blockItem);
        curBlock = builder.getBasicBlock();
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



void SysYIRGenerator::printUseRelations(Value* value) {
    if (!value) {
        DEBUG_ERROR_CAT(Utils::DebugCategory::IR_GEN, "[ERROR] Null value pointer!");
        return;
    }

    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                   "\n=== Use Relations for " + (value->hasName() ? value->getName() : "unnamed") + " ===");
    
    // 检查类型是否有效
    auto kind = value->getKind();
    
    // 添加指令类型的可读性输出
    std::string kindStr;
    switch(kind) {
        case Value::kAdd: kindStr = "Add"; break;
        case Value::kSub: kindStr = "Sub"; break;
        case Value::kMul: kindStr = "Mul"; break;
        case Value::kDiv: kindStr = "Div"; break;
        case Value::kRem: kindStr = "Rem"; break;
        case Value::kAlloca: kindStr = "Alloca"; break;
        case Value::kLoad: kindStr = "Load"; break;
        case Value::kStore: kindStr = "Store"; break;
        case Value::kConstant: kindStr = "Constant"; break;
        case Value::kGlobal: kindStr = "Global"; break;
        case Value::kGetElementPtr: kindStr = "GetElementPtr"; break;
        case Value::kPhi: kindStr = "Phi"; break;
        default: kindStr = "Unknown";
    }
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Value type: " + kindStr + " (" + std::to_string(kind) + ")");

    // 打印所有使用点
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "Uses:");

    // 获取 uses 列表的副本
    const auto& uses = value->getUses();
    if (uses.empty()) {
        DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "  No uses found");
    } else {
        for (const auto& use : uses) {
            if (!use) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "  [WARNING] Null use found!");
                continue;
            }

            auto user = use->getUser();
            if (!user) {
                DEBUG_WARN_CAT(Utils::DebugCategory::IR_GEN, "  [WARNING] Null user found!");
                continue;
            }
            
            // 同样为用户的类型添加可读性输出
            auto userKind = user->getKind();
            std::string userKindStr;
            switch(userKind) {
                case Value::kAdd: userKindStr = "Add"; break;
                case Value::kSub: userKindStr = "Sub"; break;
                case Value::kMul: userKindStr = "Mul"; break;
                case Value::kDiv: userKindStr = "Div"; break;
                case Value::kRem: userKindStr = "Rem"; break;
                case Value::kAlloca: userKindStr = "Alloca"; break;
                case Value::kLoad: userKindStr = "Load"; break;
                case Value::kStore: userKindStr = "Store"; break;
                case Value::kConstant: userKindStr = "Constant"; break;
                case Value::kGlobal: userKindStr = "Global"; break;
                case Value::kGetElementPtr: userKindStr = "GetElementPtr"; break;
                case Value::kPhi: userKindStr = "Phi"; break;
                default: userKindStr = "Unknown";
            }
            
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN,
                           "  - User: " + (user->hasName() ? user->getName() : "unnamed") +
                           " (Type: " + userKindStr + ")");
            DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "    Index: " + std::to_string(use->getIndex()));

            // 安全地打印指令信息
            if (userKind >= Value::kFirstInst && userKind <= Value::kLastInst) {
                if (auto inst = dynamic_cast<Instruction*>(user)) {
                    std::ostringstream oss;
                    inst->print(oss);
                    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "    Instruction: " + oss.str());
                }
            }
        }
    }
    
    DEBUG_DEBUG_CAT(Utils::DebugCategory::IR_GEN, "=== End of Use Relations ===");
}

// 工具函数：获取语法节点的位置信息
SysYIRGenerator::LocationInfo SysYIRGenerator::getLocationInfo(antlr4::ParserRuleContext* ctx) {
    LocationInfo info = {0, 0, 0, 0, ""};
    
    if (!ctx) return info;
    
    auto* startToken = ctx->getStart();
    auto* stopToken = ctx->getStop();
    
    if (startToken) {
        info.line = startToken->getLine();
        info.charPosition = startToken->getCharPositionInLine();
        info.startIndex = startToken->getStartIndex();
        info.text = startToken->getText();
    }
    
    if (stopToken) {
        info.stopIndex = stopToken->getStopIndex();
    }
    
    return info;
}

} // namespace sysy