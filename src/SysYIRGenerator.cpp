#include "IR.h"
#include "SymbolTable.h"
#include <any>
#include <memory>
using namespace std;
#include "SysYParser.h"
#include "SysYBaseVisitor.h"
#include "SysYLexer.h"

namespace sysy {

std::any SysYIRGenerator::visitModule(SysYParser::ModuleContext *ctx) {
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

//zyjTODO: DECL
/**
 * @brief 访问声明语句节点
 * @param ctx 声明语句的语法树节点
 * @return 返回访问结果
 * 
 * 根据当前作用域判断是全局声明还是局部声明:
 * - 如果是全局作用域,调用 visitGlobalDecl 处理全局声明
 * - 如果是局部作用域,调用 visitLocalDecl 处理局部声明
 */
std::any SysYIRGenerator::visitDecl(SysYParser::DeclContext *ctx) {
  if(mTables.isGlobalScope()) //如果是全局作用域
  {
    return visitGlobalDecl(ctx);
  }
  else{
    return visitLocalDecl(ctx);
  }
}

/**
 * @brief 处理变量初始化,支持标量和数组的初始化
 * @param ctx SysYParser的InitVal上下文指针
 * @param type 变量的类型
 * @param generator SysYIR生成器指针
 * @return std::any 返回初始化后的Value*值
 *
 * 该函数根据上下文处理变量的初始化:
 * - 对于标量变量,直接返回表达式的值
 * - 对于数组变量,递归处理每个元素的初始化,并创建数组初始化器
 */
std::any SysYIRGenerator::processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator)
{
  auto acceptFunc = [generator](SysYParser::ExpContext *expCtx)
  {
    return expCtx->accept(generator);
  };
  if (ctx->exp()) { // 标量初始化
      return any_cast<Value*>(acceptFunc(ctx->exp())); // 使用 lambda
  } 
  else { 
    // 数组初始化
      /*td::vector<Value*> elements;
      for (auto initVal : ctx->initVal()) {
        elements.push_back(any_cast<Value*>(processVarInit(initVal, type, generator))); // 递归调用
      }
      return module->createArrayInitializer(elements);*/
      return ctx->ASSIGN() ? any_cast<Value *>(dims[0])
                                     : nullptr;
  }
}
 
std::any SysYIRGenerator:: processVarDef(SysYParser::BTypeContext* btype, const std::string& name,
  SysYParser::InitValContext* initVal, bool isConst) {
// 获取基本类型
  Type* baseType = any_cast<Type*>(visitBType(btype));
  Type* pointerType = Type::getPointerType(baseType);

  // 处理初始化值
  std::any init = nullptr;
  if (initVal) {
    init = processVarInit(initVal, baseType);
  }

  // 创建全局变量
  GlobalValue* globalVar = module->createGlobalValue(
  name, 
  baseType,
  init,
  isConst
  );

  // 插入符号表
  symbolTable.insert(name, globalVar);
  return globalVar;
}

std::any SysYIRGenerator:: processConstDef(SysYParser::BTypeContext* btype, const std::string& name,
  SysYParser::ConstInitValContext* initVal, bool isConst) {
  // 获取基本类型
  Type* baseType = any_cast<Type*>(visitBType(btype));
  Type* pointerType = Type::getPointerType(baseType);

  // 处理初始化值
  Value* init = nullptr;
  if (initVal) {
  init = any_cast<Value*>(processConstInit(initVal, baseType));
  }

  // 创建全局常量
  GlobalValue* globalVar = module->createGlobalValue(
  name, 
  baseType,
  init,
  isConst
  );

  // 插入符号表
    symbolTable.insert(name, globalVar);
  return globalVar;
}

std::any SysYIRGenerator::visitGlobalDecl(SysYParser::DeclContext *ctx) {
  bool isConst ;
  auto type = Type::getPointerType(any_cast<Type*>(visit(ctx)));
  std::vector<Value *> vs;
  SysYParser::BTypeContext* btype = nullptr;
  std::vector<SysYParser::VarDefContext*> varDefs;
  
  // 确定声明类型（ConstDecl或VarDecl）
  if (auto constDecl = ctx->constDecl()) {
    isConst = true;
    btype = constDecl->bType();
    for (auto constDef : constDecl->constDef()) {
        // 处理常量定义
        auto name = constDef->IDENT()->getText();
        auto initVal = constDef->constInitVal();
        vs.push_back(processConstDef(btype, name, initVal, isConst));
    }
    } else if (auto varDecl = ctx->varDecl()) {
    btype = varDecl->bType();
    for (auto varDef : varDecl->varDef()) {
        varDefs.push_back(varDef);
    }
}

}

std::any SysYIRGenerator::visitLocalDecl(SysYParser::DeclContext *ctx) {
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
  //收集函数信息（名称、参数类型）
  const auto funcName = ctx->ID()->getText();
  //处理函数签名
  Function* func= module->getFunction(funcName);
  if (!func ){
    //收集参数类型信息
    vector<Type*> paramTypes;
    if(ctx->funcFParams()){
      paramTypes = visit(ctx->funcFParams());
    }
    //收集返回类型信息
    const auto retType = any_cast<Type*>(visit(ctx->funcType()));
    //创建函数类型
    const auto FunctionType = Type::getFunctionType(retType, paramTypes);
    //创建新函数
    func = module->createFunction(funcName, FunctionType);
    mTables.insert(funcName, func);
    //符号表
    SymbolTable::LocalScope scope(mTables);
    //把函数的参数插入到局部符号表中
    for(size_t i = 0; i < paramTypes.size(); ++i){
      mTables.insert(ctx->funcFParams()->funcFParam()[i]->IDENT()->getText(), paramTypes[i]);
    }
    if(not ctx->blockStmt())
      return func;
    //访问函数体
    visitBlock(ctx->blockStmt());
    //设置函数出口块
    func->addBasicBlock("exit");

    }
  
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
    return Type::getIntType;
  }
  else if (ctx->FLOAT())
  {
    return Type::getFloatType();
  }
  std::cerr << "invalid function type: " << ctx->getText() << std::endl;
  assert(false && "invalid return type");
}

std::any SysYIRGenerator::visitFuncFParams(SysYParser::FuncFParamsContext *ctx) {
  vector<Type*> paramTypes;
  auto params = ctx->funcFParams()->funcFParam();
  //遍历参数
  for (auto param : params) {
    bool isArray = not param->LBRACKET().empty();
    //获取参数类型，和名称
    auto base_type = any_cast_Type(visit(param->btype()));
    auto paramName = param->IDENT()->getText();
    
    if (!isArray) {
      paramTypes.push_back(base_type);
      continue;
    }
    //处理数组参数:TODO
  }
  return paramTypes;
}

std::any SysYIRGenerator::visitFuncRParams(SysYParser::FuncRParamsContext *ctx) {
  return visitChildren(ctx);
}

std::any SysYIRGenerator::visitBlock(SysYParser::BlockContext *ctx) {
  return visitChildren(ctx);
}

std::any SysYIRGenerator::visitBlockItem(SysYParser::BlockItemContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitStmt(SysYParser::StmtContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitExp(SysYParser::ExpContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitCond(SysYParser::CondContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitLVal(SysYParser::LValContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitPrimaryExp(SysYParser::PrimaryExpContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitNumber(SysYParser::NumberContext *ctx) {
  return visitChildren(ctx);
}
std::any SysYIRGenerator::visitString(SysYParser::StringContext *ctx) {
  return visitChildren(ctx);
}

} // namespace sysy