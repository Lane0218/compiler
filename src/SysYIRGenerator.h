/*#pragma once

#include "Error.h"

#include "IR.h"
#include "IRBuilder.h"
#include "SymbolTable.h"
#include "SysYBaseVisitor.h"
#include "SysYParser.h"
#include <any>*/
#include <memory>

//#pragma once
#include "../build/src/SysYBaseVisitor.h"
#include "../build/src/SysYParser.h"
#include "../build/src/SysYVisitor.h"
#include "Error.h"
#include "IR.h"
#include "IRBuilder.h"
#include "SymbolTable.h"
#include <any>
#include <memory>
#pragma once
using namespace std;

namespace sysy
{

class SysYIRGenerator : public SysYBaseVisitor
{
private:
    std::unique_ptr<Module> module;
    IRBuilder               builder;
    SymbolTable             mTables;

    // 创建局部数组
    Value *createLocalArray(Type *type, const std::vector<Value *> &elements);

    Value *ensureValue(std::any &result);
    Value *getLoadedValue(std::any &result);

public:
    // std::vector<Type*> currentCallArgTypes;

    SysYIRGenerator() = default;

public:
    Module *get() const
    {
        return module.get();
    }

public:
    std::any visitModule(SysYParser::ModuleContext *ctx) override;
    std::any visitCompUnit(SysYParser::CompUnitContext *ctx) override;

public: // Decl
    std::any visitDecl(SysYParser::DeclContext *ctx) override;
    std::any processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator);
    std::any processVarDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst);
    std::any processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator);
    std::any processConstDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst);
    std::any processArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst,
        const std::vector<Value *> &dims);
    std::any processConstArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst,
        const std::vector<Value *> &dims);
    std::any visitGlobalDecl(SysYParser::DeclContext *ctx);
    std::any visitLocalDecl(SysYParser::DeclContext *ctx);

public:
    // FuncDef
    std::any visitFuncDef(SysYParser::FuncDefContext *ctx) override;
    std::any visitFuncType(SysYParser::FuncTypeContext *ctx) override;
    std::any visitFuncFParams(SysYParser::FuncFParamsContext *ctx) override;
    std::any visitFuncRParams(SysYParser::FuncRParamsContext *ctx) override;
    std::any visitCall(SysYParser::CallContext *ctx) override;
    Value   *tryAutoCast(Value *from, Type *to);
    std::any visitBType(SysYParser::BTypeContext *ctx) override;
    std::any visitBlock(SysYParser::BlockContext *ctx) override;
    std::any visitBlockItem(SysYParser::BlockItemContext *ctx) override;
    std::any visitReturnStmt(SysYParser::ReturnStmtContext *ctx) override;

    // Exp
    std::any visitExp(SysYParser::ExpContext *ctx) override;
    std::any visitAddExp(SysYParser::AddExpContext *ctx) override;
    std::any visitCond(SysYParser::CondContext *ctx) override;
    std::any visitLOrExp(SysYParser::LOrExpContext *ctx) override;
    std::any visitLVal(SysYParser::LValContext *ctx) override;
    std::any visitPrimaryExp(SysYParser::PrimaryExpContext *ctx) override;
    std::any visitNumber(SysYParser::NumberContext *ctx) override;
    std::any visitUnaryExp(SysYParser::UnaryExpContext *ctx) override;
    std::any visitMulExp(SysYParser::MulExpContext *ctx) override;
    std::any visitRelExp(SysYParser::RelExpContext *ctx) override;
    std::any visitEqExp(SysYParser::EqExpContext *ctx) override;
    std::any visitLAndExp(SysYParser::LAndExpContext *ctx) override;
    std::any visitConstExp(SysYParser::ConstExpContext *ctx) override;
<<<<<<< HEAD
    // std::any visitString(SysYParser::StringContext *ctx) override;
    // std::string parseEscapedString(const std::string &raw);
    // Stmt
    std::any visitAssignStmt(SysYParser::AssignStmtContext *ctx) override;
    // std::any visitBreakStmt(SysYParser::BreakStmtContext *ctx) override;
    // std::any visitContinueStmt(SysYParser::ContinueStmtContext *ctx) override;
    std::any visitWhileStmt(SysYParser::WhileStmtContext *ctx) override;
=======
    //std::any visitString(SysYParser::StringContext *ctx) override;
    //std::string parseEscapedString(const std::string &raw);
    //Stmt
    
    std::any visitAssignStmt(SysYParser::AssignStmtContext *ctx) override; 
    std::any visitIfStmt(SysYParser::IfStmtContext *ctx) override;
    //std::any visitBreakStmt(SysYParser::BreakStmtContext *ctx) override; 
    //std::any visitContinueStmt(SysYParser::ContinueStmtContext *ctx) override;
>>>>>>> b72323f5be524ad6b9cf35fc48825d91ffbbe674
};

} // namespace sysy