#pragma once

#include "IR.h"
#include "IRBuilder.h"
#include "SysYBaseVisitor.h"
#include "SysYParser.h"
#include <memory>

namespace sysy {

class SysYIRGenerator : public SysYBaseVisitor {
private:
  std::unique_ptr<Module> module;
  IRBuilder builder;
  SymbolTable mTables;
public:
  SysYIRGenerator() = default;

public:
  Module *get() const { return module.get(); }

public:
  std::any visitModule(SysYParser::ModuleContext *ctx) override;
  std::any visitFuncRParams(SysYParser::FuncRParamsContext *ctx) override;
  std::any visitNumber(SysYParser::NumberContext *ctx) override;
  std::any visitString(SysYParser::StringContext *ctx) override;

    //  add
  virtual std::any visitCompUnit(SysYParser::CompUnitContext *ctx) override;
  virtual std::any visitDecl(SysYParser::DeclContext *ctx) override;

  std::any visitGlobalDecl(SysYParser::DeclContext *ctx);
  std::any visitLocalDecl(SysYParser::DeclContext *ctx);
  std::any visitConstDecl(SysYParser::DeclContext *ctx);
  std::any visitVarDecl(SysYParser::DeclContext *ctx);
  std::any processVarInit(SysYParser::InitValContext* ctx, Type* type, SysYIRGenerator* generator);
  std::any processConstInit(SysYParser::ConstInitValContext* ctx, Type* type, SysYIRGenerator* generator);
  std::any processVarDef(SysYParser::BTypeContext* btype, const std::string& name,
    SysYParser::InitValContext* initVal, bool isConst);
  std::any processConstDef(SysYParser::BTypeContext* btype, const std::string& name,
    SysYParser::ConstInitValContext* initVal, bool isConst);

  virtual std::any visitFuncDef(SysYParser::FuncDefContext *ctx)override;
  virtual std::any visitFuncType(SysYParser::FuncTypeContext *ctx)override;
  virtual std::any visitFuncFParams(SysYParser::FuncFParamsContext *ctx)override;
  //virtual std::any visitFuncRParam(SysYParser::FuncRParamsContext *ctx)override;
  virtual std::any visitBlock(SysYParser::BlockContext *ctx)override;
  virtual std::any visitBlockItem(SysYParser::BlockItemContext *ctx)override;
  virtual std::any visitStmt(SysYParser::StmtContext *ctx)override;
  virtual std::any visitExp(SysYParser::ExpContext *ctx)override;
  virtual std::any visitCond(SysYParser::CondContext *ctx)override;
  virtual std::any visitLVal(SysYParser::LValContext *ctx)override;
  virtual std::any visitPrimaryExp(SysYParser::PrimaryExpContext *ctx)override;
  virtual std::any visitUnaryExp(SysYParser::UnaryExpContext *ctx)override;
  virtual std::any visitUnaryOp(SysYParser::UnaryOpContext *ctx)override;
  virtual std::any visitMulExp(SysYParser::MulExpContext *ctx)override;
  virtual std::any visitAddExp(SysYParser::AddExpContext *ctx)override;
  virtual std::any visitRelExp(SysYParser::RelExpContext *ctx)override;
  virtual std::any visitEqExp(SysYParser::EqExpContext *ctx)override;



}; // class SysYIRGenerator

} // namespace sysy