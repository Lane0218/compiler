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
#include "SysYBaseVisitor.h"
#include "SysYParser.h"
#include "SysYVisitor.h"
#include "utils/Error.h"
#include "ir/IR.h"
#include "ir/IRBuilder.h"
#include "visitor/SymbolTable.h"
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
    bool isGlobaltContext = false;
    void printUseRelations(Value* value);

    // 创建局部数组
    //Value *createLocalArray(Type *type, const std::vector<Value *> &elements);

    //Value *ensureValue(std::any &result);
    //Value *getLoadedValue(std::any &result);
    void collectLocalVars(SysYParser::BlockContext *ctx, 
                                     std::vector<std::pair<std::string, Type*>>& localVars);

private:
    // 注册SysY运行时库函数到符号表和IR模块中。
    void addPredefinedFunctions()
    {
        // 创建函数类型
        auto getintType = Type::getFunctionType(Type::getI32Type(), {});
        auto getchType = Type::getFunctionType(Type::getI32Type(), {});
        auto getfloatType = Type::getFunctionType(Type::getFloatType(), {});
        auto getarrayType = Type::getFunctionType(Type::getI32Type(), { Type::getPointerType(Type::getI32Type()) });
        auto getfarrayType = Type::getFunctionType(Type::getI32Type(), { Type::getPointerType(Type::getFloatType()) });
        
        auto putintType = Type::getFunctionType(Type::getVoidType(), { Type::getI32Type() });
        auto putchType = Type::getFunctionType(Type::getVoidType(), { Type::getI32Type() });
        auto putfloatType = Type::getFunctionType(Type::getVoidType(), { Type::getFloatType() });
        auto putarrayType = Type::getFunctionType(Type::getVoidType(), { Type::getI32Type(), Type::getPointerType(Type::getI32Type()) });
        auto putfarrayType = Type::getFunctionType(Type::getVoidType(), { Type::getI32Type(), Type::getPointerType(Type::getFloatType()) });
        auto putfType = Type::getFunctionType(Type::getVoidType(), { Type::getPointerType(Type::getI32Type()) });
        
        auto starttimeType = Type::getFunctionType(Type::getVoidType(), {});
        auto stoptimeType = Type::getFunctionType(Type::getVoidType(), {});
        
        // 声明外部函数（使用declare而不是define）
        // I/O 函数
        module->createFunction("getint", Type::getFunctionType(Type::getI32Type(), {}), true);
        module->createFunction("getch", Type::getFunctionType(Type::getI32Type(), {}), true);
        module->createFunction("getfloat", Type::getFunctionType(Type::getFloatType(), {}), true);
        module->createFunction("getarray", Type::getFunctionType(Type::getI32Type(), { Type::getPointerType(Type::getI32Type()) }), true);
        module->createFunction("getfarray", Type::getFunctionType(Type::getI32Type(), { Type::getPointerType(Type::getFloatType()) }), true);

        module->createFunction("putint", Type::getFunctionType(Type::getVoidType(), { Type::getI32Type() }), true);
        module->createFunction("putch", Type::getFunctionType(Type::getVoidType(), { Type::getI32Type() }), true);
        module->createFunction("putfloat", Type::getFunctionType(Type::getVoidType(), { Type::getFloatType() }), true);
        module->createFunction(
            "putarray", Type::getFunctionType(Type::getVoidType(), { Type::getI32Type(), Type::getPointerType(Type::getI32Type()) }), true);
        module->createFunction(
            "putfarray", Type::getFunctionType(Type::getVoidType(), { Type::getI32Type(), Type::getPointerType(Type::getFloatType()) }), true);
        module->createFunction(
            "putf", Type::getFunctionType(Type::getVoidType(), { Type::getPointerType(Type::getI32Type()) }), true); // 临时用 int* 代替 char*

        // 计时函数
        module->createFunction("_sysy_starttime", Type::getFunctionType(Type::getVoidType(), {Type::getI32Type()}), true);
        module->createFunction("_sysy_stoptime", Type::getFunctionType(Type::getVoidType(), {Type::getI32Type()}), true);
    }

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
    std::any processVarInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<Value *> &dims);
    std::any processArrayInit(SysYParser::InitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<size_t> &staticDims);
    std::any processConstArrayInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<size_t> &staticDims);
    std::any processVarDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst, std::vector<size_t> dimensions);
    std::any processConstInit(SysYParser::ConstInitValContext *ctx, Type *type, SysYIRGenerator *generator, const std::vector<size_t> &dims);
    std::any processConstDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::ConstInitValContext *initVal, bool isConst, std::vector<size_t> dimensions);
    std::any processArrayDef(SysYParser::BTypeContext *btype, const std::string &name, SysYParser::InitValContext *initVal, bool isConst,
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
    Value *derefIfPointer(Value *val);
    Type *getCommonType(Type *a, Type *b);
    std::any visitAddExp(SysYParser::AddExpContext *ctx) override;
    std::any visitCond(SysYParser::CondContext *ctx) override;
    std::any visitLOrExp(SysYParser::LOrExpContext *ctx) override;
    std::any visitLVal(SysYParser::LValContext *ctx) override;
    std::any handleArrayAccess(Value* var, Type* arrayType, 
                                           const std::vector<Value*>& indices,
                                           const std::string& varName, bool isLeftValue);
    std::any handlePointerAccess(Value* var, Type* elementType,
                                             const std::vector<Value*>& indices,
                                             const std::string& varName, bool isLeftValue);
    std::any visitPrimaryExp(SysYParser::PrimaryExpContext *ctx) override;
    std::any visitNumber(SysYParser::NumberContext *ctx) override;
    std::any visitUnaryExp(SysYParser::UnaryExpContext *ctx) override;
    std::any visitMulExp(SysYParser::MulExpContext *ctx) override;
    std::any visitRelExp(SysYParser::RelExpContext *ctx) override;
    std::any visitEqExp(SysYParser::EqExpContext *ctx) override;
    std::any visitLAndExp(SysYParser::LAndExpContext *ctx) override;
    std::any visitConstExp(SysYParser::ConstExpContext *ctx) override;
    // std::any visitString(SysYParser::StringContext *ctx) override;
    // std::string parseEscapedString(const std::string &raw);
    // Stmt
    std::any visitAssignStmt(SysYParser::AssignStmtContext *ctx) override;
    std::any visitBreakStmt(SysYParser::BreakStmtContext *ctx) override;
    std::any visitContinueStmt(SysYParser::ContinueStmtContext *ctx) override;
    std::any visitWhileStmt(SysYParser::WhileStmtContext *ctx) override;
    std::any visitIfStmt(SysYParser::IfStmtContext *ctx) override;
    
    // 工具函数：获取语法节点的位置信息
    struct LocationInfo {
        size_t line;
        size_t charPosition;
        size_t startIndex;
        size_t stopIndex;
        std::string text;
    };
    
    LocationInfo getLocationInfo(antlr4::ParserRuleContext* ctx);
};

} // namespace sysy