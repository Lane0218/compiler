#include "SysYIRGenerator.h"

namespace sysy
{
    std::any SysYIRGenerator::visitStmt(SysYParser::StmtContext *ctx)
    {
        SymbolTable::BlockScope scope(mTables);
        for (auto item : ctx->blockStmt()->children)
        {
            visitBlockStmt(static_cast<SysYParser::BlockStmtContext*>(item));
        }
        return {};
    }
    
    std::any SysYIRGenerator::visitIfStmt(SysYParser::IfStmtContext *ctx)
    {
        // 初始化计数器
        //builder.if_add();
        //auto curblock = builder.getBasicBlock();
        BasicBlock* curblock = builder.getBasicBlock();
        Function* curfunc = curblock->getParent();

        // 创建三个新基本块：
        const auto thenblock = curfunc->addBasicBlock();   // THEN 分支
        const auto elseblock = curfunc->addBasicBlock();;  // ELSE 分支
        const auto mergeblock = curfunc->addBasicBlock();; // 合并块

        // 生成块名称
        /*
        char thenName[20], elseName[20], mergeName[20];
        snprintf(thenName, sizeof(thenName), "then%d", ifID);
        snprintf(mergeName, sizeof(mergeName), "exit%d", mergeID);
        */

        // 将 thenblock 添加为 current_block 的后继块
        curblock->getSuccessors().push_back(thenblock);
        // 将 current_block 添加为 thenblock 的前驱块
        thenblock->getPredecessors().push_back(curblock);

        // if-then语句
        if(ctx->stmt().size() == 1)
        {
            mergeblock->getPredecessors().push_back(thenblock);
            thenblock->getSuccessors().push_back(mergeblock);

            /////
            auto cond = any_cast<Value*>(ctx->cond()->accept(this));
            // 创建条件分支指令（直接传参）
            builder.createCondBrInst(
                cond,           // 条件值
                thenblock,      // true目标
                mergeblock,      // false目标
                {},             // true参数
                {}              // false参数
            );
           // 处理then块
            builder.setPosition(thenblock, thenblock->begin());
            visitStmt(ctx->stmt(0));
            Value* then_br = builder.createUncondBrInst(mergeblock, {});

            //设置插入点到退出块
            builder.setPosition(mergeblock, mergeblock->begin());
            curfunc->removeBasicBlock();
        }
        //if-then-else语句
        else(ctx->stmt().size() == 2)
        {
            // 创建条件分支指令（直接传参）
            builder.createCondBrInst(
                cond,           // 条件值
                thenblock,      // true目标
                mergeblock,      // false目标
                {},             // true参数
                {}              // false参数
            );
            visitStmt(ctx->stmt(0));
            builder.createUncondBrInst(mergeblock, {});
            builder.setPosition(mergeblock, mergeblock->begin());
        }
    }
    

    
}