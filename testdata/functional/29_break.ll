[20:44:51.064] [INFO] SysY Compiler started
[20:44:51.064] [INFO] Input file: testdata/functional/29_break.sy
[20:44:51.064] [INFO] Stop after: ir
[20:44:51.064] [INFO] IR optimization: enabled
[20:44:51.064] [DEBUG] Input file opened successfully
[20:44:51.064] [INFO] Starting lexical and syntax analysis...
[20:44:51.065] [INFO] AST generation completed
[20:44:51.065] [INFO] Starting IR generation...
=== visitIfStmt DEBUG ===
Current merge target: nullptr
Has merge target: 0
getEffectiveMergeTarget DEBUG:
  localMerge: if.merge.0
  parentMerge: nullptr
  returning: if.merge.0
Visiting AddExp: op = '+'
  Left operand type: 0x646832acc4d0, isConstant: 0
  Right operand type: 0x646832acc4d0, isConstant: 0
Visiting AddExp: op = '+'
  Left operand type: 0x646832acc4d0, isConstant: 0
  Right operand type: 0x646832acc4d0, isConstant: 1
[20:44:51.066] [INFO] IR generation completed
[20:44:51.066] [INFO] Stopping after IR generation













define i32 @main() {
  entry:
    %i.0 = alloca i32
    store i32 0, i32* %i.0
    %sum.1 = alloca i32
    store i32 0, i32* %sum.1
    br label %while.cond.0

  while.cond.0:
    %0 = load i32, i32*%i.0
    %1 = icmp slt i32 %0, 100
    %tmpcmp_0 = icmp ne i1 %1, 0
    br i1 %tmpcmp_0, label %while.body.0, label %while.exit.0

  while.body.0:
    br label %if.cond.0

  if.cond.0:
    %2 = load i32, i32*%i.0
    %3 = icmp eq i32 %2, 50
    %tmpcmp_1 = icmp ne i1 %3, 0
    br i1 %tmpcmp_1, label %if.then.0, label %if.merge.0

  if.then.0:
    br label %while.exit.0

  if.merge.0:
    %4 = load i32, i32*%sum.1
    %5 = load i32, i32*%i.0
    %6 = add i32 %4, %5
    store i32 %6, i32* %sum.1
    %7 = load i32, i32*%i.0
    %8 = add i32 %7, 1
    store i32 %8, i32* %i.0
    br label %while.cond.0

  while.exit.0:
    %9 = load i32, i32*%sum.1
    ret i32 %9

}

