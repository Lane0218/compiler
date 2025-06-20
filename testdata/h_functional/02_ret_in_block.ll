[00:23:08.676] [INFO] SysY Compiler started
[00:23:08.676] [INFO] Input file: testdata/h_functional/02_ret_in_block.sy
[00:23:08.676] [INFO] Stop after: ir
[00:23:08.676] [INFO] IR optimization: enabled
[00:23:08.676] [DEBUG] Input file opened successfully
[00:23:08.676] [INFO] Starting lexical and syntax analysis...
[00:23:08.679] [INFO] AST generation completed
[00:23:08.679] [INFO] Starting IR generation...
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 0
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 0
Visiting AddExp: op = '-'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 0
Visiting AddExp: op = '-'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 0
Visiting AddExp: op = '-'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '-'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 1
Visiting AddExp: op = '+'
  Left operand type: 0x62f66f1de4d0, isConstant: 0
  Right operand type: 0x62f66f1de4d0, isConstant: 0
[00:23:08.680] [INFO] IR generation completed
[00:23:08.680] [INFO] Stopping after IR generation













define i32 @main() {
  entry:
    %0 = alloca i32
    store i32 893, i32* %0
    %1 = alloca i32
    store i32 716, i32* %1
    %2 = alloca i32
    store i32 837, i32* %2
    %3 = load i32, i32*%2
    %4 = add i32 %3, 128
    store i32 %4, i32* %2
    %5 = load i32, i32*%1
    %6 = load i32, i32*%2
    %7 = add i32 %5, %6
    store i32 %7, i32* %1
    %8 = alloca i32
    store i32 241, i32* %8
    %9 = load i32, i32*%2
    %10 = load i32, i32*%8
    %11 = add i32 %9, %10
    %12 = sub i32 %11, 412
    store i32 %12, i32* %2
    %13 = alloca i32
    store i32 771, i32* %13
    %14 = load i32, i32*%8
    %15 = load i32, i32*%13
    %16 = add i32 %14, %15
    %17 = sub i32 %16, 18
    store i32 %17, i32* %8
    %18 = load i32, i32*%8
    %19 = add i32 %18, 66
    store i32 %19, i32* %13
    %20 = load i32, i32*%8
    %21 = load i32, i32*%2
    %22 = add i32 %20, %21
    %23 = sub i32 %22, 33
    store i32 %23, i32* %8
    %24 = load i32, i32*%8
    %25 = sub i32 %24, 55
    store i32 %25, i32* %2
    %26 = load i32, i32*%2
    %27 = load i32, i32*%8
    %28 = add i32 %26, %27
    %29 = srem i32 %28, 21
    ret i32 %29

}

