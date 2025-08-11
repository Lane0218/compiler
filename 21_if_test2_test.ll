declare i32 @getint()

declare i32 @getch()

declare float @getfloat()

declare i32 @getarray(i32*)

declare i32 @getfarray(float*)

declare void @putint(i32)

declare void @putch(i32)

declare void @putfloat(float)

declare void @putarray(i32, i32*)

declare void @putfarray(i32, float*)

declare void @putf(i32*)

declare void @_sysy_starttime(i32)

declare void @_sysy_stoptime(i32)

define i32 @ifElseIf() {
  entry:
    %0 = alloca i32
    store i32 5, i32* %0
    %1 = alloca i32
    store i32 10, i32* %1
    br label %if.cond.0

  if.cond.0:
    %2 = load i32, i32*%0
    %3 = icmp eq i32 %2, 6
    br i1 %3, label %if.then.0, label %lor.rhs.0

  lor.rhs.0:
    %4 = load i32, i32*%1
    %5 = icmp eq i32 %4, 11
    br i1 %5, label %if.then.0, label %if.else.0

  if.then.0:
    %6 = load i32, i32*%0
    ret i32 %6

  if.else.0:
    br label %if.cond.1

  if.cond.1:
    %7 = load i32, i32*%1
    %8 = icmp eq i32 %7, 10
    br i1 %8, label %land.rhs.0, label %if.else.1

  land.rhs.0:
    %9 = load i32, i32*%0
    %10 = icmp eq i32 %9, 1
    br i1 %10, label %if.then.1, label %if.else.1

  if.then.1:
    store i32 25, i32* %0
    br label %if.merge.1

  if.else.1:
    br label %if.cond.2

  if.cond.2:
    %11 = load i32, i32*%1
    %12 = icmp eq i32 %11, 10
    br i1 %12, label %land.rhs.1, label %if.else.2

  land.rhs.1:
    %13 = load i32, i32*%0
    %14 = sub i32 0, 5
    %15 = icmp eq i32 %13, %14
    br i1 %15, label %if.then.2, label %if.else.2

  if.then.2:
    %16 = load i32, i32*%0
    %17 = add i32 %16, 15
    store i32 %17, i32* %0
    br label %if.merge.2

  if.else.2:
    %18 = load i32, i32*%0
    %19 = sub i32 0, %18
    store i32 %19, i32* %0
    br label %if.merge.2

  if.merge.2:
    br label %if.merge.1

  if.merge.1:
    br label %if.merge.0

  if.merge.0:
    %20 = load i32, i32*%0
    ret i32 %20

}
define i32 @main() {
  entry:
    %0 = call i32 @ifElseIf()
    call void @putint(i32 %0)
    ret i32 0

}

