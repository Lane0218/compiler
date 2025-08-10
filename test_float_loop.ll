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

define i32 @main() {
  entry:
    %0 = alloca float
    store float 0.0, float* %0
    %1 = alloca float
    store float 1.0, float* %1
    br label %while.cond.0

  while.cond.0:
    %2 = load float, float*%1
    %3 = fcmp olt float %2, 10.0
    br i1 %3, label %while.body.0, label %while.exit.0

  while.body.0:
    %4 = load float, float*%0
    %5 = load float, float*%1
    %6 = fadd float %4, %5
    store float %6, float* %0
    %7 = load float, float*%1
    %8 = fadd float %7, 1.0
    store float %8, float* %1
    br label %while.cond.0

  while.exit.0:
    ret i32 0

}

