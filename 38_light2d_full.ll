if1  TRUETARGET:if.then.0FALSETARGETif.merge.0
expResult:1
if2  TRUETARGET:if.then.1FALSETARGETif.merge.1
expResult:2
expResult:2
expResult:2
expResult:2
if3  TRUETARGET:if.then.2FALSETARGETif.merge.2
expResult:2
expResult:2
if4  TRUETARGET:if.then.3FALSETARGETif.merge.3
if5  TRUETARGET:if.then.4FALSETARGETif.merge.4
if6  TRUETARGET:if.then.5FALSETARGETif.merge.5
expResult:2
expResult:2
expResult:2
if7  TRUETARGET:if.then.6FALSETARGETif.else.6
if8  TRUETARGET:if.then.7FALSETARGETif.merge.7
expResult:5
expResult:2
expResult:2
if9  TRUETARGET:if.then.8FALSETARGETif.merge.8
expResult:1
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

@W = constant i32 12

@H = constant i32 12

@N = constant i32 24

@PI = constant float 3.1415927410125732

@TWO_PI = constant float 6.2831854820251465

@MAX_STEP = constant i32 10

@MAX_DISTAN = constant float 2.0

@EPSILON = constant float 9.9999999747524271e-07

@RAND_MAX = constant i32 100000006

@seed = global i32 0

define i32 @rand() {
  entry:
    %0 = load i32, i32*@seed
    %1 = mul i32 %0, 19980130
    %2 = add i32 %1, 23333
    %3 = srem i32 %2, 100000007
    store i32 %3, i32* @seed
    br label %if.cond.0

  if.cond.0:
    %4 = load i32, i32*@seed
    %5 = icmp slt i32 %4, 0
    br i1 %5, label %if.then.0, label %if.merge.0

  if.then.0:
    %6 = load i32, i32*@seed
    %7 = add i32 %6, 100000007
    store i32 %7, i32* @seed
    br label %if.merge.0

  if.merge.0:
    %8 = load i32, i32*@seed
    ret i32 %8

}
define float @my_fabs(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    br label %if.cond.1

  if.cond.1:
    %1 = load float, float*%0
    %2 = sitofp i32 0 to float
    %3 = fcmp ogt float %1, %2
    br i1 %3, label %if.then.1, label %if.merge.1

  if.then.1:
    %4 = load float, float*%0
    ret float %4

  if.merge.1:
    %5 = load float, float*%0
    %6 = fsub float 0.0, %5
    ret float %6

}
define float @my_sqrt(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = load float, float*%0
    %2 = sitofp i32 8 to float
    %3 = fdiv float %1, %2
    %4 = fadd float %3, 0.5
    %5 = load float, float*%0
    %6 = sitofp i32 2 to float
    %7 = fmul float %6, %5
    %8 = load float, float*%0
    %9 = sitofp i32 4 to float
    %10 = fadd float %9, %8
    %11 = fdiv float %7, %10
    %12 = fadd float %4, %11
    %13 = alloca float
    store float %12, float* %13
    %14 = alloca i32
    store i32 10, i32* %14
    br label %while.cond.0

  while.cond.0:
    %15 = load i32, i32*%14
    %16 = icmp ne i32 %15, 0
    br i1 %16, label %while.body.0, label %while.exit.0

  while.body.0:
    %17 = load float, float*%13
    %18 = load float, float*%0
    %19 = load float, float*%13
    %20 = fdiv float %18, %19
    %21 = fadd float %17, %20
    %22 = sitofp i32 2 to float
    %23 = fdiv float %21, %22
    store float %23, float* %13
    %24 = load i32, i32*%14
    %25 = sub i32 %24, 1
    store i32 %25, i32* %14
    br label %while.cond.0

  while.exit.0:
    %26 = load float, float*%13
    ret float %26

}
define float @p(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = load float, float*%0
    %2 = sitofp i32 3 to float
    %3 = fmul float %2, %1
    %4 = load float, float*%0
    %5 = sitofp i32 4 to float
    %6 = fmul float %5, %4
    %7 = load float, float*%0
    %8 = fmul float %6, %7
    %9 = load float, float*%0
    %10 = fmul float %8, %9
    %11 = fsub float %3, %10
    ret float %11

}
define float @my_sin_impl(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    br label %if.cond.2

  if.cond.2:
    %1 = load float, float*%0
    %2 = call float @my_fabs(float %1)
    %3 = fcmp ole float %2, 9.9999999747524271e-07
    br i1 %3, label %if.then.2, label %if.merge.2

  if.then.2:
    %4 = load float, float*%0
    ret float %4

  if.merge.2:
    %5 = load float, float*%0
    %6 = fdiv float %5, 3.0
    %7 = call float @my_sin_impl(float %6)
    %8 = call float @p(float %7)
    ret float %8

}
define float @my_sin(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = alloca i32
    br label %if.cond.3

  if.cond.3:
    %2 = load float, float*%0
    %3 = fcmp ogt float %2, 6.2831854820251465
    br i1 %3, label %if.then.3, label %lor.rhs.0

  lor.rhs.0:
    %4 = load float, float*%0
    %5 = fsub float 0.0, 6.2831854820251465
    %6 = fcmp olt float %4, %5
    br i1 %6, label %if.then.3, label %if.merge.3

  if.then.3:
    %7 = load float, float*%0
    %8 = fdiv float %7, 6.2831854820251465
    %9 = fptosi float %8 to i32
    store i32 %9, i32* %1
    %10 = load float, float*%0
    %11 = load i32, i32*%1
    %12 = sitofp i32 %11 to float
    %13 = fmul float %12, 6.2831854820251465
    %14 = fsub float %10, %13
    store float %14, float* %0
    br label %if.merge.3

  if.merge.3:
    br label %if.cond.4

  if.cond.4:
    %15 = load float, float*%0
    %16 = fcmp ogt float %15, 3.1415927410125732
    br i1 %16, label %if.then.4, label %if.merge.4

  if.then.4:
    %17 = load float, float*%0
    %18 = fsub float %17, 6.2831854820251465
    store float %18, float* %0
    br label %if.merge.4

  if.merge.4:
    br label %if.cond.5

  if.cond.5:
    %19 = load float, float*%0
    %20 = fsub float 0.0, 3.1415927410125732
    %21 = fcmp olt float %19, %20
    br i1 %21, label %if.then.5, label %if.merge.5

  if.then.5:
    %22 = load float, float*%0
    %23 = fadd float %22, 6.2831854820251465
    store float %23, float* %0
    br label %if.merge.5

  if.merge.5:
    %24 = load float, float*%0
    %25 = call float @my_sin_impl(float %24)
    ret float %25

}
define float @my_cos(float %x) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = load float, float*%0
    %2 = fadd float %1, 1.5707963705062866
    %3 = call float @my_sin(float %2)
    ret float %3

}
define float @circle_sdf(float %x, float %y, float %cx, float %cy, float %r) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = alloca float
    store float %y, float* %1
    %2 = alloca float
    store float %cx, float* %2
    %3 = alloca float
    store float %cy, float* %3
    %4 = alloca float
    store float %r, float* %4
    %5 = load float, float*%0
    %6 = load float, float*%2
    %7 = fsub float %5, %6
    %8 = alloca float
    store float %7, float* %8
    %9 = load float, float*%1
    %10 = load float, float*%3
    %11 = fsub float %9, %10
    %12 = alloca float
    store float %11, float* %12
    %13 = load float, float*%8
    %14 = load float, float*%8
    %15 = fmul float %13, %14
    %16 = load float, float*%12
    %17 = load float, float*%12
    %18 = fmul float %16, %17
    %19 = fadd float %15, %18
    %20 = call float @my_sqrt(float %19)
    %21 = load float, float*%4
    %22 = fsub float %20, %21
    ret float %22

}
define void @scene(float %x, float %y, float* %ret.18) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = alloca float
    store float %y, float* %1
    %2 = load float, float*%0
    %3 = load float, float*%1
    %4 = call float @circle_sdf(float %2, float %3, float 0.40000000596046448, float 0.40000000596046448, float 0.10000000149011612)
    %5 = alloca float
    store float %4, float* %5
    %6 = load float, float*%0
    %7 = load float, float*%1
    %8 = call float @circle_sdf(float %6, float %7, float 0.60000002384185791, float 0.60000002384185791, float 0.05000000074505806)
    %9 = alloca float
    store float %8, float* %9
    br label %if.cond.6

  if.cond.6:
    %10 = load float, float*%5
    %11 = load float, float*%9
    %12 = fcmp olt float %10, %11
    br i1 %12, label %if.then.6, label %if.else.6

  if.then.6:
    %13 = getelementptr inbounds float, float* %ret.18, i32 0
    %14 = load float, float*%5
    store float %14, float* %13
    %15 = getelementptr inbounds float, float* %ret.18, i32 1
    store float 3.0, float* %15
    br label %if.merge.6

  if.else.6:
    %16 = getelementptr inbounds float, float* %ret.18, i32 0
    %17 = load float, float*%9
    store float %17, float* %16
    %18 = getelementptr inbounds float, float* %ret.18, i32 1
    store float 0.0, float* %18
    br label %if.merge.6

  if.merge.6:
    ret void

}
define float @trace(float %ox, float %oy, float %dx, float %dy) {
  entry:
    %0 = alloca float
    store float %ox, float* %0
    %1 = alloca float
    store float %oy, float* %1
    %2 = alloca float
    store float %dx, float* %2
    %3 = alloca float
    store float %dy, float* %3
    %4 = alloca float
    store float 0.0, float* %4
    %5 = alloca i32
    store i32 0, i32* %5
    br label %while.cond.1

  while.cond.1:
    %6 = load i32, i32*%5
    %7 = icmp slt i32 %6, 10
    br i1 %7, label %land.rhs.0, label %while.exit.1

  land.rhs.0:
    %8 = load float, float*%4
    %9 = fcmp olt float %8, 2.0
    br i1 %9, label %while.body.1, label %while.exit.1

  while.body.1:
    %10 = alloca [2 x float]
    %11 = load float, float*%0
    %12 = load float, float*%2
    %13 = load float, float*%4
    %14 = fmul float %12, %13
    %15 = fadd float %11, %14
    %16 = load float, float*%1
    %17 = load float, float*%3
    %18 = load float, float*%4
    %19 = fmul float %17, %18
    %20 = fadd float %16, %19
    %21 = getelementptr inbounds [2 x float], [2 x float]* %10, i32 0, i32 0
    call void @scene(float %15, float %20, float* %21)
    br label %if.cond.7

  if.cond.7:
    %22 = getelementptr inbounds [2 x float], [2 x float]* %10, i32 0, i32 0
    %23 = load float, float*%22
    %24 = fcmp olt float %23, 9.9999999747524271e-07
    br i1 %24, label %if.then.7, label %if.merge.7

  if.then.7:
    %25 = getelementptr inbounds [2 x float], [2 x float]* %10, i32 0, i32 1
    %26 = load float, float*%25
    ret float %26

  if.merge.7:
    %27 = load float, float*%4
    %28 = getelementptr inbounds [2 x float], [2 x float]* %10, i32 0, i32 0
    %29 = load float, float*%28
    %30 = fadd float %27, %29
    store float %30, float* %4
    %31 = load i32, i32*%5
    %32 = add i32 %31, 1
    store i32 %32, i32* %5
    br label %while.cond.1

  while.exit.1:
    ret float 0.0

}
define float @sample(float %x, float %y) {
  entry:
    %0 = alloca float
    store float %x, float* %0
    %1 = alloca float
    store float %y, float* %1
    %2 = alloca float
    store float 0.0, float* %2
    %3 = alloca i32
    store i32 0, i32* %3
    %4 = alloca float
    %5 = alloca float
    br label %while.cond.2

  while.cond.2:
    %6 = load i32, i32*%3
    %7 = icmp slt i32 %6, 24
    br i1 %7, label %while.body.2, label %while.exit.2

  while.body.2:
    %8 = call i32 @rand()
    %9 = sitofp i32 %8 to float
    store float %9, float* %4
    %10 = load i32, i32*%3
    %11 = load float, float*%4
    %12 = sitofp i32 100000006 to float
    %13 = fdiv float %11, %12
    %14 = sitofp i32 %10 to float
    %15 = fadd float %14, %13
    %16 = fmul float 6.2831854820251465, %15
    %17 = sitofp i32 24 to float
    %18 = fdiv float %16, %17
    store float %18, float* %5
    %19 = load float, float*%2
    %20 = load float, float*%0
    %21 = load float, float*%1
    %22 = load float, float*%5
    %23 = call float @my_cos(float %22)
    %24 = load float, float*%5
    %25 = call float @my_sin(float %24)
    %26 = call float @trace(float %20, float %21, float %23, float %25)
    %27 = fadd float %19, %26
    store float %27, float* %2
    %28 = load i32, i32*%3
    %29 = add i32 %28, 1
    store i32 %29, i32* %3
    br label %while.cond.2

  while.exit.2:
    %30 = load float, float*%2
    %31 = sitofp i32 24 to float
    %32 = fdiv float %30, %31
    ret float %32

}
define void @write_pgm() {
  entry:
    call void @putch(i32 80)
    call void @putch(i32 50)
    call void @putch(i32 10)
    call void @putint(i32 12)
    call void @putch(i32 32)
    call void @putint(i32 12)
    call void @putch(i32 32)
    call void @putint(i32 255)
    call void @putch(i32 10)
    %0 = alloca i32
    store i32 0, i32* %0
    %1 = alloca i32
    %2 = alloca float
    %3 = alloca float
    %4 = alloca i32
    br label %while.cond.3

  while.cond.3:
    %5 = load i32, i32*%0
    %6 = icmp slt i32 %5, 12
    br i1 %6, label %while.body.3, label %while.exit.3

  while.body.3:
    store i32 0, i32* %1
    br label %while.cond.4

  while.cond.4:
    %7 = load i32, i32*%1
    %8 = icmp slt i32 %7, 12
    br i1 %8, label %while.body.4, label %while.exit.4

  while.body.4:
    %9 = load i32, i32*%1
    %10 = sitofp i32 %9 to float
    store float %10, float* %2
    %11 = load i32, i32*%0
    %12 = sitofp i32 %11 to float
    store float %12, float* %3
    %13 = load float, float*%2
    %14 = sitofp i32 12 to float
    %15 = fdiv float %13, %14
    %16 = load float, float*%3
    %17 = sitofp i32 12 to float
    %18 = fdiv float %16, %17
    %19 = call float @sample(float %15, float %18)
    %20 = fmul float %19, 255.0
    %21 = fptosi float %20 to i32
    store i32 %21, i32* %4
    br label %if.cond.8

  if.cond.8:
    %22 = load i32, i32*%4
    %23 = icmp sgt i32 %22, 255
    br i1 %23, label %if.then.8, label %if.merge.8

  if.then.8:
    store i32 255, i32* %4
    br label %if.merge.8

  if.merge.8:
    %24 = load i32, i32*%4
    call void @putint(i32 %24)
    call void @putch(i32 32)
    %25 = load i32, i32*%1
    %26 = add i32 %25, 1
    store i32 %26, i32* %1
    br label %while.cond.4

  while.exit.4:
    call void @putch(i32 10)
    %27 = load i32, i32*%0
    %28 = add i32 %27, 1
    store i32 %28, i32* %0
    br label %while.cond.3

  while.exit.3:
    ret void

}
define i32 @main() {
  entry:
    call void @write_pgm()
    ret i32 0

}

