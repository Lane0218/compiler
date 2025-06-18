; ModuleID = '95_float.c'
source_filename = "95_float.c"
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-pc-linux-gnu"

@RADIUS = dso_local constant float 5.500000e+00, align 4
@PI = dso_local constant float 0x400921FB60000000, align 4
@EPS = dso_local constant float 0x3EB0C6F7A0000000, align 4
@PI_HEX = dso_local constant float 0x400921FB60000000, align 4
@HEX2 = dso_local constant float 7.812500e-02, align 4
@FACT = dso_local constant float -3.300000e+04, align 4
@EVAL1 = dso_local constant float 0x4057C21FC0000000, align 4
@EVAL2 = dso_local constant float 0x4041475CE0000000, align 4
@EVAL3 = dso_local constant float 0x4041475CE0000000, align 4
@CONV1 = dso_local constant float 2.330000e+02, align 4
@CONV2 = dso_local constant float 4.095000e+03, align 4
@MAX = dso_local constant i32 1000000000, align 4
@TWO = dso_local constant i32 2, align 4
@THREE = dso_local constant i32 3, align 4
@FIVE = dso_local constant i32 5, align 4

; Function Attrs: noinline nounwind optnone uwtable
define dso_local float @float_abs(float noundef %0) #0 {
  %2 = alloca float, align 4
  %3 = alloca float, align 4
  store float %0, float* %3, align 4
  %4 = load float, float* %3, align 4
  %5 = fcmp olt float %4, 0.000000e+00
  br i1 %5, label %6, label %9

6:                                                ; preds = %1
  %7 = load float, float* %3, align 4
  %8 = fneg float %7
  store float %8, float* %2, align 4
  br label %11

9:                                                ; preds = %1
  %10 = load float, float* %3, align 4
  store float %10, float* %2, align 4
  br label %11

11:                                               ; preds = %9, %6
  %12 = load float, float* %2, align 4
  ret float %12
}

; Function Attrs: noinline nounwind optnone uwtable
define dso_local float @circle_area(i32 noundef %0) #0 {
  %2 = alloca i32, align 4
  store i32 %0, i32* %2, align 4
  %3 = load i32, i32* %2, align 4
  %4 = sitofp i32 %3 to float
  %5 = fmul float 0x400921FB60000000, %4
  %6 = load i32, i32* %2, align 4
  %7 = sitofp i32 %6 to float
  %8 = load i32, i32* %2, align 4
  %9 = load i32, i32* %2, align 4
  %10 = mul nsw i32 %8, %9
  %11 = sitofp i32 %10 to float
  %12 = fmul float %11, 0x400921FB60000000
  %13 = call float @llvm.fmuladd.f32(float %5, float %7, float %12)
  %14 = fdiv float %13, 2.000000e+00
  ret float %14
}

; Function Attrs: nofree nosync nounwind readnone speculatable willreturn
declare float @llvm.fmuladd.f32(float, float, float) #1

; Function Attrs: noinline nounwind optnone uwtable
define dso_local i32 @float_eq(float noundef %0, float noundef %1) #0 {
  %3 = alloca i32, align 4
  %4 = alloca float, align 4
  %5 = alloca float, align 4
  store float %0, float* %4, align 4
  store float %1, float* %5, align 4
  %6 = load float, float* %4, align 4
  %7 = load float, float* %5, align 4
  %8 = fsub float %6, %7
  %9 = call float @float_abs(float noundef %8)
  %10 = fcmp olt float %9, 0x3EB0C6F7A0000000
  br i1 %10, label %11, label %12

11:                                               ; preds = %2
  store i32 1, i32* %3, align 4
  br label %13

12:                                               ; preds = %2
  store i32 0, i32* %3, align 4
  br label %13

13:                                               ; preds = %12, %11
  %14 = load i32, i32* %3, align 4
  ret i32 %14
}

; Function Attrs: noinline nounwind optnone uwtable
define dso_local void @error() #0 {
  %1 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 101)
  %2 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 114)
  %3 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 114)
  %4 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 111)
  %5 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 114)
  %6 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  ret void
}

declare i32 @putch(...) #2

; Function Attrs: noinline nounwind optnone uwtable
define dso_local void @ok() #0 {
  %1 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 111)
  %2 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 107)
  %3 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  ret void
}

; Function Attrs: noinline nounwind optnone uwtable
define dso_local void @assert(i32 noundef %0) #0 {
  %2 = alloca i32, align 4
  store i32 %0, i32* %2, align 4
  %3 = load i32, i32* %2, align 4
  %4 = icmp ne i32 %3, 0
  br i1 %4, label %6, label %5

5:                                                ; preds = %1
  call void @error()
  br label %7

6:                                                ; preds = %1
  call void @ok()
  br label %7

7:                                                ; preds = %6, %5
  ret void
}

; Function Attrs: noinline nounwind optnone uwtable
define dso_local void @assert_not(i32 noundef %0) #0 {
  %2 = alloca i32, align 4
  store i32 %0, i32* %2, align 4
  %3 = load i32, i32* %2, align 4
  %4 = icmp ne i32 %3, 0
  br i1 %4, label %5, label %6

5:                                                ; preds = %1
  call void @error()
  br label %7

6:                                                ; preds = %1
  call void @ok()
  br label %7

7:                                                ; preds = %6, %5
  ret void
}

; Function Attrs: noinline nounwind optnone uwtable
define dso_local i32 @main() #0 {
  %1 = alloca i32, align 4
  %2 = alloca i32, align 4
  %3 = alloca i32, align 4
  %4 = alloca [10 x float], align 16
  %5 = alloca i32, align 4
  %6 = alloca float, align 4
  %7 = alloca float, align 4
  %8 = alloca float, align 4
  store i32 0, i32* %1, align 4
  %9 = call i32 @float_eq(float noundef 7.812500e-02, float noundef -3.300000e+04)
  call void @assert_not(i32 noundef %9)
  %10 = call i32 @float_eq(float noundef 0x4057C21FC0000000, float noundef 0x4041475CE0000000)
  call void @assert_not(i32 noundef %10)
  %11 = call i32 @float_eq(float noundef 0x4041475CE0000000, float noundef 0x4041475CE0000000)
  call void @assert(i32 noundef %11)
  %12 = call float @circle_area(i32 noundef 5)
  %13 = call float @circle_area(i32 noundef 5)
  %14 = call i32 @float_eq(float noundef %12, float noundef %13)
  call void @assert(i32 noundef %14)
  %15 = call i32 @float_eq(float noundef 2.330000e+02, float noundef 4.095000e+03)
  call void @assert_not(i32 noundef %15)
  br i1 true, label %16, label %17

16:                                               ; preds = %0
  call void @ok()
  br label %17

17:                                               ; preds = %16, %0
  call void @ok()
  call void @ok()
  store i32 1, i32* %2, align 4
  store i32 0, i32* %3, align 4
  %18 = bitcast [10 x float]* %4 to i8*
  call void @llvm.memset.p0i8.i64(i8* align 16 %18, i8 0, i64 40, i1 false)
  %19 = bitcast i8* %18 to <{ float, float, [8 x float] }>*
  %20 = getelementptr inbounds <{ float, float, [8 x float] }>, <{ float, float, [8 x float] }>* %19, i32 0, i32 0
  store float 1.000000e+00, float* %20, align 16
  %21 = getelementptr inbounds <{ float, float, [8 x float] }>, <{ float, float, [8 x float] }>* %19, i32 0, i32 1
  store float 2.000000e+00, float* %21, align 4
  %22 = getelementptr inbounds [10 x float], [10 x float]* %4, i64 0, i64 0
  %23 = call i32 (float*, ...) bitcast (i32 (...)* @getfarray to i32 (float*, ...)*)(float* noundef %22)
  store i32 %23, i32* %5, align 4
  br label %24

24:                                               ; preds = %27, %17
  %25 = load i32, i32* %2, align 4
  %26 = icmp slt i32 %25, 1000000000
  br i1 %26, label %27, label %60

27:                                               ; preds = %24
  %28 = call i32 (...) @getfloat()
  %29 = sitofp i32 %28 to float
  store float %29, float* %6, align 4
  %30 = load float, float* %6, align 4
  %31 = fmul float 0x400921FB60000000, %30
  %32 = load float, float* %6, align 4
  %33 = fmul float %31, %32
  store float %33, float* %7, align 4
  %34 = load float, float* %6, align 4
  %35 = fptosi float %34 to i32
  %36 = call float @circle_area(i32 noundef %35)
  store float %36, float* %8, align 4
  %37 = load i32, i32* %3, align 4
  %38 = sext i32 %37 to i64
  %39 = getelementptr inbounds [10 x float], [10 x float]* %4, i64 0, i64 %38
  %40 = load float, float* %39, align 4
  %41 = load float, float* %6, align 4
  %42 = fadd float %40, %41
  %43 = load i32, i32* %3, align 4
  %44 = sext i32 %43 to i64
  %45 = getelementptr inbounds [10 x float], [10 x float]* %4, i64 0, i64 %44
  store float %42, float* %45, align 4
  %46 = load float, float* %7, align 4
  %47 = fpext float %46 to double
  %48 = call i32 (double, ...) bitcast (i32 (...)* @putfloat to i32 (double, ...)*)(double noundef %47)
  %49 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 32)
  %50 = load float, float* %8, align 4
  %51 = fpext float %50 to double
  %52 = call i32 (double, ...) bitcast (i32 (...)* @putint to i32 (double, ...)*)(double noundef %51)
  %53 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  %54 = load i32, i32* %2, align 4
  %55 = sitofp i32 %54 to double
  %56 = fmul double %55, 1.000000e+01
  %57 = fptosi double %56 to i32
  store i32 %57, i32* %2, align 4
  %58 = load i32, i32* %3, align 4
  %59 = add nsw i32 %58, 1
  store i32 %59, i32* %3, align 4
  br label %24, !llvm.loop !6

60:                                               ; preds = %24
  %61 = load i32, i32* %5, align 4
  %62 = getelementptr inbounds [10 x float], [10 x float]* %4, i64 0, i64 0
  %63 = call i32 (i32, float*, ...) bitcast (i32 (...)* @putfarray to i32 (i32, float*, ...)*)(i32 noundef %61, float* noundef %62)
  ret i32 0
}

; Function Attrs: argmemonly nofree nounwind willreturn writeonly
declare void @llvm.memset.p0i8.i64(i8* nocapture writeonly, i8, i64, i1 immarg) #3

declare i32 @getfarray(...) #2

declare i32 @getfloat(...) #2

declare i32 @putfloat(...) #2

declare i32 @putint(...) #2

declare i32 @putfarray(...) #2

attributes #0 = { noinline nounwind optnone uwtable "frame-pointer"="all" "min-legal-vector-width"="0" "no-trapping-math"="true" "stack-protector-buffer-size"="8" "target-cpu"="x86-64" "target-features"="+cx8,+fxsr,+mmx,+sse,+sse2,+x87" "tune-cpu"="generic" }
attributes #1 = { nofree nosync nounwind readnone speculatable willreturn }
attributes #2 = { "frame-pointer"="all" "no-trapping-math"="true" "stack-protector-buffer-size"="8" "target-cpu"="x86-64" "target-features"="+cx8,+fxsr,+mmx,+sse,+sse2,+x87" "tune-cpu"="generic" }
attributes #3 = { argmemonly nofree nounwind willreturn writeonly }

!llvm.module.flags = !{!0, !1, !2, !3, !4}
!llvm.ident = !{!5}

!0 = !{i32 1, !"wchar_size", i32 4}
!1 = !{i32 7, !"PIC Level", i32 2}
!2 = !{i32 7, !"PIE Level", i32 2}
!3 = !{i32 7, !"uwtable", i32 1}
!4 = !{i32 7, !"frame-pointer", i32 2}
!5 = !{!"Ubuntu clang version 14.0.0-1ubuntu1.1"}
!6 = distinct !{!6, !7}
!7 = !{!"llvm.loop.mustprogress"}
