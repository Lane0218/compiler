; ModuleID = '54_hidden_var.c'
source_filename = "54_hidden_var.c"
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128"
target triple = "x86_64-pc-linux-gnu"

@b = dso_local global i32 5, align 4
@c = dso_local global [4 x i32] [i32 6, i32 7, i32 8, i32 9], align 16

; Function Attrs: noinline nounwind optnone uwtable
define dso_local i32 @main() #0 {
  %1 = alloca i32, align 4
  %2 = alloca i32, align 4
  %3 = alloca i32, align 4
  %4 = alloca i32, align 4
  %5 = alloca [2 x [8 x i32]], align 16
  %6 = alloca i32, align 4
  %7 = alloca [7 x [1 x [5 x i32]]], align 16
  store i32 0, i32* %1, align 4
  store i32 1, i32* %2, align 4
  store i32 2, i32* %3, align 4
  store i32 3, i32* %3, align 4
  %8 = load i32, i32* %3, align 4
  %9 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %8)
  %10 = load i32, i32* %3, align 4
  %11 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %10)
  %12 = load i32, i32* %2, align 4
  %13 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %12)
  %14 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  br label %15

15:                                               ; preds = %24, %0
  %16 = load i32, i32* %2, align 4
  %17 = icmp slt i32 %16, 5
  br i1 %17, label %18, label %25

18:                                               ; preds = %15
  store i32 0, i32* %4, align 4
  %19 = load i32, i32* %4, align 4
  %20 = add nsw i32 %19, 1
  store i32 %20, i32* %4, align 4
  %21 = load i32, i32* %4, align 4
  %22 = icmp ne i32 %21, 0
  br i1 %22, label %23, label %24

23:                                               ; preds = %18
  br label %25

24:                                               ; preds = %18
  br label %15, !llvm.loop !6

25:                                               ; preds = %23, %15
  %26 = load i32, i32* %2, align 4
  %27 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %26)
  %28 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  store i32 1, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 2), align 8
  %29 = bitcast [2 x [8 x i32]]* %5 to i8*
  call void @llvm.memset.p0i8.i64(i8* align 16 %29, i8 0, i64 64, i1 false)
  %30 = bitcast i8* %29 to [2 x [8 x i32]]*
  %31 = getelementptr inbounds [2 x [8 x i32]], [2 x [8 x i32]]* %30, i32 0, i32 0
  %32 = getelementptr inbounds [8 x i32], [8 x i32]* %31, i32 0, i32 1
  store i32 9, i32* %32, align 4
  %33 = getelementptr inbounds [2 x [8 x i32]], [2 x [8 x i32]]* %30, i32 0, i32 1
  %34 = getelementptr inbounds [8 x i32], [8 x i32]* %33, i32 0, i32 0
  store i32 8, i32* %34, align 16
  %35 = getelementptr inbounds [8 x i32], [8 x i32]* %33, i32 0, i32 1
  store i32 3, i32* %35, align 4
  store i32 2, i32* %6, align 4
  %36 = load i32, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 2), align 8
  %37 = icmp ne i32 %36, 0
  br i1 %37, label %38, label %67

38:                                               ; preds = %25
  %39 = bitcast [7 x [1 x [5 x i32]]]* %7 to i8*
  call void @llvm.memset.p0i8.i64(i8* align 16 %39, i8 0, i64 140, i1 false)
  %40 = bitcast i8* %39 to [7 x [1 x [5 x i32]]]*
  %41 = getelementptr inbounds [7 x [1 x [5 x i32]]], [7 x [1 x [5 x i32]]]* %40, i32 0, i32 2
  %42 = getelementptr inbounds [1 x [5 x i32]], [1 x [5 x i32]]* %41, i32 0, i32 0
  %43 = getelementptr inbounds [5 x i32], [5 x i32]* %42, i32 0, i32 0
  store i32 2, i32* %43, align 8
  %44 = getelementptr inbounds [5 x i32], [5 x i32]* %42, i32 0, i32 1
  store i32 1, i32* %44, align 4
  %45 = getelementptr inbounds [5 x i32], [5 x i32]* %42, i32 0, i32 2
  store i32 8, i32* %45, align 8
  %46 = load i32, i32* %6, align 4
  %47 = sext i32 %46 to i64
  %48 = getelementptr inbounds [7 x [1 x [5 x i32]]], [7 x [1 x [5 x i32]]]* %7, i64 0, i64 %47
  %49 = getelementptr inbounds [1 x [5 x i32]], [1 x [5 x i32]]* %48, i64 0, i64 0
  %50 = getelementptr inbounds [5 x i32], [5 x i32]* %49, i64 0, i64 0
  %51 = load i32, i32* %50, align 4
  %52 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %51)
  %53 = load i32, i32* %6, align 4
  %54 = sext i32 %53 to i64
  %55 = getelementptr inbounds [7 x [1 x [5 x i32]]], [7 x [1 x [5 x i32]]]* %7, i64 0, i64 %54
  %56 = getelementptr inbounds [1 x [5 x i32]], [1 x [5 x i32]]* %55, i64 0, i64 0
  %57 = getelementptr inbounds [5 x i32], [5 x i32]* %56, i64 0, i64 1
  %58 = load i32, i32* %57, align 4
  %59 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %58)
  %60 = load i32, i32* %6, align 4
  %61 = sext i32 %60 to i64
  %62 = getelementptr inbounds [7 x [1 x [5 x i32]]], [7 x [1 x [5 x i32]]]* %7, i64 0, i64 %61
  %63 = getelementptr inbounds [1 x [5 x i32]], [1 x [5 x i32]]* %62, i64 0, i64 0
  %64 = getelementptr inbounds [5 x i32], [5 x i32]* %63, i64 0, i64 2
  %65 = load i32, i32* %64, align 4
  %66 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %65)
  br label %67

67:                                               ; preds = %38, %25
  %68 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  %69 = load i32, i32* @b, align 4
  %70 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %69)
  %71 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  %72 = load i32, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 0), align 16
  %73 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %72)
  %74 = load i32, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 1), align 4
  %75 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %74)
  %76 = load i32, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 2), align 8
  %77 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %76)
  %78 = load i32, i32* getelementptr inbounds ([4 x i32], [4 x i32]* @c, i64 0, i64 3), align 4
  %79 = call i32 (i32, ...) bitcast (i32 (...)* @putint to i32 (i32, ...)*)(i32 noundef %78)
  %80 = call i32 (i32, ...) bitcast (i32 (...)* @putch to i32 (i32, ...)*)(i32 noundef 10)
  ret i32 0
}

declare i32 @putint(...) #1

declare i32 @putch(...) #1

; Function Attrs: argmemonly nofree nounwind willreturn writeonly
declare void @llvm.memset.p0i8.i64(i8* nocapture writeonly, i8, i64, i1 immarg) #2

attributes #0 = { noinline nounwind optnone uwtable "frame-pointer"="all" "min-legal-vector-width"="0" "no-trapping-math"="true" "stack-protector-buffer-size"="8" "target-cpu"="x86-64" "target-features"="+cx8,+fxsr,+mmx,+sse,+sse2,+x87" "tune-cpu"="generic" }
attributes #1 = { "frame-pointer"="all" "no-trapping-math"="true" "stack-protector-buffer-size"="8" "target-cpu"="x86-64" "target-features"="+cx8,+fxsr,+mmx,+sse,+sse2,+x87" "tune-cpu"="generic" }
attributes #2 = { argmemonly nofree nounwind willreturn writeonly }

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
