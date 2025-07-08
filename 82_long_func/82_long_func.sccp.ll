; ModuleID = '82_long_func.opt.ir'
source_filename = "82_long_func.opt.ir"

@SHIFT_TABL = constant [16 x i32] [i32 1, i32 2, i32 4, i32 8, i32 16, i32 32, i32 64, i32 128, i32 256, i32 512, i32 1024, i32 2048, i32 4096, i32 8192, i32 16384, i32 32768]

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

define i32 @long_func() {
entry:
  br label %while.cond.0

while.cond.0:                                     ; preds = %if.merge.38, %entry
  br i1 false, label %while.body.0, label %while.exit.0

while.body.0:                                     ; preds = %while.cond.0
  br label %while.cond.1

while.cond.1:                                     ; preds = %if.merge.0, %while.body.0
  br i1 undef, label %while.body.1, label %while.exit.1

while.body.1:                                     ; preds = %while.cond.1
  br label %if.cond.0

if.cond.0:                                        ; preds = %while.body.1
  br i1 undef, label %land.rhs.0, label %if.merge.0

land.rhs.0:                                       ; preds = %if.cond.0
  br i1 undef, label %if.then.0, label %if.merge.0

if.then.0:                                        ; preds = %land.rhs.0
  br label %if.merge.0

if.merge.0:                                       ; preds = %if.then.0, %land.rhs.0, %if.cond.0
  br label %while.cond.1

while.exit.1:                                     ; preds = %while.cond.1
  br label %if.cond.1

if.cond.1:                                        ; preds = %while.exit.1
  br i1 undef, label %if.then.1, label %if.merge.1

if.then.1:                                        ; preds = %if.cond.1
  br label %while.cond.2

while.cond.2:                                     ; preds = %if.merge.16, %if.then.1
  br i1 undef, label %while.body.2, label %while.exit.2

while.body.2:                                     ; preds = %while.cond.2
  br label %while.cond.3

while.cond.3:                                     ; preds = %if.merge.2, %while.body.2
  br i1 undef, label %while.body.3, label %while.exit.3

while.body.3:                                     ; preds = %while.cond.3
  br label %if.cond.2

if.cond.2:                                        ; preds = %while.body.3
  br i1 undef, label %land.rhs.1, label %if.merge.2

land.rhs.1:                                       ; preds = %if.cond.2
  br i1 undef, label %if.then.2, label %if.merge.2

if.then.2:                                        ; preds = %land.rhs.1
  br label %if.merge.2

if.merge.2:                                       ; preds = %if.then.2, %land.rhs.1, %if.cond.2
  br label %while.cond.3

while.exit.3:                                     ; preds = %while.cond.3
  br label %if.cond.3

if.cond.3:                                        ; preds = %while.exit.3
  br i1 undef, label %if.then.3, label %if.merge.3

if.then.3:                                        ; preds = %if.cond.3
  br label %while.cond.4

while.cond.4:                                     ; preds = %if.merge.8, %if.then.3
  br i1 undef, label %while.body.4, label %while.exit.4

while.body.4:                                     ; preds = %while.cond.4
  br label %while.cond.5

while.cond.5:                                     ; preds = %if.merge.4, %while.body.4
  br i1 undef, label %while.body.5, label %while.exit.5

while.body.5:                                     ; preds = %while.cond.5
  br label %if.cond.4

if.cond.4:                                        ; preds = %while.body.5
  br i1 undef, label %if.then.4, label %if.else.4

if.then.4:                                        ; preds = %if.cond.4
  br label %if.cond.5

if.cond.5:                                        ; preds = %if.then.4
  br i1 undef, label %if.then.5, label %if.merge.5

if.then.5:                                        ; preds = %if.cond.5
  br label %if.merge.5

if.merge.5:                                       ; preds = %if.then.5, %if.cond.5
  br label %if.merge.4

if.else.4:                                        ; preds = %if.cond.4
  br label %if.cond.6

if.cond.6:                                        ; preds = %if.else.4
  br i1 undef, label %if.then.6, label %if.merge.6

if.then.6:                                        ; preds = %if.cond.6
  br label %if.merge.6

if.merge.6:                                       ; preds = %if.then.6, %if.cond.6
  br label %if.merge.4

if.merge.4:                                       ; preds = %if.merge.6, %if.merge.5
  br label %while.cond.5

while.exit.5:                                     ; preds = %while.cond.5
  br label %while.cond.6

while.cond.6:                                     ; preds = %if.merge.7, %while.exit.5
  br i1 undef, label %while.body.6, label %while.exit.6

while.body.6:                                     ; preds = %while.cond.6
  br label %if.cond.7

if.cond.7:                                        ; preds = %while.body.6
  br i1 undef, label %land.rhs.2, label %if.merge.7

land.rhs.2:                                       ; preds = %if.cond.7
  br i1 undef, label %if.then.7, label %if.merge.7

if.then.7:                                        ; preds = %land.rhs.2
  br label %if.merge.7

if.merge.7:                                       ; preds = %if.then.7, %land.rhs.2, %if.cond.7
  br label %while.cond.6

while.exit.6:                                     ; preds = %while.cond.6
  br label %if.cond.8

if.cond.8:                                        ; preds = %while.exit.6
  br i1 false, label %if.then.8, label %if.else.8

if.then.8:                                        ; preds = %if.cond.8
  br label %if.merge.8

if.else.8:                                        ; preds = %if.cond.8
  br label %while.cond.7

while.cond.7:                                     ; preds = %if.merge.9, %if.else.8
  br i1 undef, label %while.body.7, label %while.exit.7

while.body.7:                                     ; preds = %while.cond.7
  br label %if.cond.9

if.cond.9:                                        ; preds = %while.body.7
  br i1 undef, label %land.rhs.3, label %if.merge.9

land.rhs.3:                                       ; preds = %if.cond.9
  br i1 undef, label %if.then.9, label %if.merge.9

if.then.9:                                        ; preds = %land.rhs.3
  br label %if.merge.9

if.merge.9:                                       ; preds = %if.then.9, %land.rhs.3, %if.cond.9
  br label %while.cond.7

while.exit.7:                                     ; preds = %while.cond.7
  br label %if.merge.8

if.merge.8:                                       ; preds = %while.exit.7, %if.then.8
  br label %while.cond.4

while.exit.4:                                     ; preds = %while.cond.4
  br label %if.merge.3

if.merge.3:                                       ; preds = %while.exit.4, %if.cond.3
  br label %while.cond.8

while.cond.8:                                     ; preds = %if.merge.14, %if.merge.3
  br i1 undef, label %while.body.8, label %while.exit.8

while.body.8:                                     ; preds = %while.cond.8
  br label %while.cond.9

while.cond.9:                                     ; preds = %if.merge.10, %while.body.8
  br i1 undef, label %while.body.9, label %while.exit.9

while.body.9:                                     ; preds = %while.cond.9
  br label %if.cond.10

if.cond.10:                                       ; preds = %while.body.9
  br i1 undef, label %if.then.10, label %if.else.10

if.then.10:                                       ; preds = %if.cond.10
  br label %if.cond.11

if.cond.11:                                       ; preds = %if.then.10
  br i1 undef, label %if.then.11, label %if.merge.11

if.then.11:                                       ; preds = %if.cond.11
  br label %if.merge.11

if.merge.11:                                      ; preds = %if.then.11, %if.cond.11
  br label %if.merge.10

if.else.10:                                       ; preds = %if.cond.10
  br label %if.cond.12

if.cond.12:                                       ; preds = %if.else.10
  br i1 undef, label %if.then.12, label %if.merge.12

if.then.12:                                       ; preds = %if.cond.12
  br label %if.merge.12

if.merge.12:                                      ; preds = %if.then.12, %if.cond.12
  br label %if.merge.10

if.merge.10:                                      ; preds = %if.merge.12, %if.merge.11
  br label %while.cond.9

while.exit.9:                                     ; preds = %while.cond.9
  br label %while.cond.10

while.cond.10:                                    ; preds = %if.merge.13, %while.exit.9
  br i1 undef, label %while.body.10, label %while.exit.10

while.body.10:                                    ; preds = %while.cond.10
  br label %if.cond.13

if.cond.13:                                       ; preds = %while.body.10
  br i1 undef, label %land.rhs.4, label %if.merge.13

land.rhs.4:                                       ; preds = %if.cond.13
  br i1 undef, label %if.then.13, label %if.merge.13

if.then.13:                                       ; preds = %land.rhs.4
  br label %if.merge.13

if.merge.13:                                      ; preds = %if.then.13, %land.rhs.4, %if.cond.13
  br label %while.cond.10

while.exit.10:                                    ; preds = %while.cond.10
  br label %if.cond.14

if.cond.14:                                       ; preds = %while.exit.10
  br i1 false, label %if.then.14, label %if.else.14

if.then.14:                                       ; preds = %if.cond.14
  br label %if.merge.14

if.else.14:                                       ; preds = %if.cond.14
  br label %while.cond.11

while.cond.11:                                    ; preds = %if.merge.15, %if.else.14
  br i1 undef, label %while.body.11, label %while.exit.11

while.body.11:                                    ; preds = %while.cond.11
  br label %if.cond.15

if.cond.15:                                       ; preds = %while.body.11
  br i1 undef, label %land.rhs.5, label %if.merge.15

land.rhs.5:                                       ; preds = %if.cond.15
  br i1 undef, label %if.then.15, label %if.merge.15

if.then.15:                                       ; preds = %land.rhs.5
  br label %if.merge.15

if.merge.15:                                      ; preds = %if.then.15, %land.rhs.5, %if.cond.15
  br label %while.cond.11

while.exit.11:                                    ; preds = %while.cond.11
  br label %if.merge.14

if.merge.14:                                      ; preds = %while.exit.11, %if.then.14
  br label %while.cond.8

while.exit.8:                                     ; preds = %while.cond.8
  br label %if.cond.16

if.cond.16:                                       ; preds = %while.exit.8
  br i1 false, label %if.then.16, label %if.else.16

if.then.16:                                       ; preds = %if.cond.16
  br label %if.cond.17

if.cond.17:                                       ; preds = %if.then.16
  br i1 undef, label %if.then.17, label %if.else.17

if.then.17:                                       ; preds = %if.cond.17
  br label %if.merge.17

if.else.17:                                       ; preds = %if.cond.17
  br label %if.merge.17

if.merge.17:                                      ; preds = %if.else.17, %if.then.17
  br label %if.merge.16

if.else.16:                                       ; preds = %if.cond.16
  br label %if.cond.18

if.cond.18:                                       ; preds = %if.else.16
  br i1 true, label %if.then.18, label %if.else.18

if.then.18:                                       ; preds = %if.cond.18
  br label %if.cond.19

if.cond.19:                                       ; preds = %if.then.18
  br i1 undef, label %if.then.19, label %if.else.19

if.then.19:                                       ; preds = %if.cond.19
  br label %if.merge.19

if.else.19:                                       ; preds = %if.cond.19
  br label %if.merge.19

if.merge.19:                                      ; preds = %if.else.19, %if.then.19
  br label %if.merge.18

if.else.18:                                       ; preds = %if.cond.18
  br label %if.merge.18

if.merge.18:                                      ; preds = %if.else.18, %if.merge.19
  br label %if.merge.16

if.merge.16:                                      ; preds = %if.merge.18, %if.merge.17
  br label %while.cond.2

while.exit.2:                                     ; preds = %while.cond.2
  br label %if.merge.1

if.merge.1:                                       ; preds = %while.exit.2, %if.cond.1
  br label %while.cond.12

while.cond.12:                                    ; preds = %if.merge.34, %if.merge.1
  br i1 undef, label %while.body.12, label %while.exit.12

while.body.12:                                    ; preds = %while.cond.12
  br label %while.cond.13

while.cond.13:                                    ; preds = %if.merge.20, %while.body.12
  br i1 undef, label %while.body.13, label %while.exit.13

while.body.13:                                    ; preds = %while.cond.13
  br label %if.cond.20

if.cond.20:                                       ; preds = %while.body.13
  br i1 undef, label %land.rhs.6, label %if.merge.20

land.rhs.6:                                       ; preds = %if.cond.20
  br i1 undef, label %if.then.20, label %if.merge.20

if.then.20:                                       ; preds = %land.rhs.6
  br label %if.merge.20

if.merge.20:                                      ; preds = %if.then.20, %land.rhs.6, %if.cond.20
  br label %while.cond.13

while.exit.13:                                    ; preds = %while.cond.13
  br label %if.cond.21

if.cond.21:                                       ; preds = %while.exit.13
  br i1 undef, label %if.then.21, label %if.merge.21

if.then.21:                                       ; preds = %if.cond.21
  br label %while.cond.14

while.cond.14:                                    ; preds = %if.merge.26, %if.then.21
  br i1 undef, label %while.body.14, label %while.exit.14

while.body.14:                                    ; preds = %while.cond.14
  br label %while.cond.15

while.cond.15:                                    ; preds = %if.merge.22, %while.body.14
  br i1 undef, label %while.body.15, label %while.exit.15

while.body.15:                                    ; preds = %while.cond.15
  br label %if.cond.22

if.cond.22:                                       ; preds = %while.body.15
  br i1 undef, label %if.then.22, label %if.else.22

if.then.22:                                       ; preds = %if.cond.22
  br label %if.cond.23

if.cond.23:                                       ; preds = %if.then.22
  br i1 undef, label %if.then.23, label %if.merge.23

if.then.23:                                       ; preds = %if.cond.23
  br label %if.merge.23

if.merge.23:                                      ; preds = %if.then.23, %if.cond.23
  br label %if.merge.22

if.else.22:                                       ; preds = %if.cond.22
  br label %if.cond.24

if.cond.24:                                       ; preds = %if.else.22
  br i1 undef, label %if.then.24, label %if.merge.24

if.then.24:                                       ; preds = %if.cond.24
  br label %if.merge.24

if.merge.24:                                      ; preds = %if.then.24, %if.cond.24
  br label %if.merge.22

if.merge.22:                                      ; preds = %if.merge.24, %if.merge.23
  br label %while.cond.15

while.exit.15:                                    ; preds = %while.cond.15
  br label %while.cond.16

while.cond.16:                                    ; preds = %if.merge.25, %while.exit.15
  br i1 undef, label %while.body.16, label %while.exit.16

while.body.16:                                    ; preds = %while.cond.16
  br label %if.cond.25

if.cond.25:                                       ; preds = %while.body.16
  br i1 undef, label %land.rhs.7, label %if.merge.25

land.rhs.7:                                       ; preds = %if.cond.25
  br i1 undef, label %if.then.25, label %if.merge.25

if.then.25:                                       ; preds = %land.rhs.7
  br label %if.merge.25

if.merge.25:                                      ; preds = %if.then.25, %land.rhs.7, %if.cond.25
  br label %while.cond.16

while.exit.16:                                    ; preds = %while.cond.16
  br label %if.cond.26

if.cond.26:                                       ; preds = %while.exit.16
  br i1 false, label %if.then.26, label %if.else.26

if.then.26:                                       ; preds = %if.cond.26
  br label %if.merge.26

if.else.26:                                       ; preds = %if.cond.26
  br label %while.cond.17

while.cond.17:                                    ; preds = %if.merge.27, %if.else.26
  br i1 undef, label %while.body.17, label %while.exit.17

while.body.17:                                    ; preds = %while.cond.17
  br label %if.cond.27

if.cond.27:                                       ; preds = %while.body.17
  br i1 undef, label %land.rhs.8, label %if.merge.27

land.rhs.8:                                       ; preds = %if.cond.27
  br i1 undef, label %if.then.27, label %if.merge.27

if.then.27:                                       ; preds = %land.rhs.8
  br label %if.merge.27

if.merge.27:                                      ; preds = %if.then.27, %land.rhs.8, %if.cond.27
  br label %while.cond.17

while.exit.17:                                    ; preds = %while.cond.17
  br label %if.merge.26

if.merge.26:                                      ; preds = %while.exit.17, %if.then.26
  br label %while.cond.14

while.exit.14:                                    ; preds = %while.cond.14
  br label %if.merge.21

if.merge.21:                                      ; preds = %while.exit.14, %if.cond.21
  br label %while.cond.18

while.cond.18:                                    ; preds = %if.merge.32, %if.merge.21
  br i1 undef, label %while.body.18, label %while.exit.18

while.body.18:                                    ; preds = %while.cond.18
  br label %while.cond.19

while.cond.19:                                    ; preds = %if.merge.28, %while.body.18
  br i1 undef, label %while.body.19, label %while.exit.19

while.body.19:                                    ; preds = %while.cond.19
  br label %if.cond.28

if.cond.28:                                       ; preds = %while.body.19
  br i1 undef, label %if.then.28, label %if.else.28

if.then.28:                                       ; preds = %if.cond.28
  br label %if.cond.29

if.cond.29:                                       ; preds = %if.then.28
  br i1 undef, label %if.then.29, label %if.merge.29

if.then.29:                                       ; preds = %if.cond.29
  br label %if.merge.29

if.merge.29:                                      ; preds = %if.then.29, %if.cond.29
  br label %if.merge.28

if.else.28:                                       ; preds = %if.cond.28
  br label %if.cond.30

if.cond.30:                                       ; preds = %if.else.28
  br i1 undef, label %if.then.30, label %if.merge.30

if.then.30:                                       ; preds = %if.cond.30
  br label %if.merge.30

if.merge.30:                                      ; preds = %if.then.30, %if.cond.30
  br label %if.merge.28

if.merge.28:                                      ; preds = %if.merge.30, %if.merge.29
  br label %while.cond.19

while.exit.19:                                    ; preds = %while.cond.19
  br label %while.cond.20

while.cond.20:                                    ; preds = %if.merge.31, %while.exit.19
  br i1 undef, label %while.body.20, label %while.exit.20

while.body.20:                                    ; preds = %while.cond.20
  br label %if.cond.31

if.cond.31:                                       ; preds = %while.body.20
  br i1 undef, label %land.rhs.9, label %if.merge.31

land.rhs.9:                                       ; preds = %if.cond.31
  br i1 undef, label %if.then.31, label %if.merge.31

if.then.31:                                       ; preds = %land.rhs.9
  br label %if.merge.31

if.merge.31:                                      ; preds = %if.then.31, %land.rhs.9, %if.cond.31
  br label %while.cond.20

while.exit.20:                                    ; preds = %while.cond.20
  br label %if.cond.32

if.cond.32:                                       ; preds = %while.exit.20
  br i1 false, label %if.then.32, label %if.else.32

if.then.32:                                       ; preds = %if.cond.32
  br label %if.merge.32

if.else.32:                                       ; preds = %if.cond.32
  br label %while.cond.21

while.cond.21:                                    ; preds = %if.merge.33, %if.else.32
  br i1 undef, label %while.body.21, label %while.exit.21

while.body.21:                                    ; preds = %while.cond.21
  br label %if.cond.33

if.cond.33:                                       ; preds = %while.body.21
  br i1 undef, label %land.rhs.10, label %if.merge.33

land.rhs.10:                                      ; preds = %if.cond.33
  br i1 undef, label %if.then.33, label %if.merge.33

if.then.33:                                       ; preds = %land.rhs.10
  br label %if.merge.33

if.merge.33:                                      ; preds = %if.then.33, %land.rhs.10, %if.cond.33
  br label %while.cond.21

while.exit.21:                                    ; preds = %while.cond.21
  br label %if.merge.32

if.merge.32:                                      ; preds = %while.exit.21, %if.then.32
  br label %while.cond.18

while.exit.18:                                    ; preds = %while.cond.18
  br label %if.cond.34

if.cond.34:                                       ; preds = %while.exit.18
  br i1 false, label %if.then.34, label %if.else.34

if.then.34:                                       ; preds = %if.cond.34
  br label %if.cond.35

if.cond.35:                                       ; preds = %if.then.34
  br i1 undef, label %if.then.35, label %if.else.35

if.then.35:                                       ; preds = %if.cond.35
  br label %if.merge.35

if.else.35:                                       ; preds = %if.cond.35
  br label %if.merge.35

if.merge.35:                                      ; preds = %if.else.35, %if.then.35
  br label %if.merge.34

if.else.34:                                       ; preds = %if.cond.34
  br label %if.cond.36

if.cond.36:                                       ; preds = %if.else.34
  br i1 true, label %if.then.36, label %if.else.36

if.then.36:                                       ; preds = %if.cond.36
  br label %if.cond.37

if.cond.37:                                       ; preds = %if.then.36
  br i1 undef, label %if.then.37, label %if.else.37

if.then.37:                                       ; preds = %if.cond.37
  br label %if.merge.37

if.else.37:                                       ; preds = %if.cond.37
  br label %if.merge.37

if.merge.37:                                      ; preds = %if.else.37, %if.then.37
  br label %if.merge.36

if.else.36:                                       ; preds = %if.cond.36
  br label %if.merge.36

if.merge.36:                                      ; preds = %if.else.36, %if.merge.37
  br label %if.merge.34

if.merge.34:                                      ; preds = %if.merge.36, %if.merge.35
  br label %while.cond.12

while.exit.12:                                    ; preds = %while.cond.12
  br label %if.cond.38

if.cond.38:                                       ; preds = %while.exit.12
  br i1 false, label %if.then.38, label %if.else.38

if.then.38:                                       ; preds = %if.cond.38
  br label %if.cond.39

if.cond.39:                                       ; preds = %if.then.38
  br i1 undef, label %if.then.39, label %if.else.39

if.then.39:                                       ; preds = %if.cond.39
  br label %if.merge.39

if.else.39:                                       ; preds = %if.cond.39
  br label %if.merge.39

if.merge.39:                                      ; preds = %if.else.39, %if.then.39
  br label %if.merge.38

if.else.38:                                       ; preds = %if.cond.38
  br label %if.cond.40

if.cond.40:                                       ; preds = %if.else.38
  br i1 true, label %if.then.40, label %if.else.40

if.then.40:                                       ; preds = %if.cond.40
  br label %if.cond.41

if.cond.41:                                       ; preds = %if.then.40
  br i1 undef, label %if.then.41, label %if.else.41

if.then.41:                                       ; preds = %if.cond.41
  br label %if.merge.41

if.else.41:                                       ; preds = %if.cond.41
  br label %if.merge.41

if.merge.41:                                      ; preds = %if.else.41, %if.then.41
  br label %if.merge.40

if.else.40:                                       ; preds = %if.cond.40
  br label %if.merge.40

if.merge.40:                                      ; preds = %if.else.40, %if.merge.41
  br label %if.merge.38

if.merge.38:                                      ; preds = %if.merge.40, %if.merge.39
  br label %while.cond.0

while.exit.0:                                     ; preds = %while.cond.0
  call void @putint(i32 1)
  call void @putch(i32 10)
  br label %while.cond.22

while.cond.22:                                    ; preds = %if.merge.80, %while.exit.0
  %0 = phi i32 [ 0, %while.exit.0 ], [ %250, %if.merge.80 ]
  %1 = phi i32 [ 0, %while.exit.0 ], [ %251, %if.merge.80 ]
  %2 = phi i32 [ 0, %while.exit.0 ], [ %252, %if.merge.80 ]
  %3 = phi i32 [ 0, %while.exit.0 ], [ %253, %if.merge.80 ]
  %4 = phi i32 [ 0, %while.exit.0 ], [ %254, %if.merge.80 ]
  %5 = phi i32 [ 0, %while.exit.0 ], [ %255, %if.merge.80 ]
  %6 = phi i32 [ 0, %while.exit.0 ], [ %256, %if.merge.80 ]
  %7 = phi i32 [ 0, %while.exit.0 ], [ %257, %if.merge.80 ]
  %8 = phi i32 [ 0, %while.exit.0 ], [ %258, %if.merge.80 ]
  %9 = phi i32 [ 0, %while.exit.0 ], [ %236, %if.merge.80 ]
  %10 = phi i32 [ 0, %while.exit.0 ], [ %237, %if.merge.80 ]
  %11 = phi i32 [ 0, %while.exit.0 ], [ %238, %if.merge.80 ]
  %12 = phi i32 [ 0, %while.exit.0 ], [ %239, %if.merge.80 ]
  %13 = phi i32 [ 0, %while.exit.0 ], [ %240, %if.merge.80 ]
  %14 = phi i32 [ 0, %while.exit.0 ], [ %241, %if.merge.80 ]
  %15 = phi i32 [ 0, %while.exit.0 ], [ %242, %if.merge.80 ]
  %16 = phi i32 [ 0, %while.exit.0 ], [ %243, %if.merge.80 ]
  %17 = phi i32 [ 0, %while.exit.0 ], [ %244, %if.merge.80 ]
  %18 = phi i32 [ 1, %while.exit.0 ], [ %245, %if.merge.80 ]
  %19 = phi i32 [ 1, %while.exit.0 ], [ 0, %if.merge.80 ]
  %20 = phi i32 [ 2, %while.exit.0 ], [ %256, %if.merge.80 ]
  %21 = phi i32 [ 0, %while.exit.0 ], [ 1, %if.merge.80 ]
  %22 = phi i32 [ 0, %while.exit.0 ], [ %446, %if.merge.80 ]
  %23 = phi i32 [ 0, %while.exit.0 ], [ %261, %if.merge.80 ]
  %24 = phi i32 [ 1, %while.exit.0 ], [ 0, %if.merge.80 ]
  %25 = icmp sgt i32 %19, 0
  br i1 %25, label %while.body.22, label %while.exit.22

while.body.22:                                    ; preds = %while.cond.22
  br label %while.cond.23

while.cond.23:                                    ; preds = %if.merge.42, %while.body.22
  %26 = phi i32 [ 1, %while.body.22 ], [ 0, %if.merge.42 ]
  %27 = phi i32 [ %19, %while.body.22 ], [ 0, %if.merge.42 ]
  %28 = phi i32 [ 0, %while.body.22 ], [ %40, %if.merge.42 ]
  %29 = phi i32 [ 0, %while.body.22 ], [ %39, %if.merge.42 ]
  %30 = icmp slt i32 %28, 16
  br i1 %30, label %while.body.23, label %while.exit.23

while.body.23:                                    ; preds = %while.cond.23
  br label %if.cond.42

if.cond.42:                                       ; preds = %while.body.23
  %31 = srem i32 %27, 2
  %32 = icmp ne i32 %31, 0
  br i1 %32, label %land.rhs.11, label %if.merge.42

land.rhs.11:                                      ; preds = %if.cond.42
  %33 = srem i32 %26, 2
  %34 = icmp ne i32 %33, 0
  br i1 %34, label %if.then.42, label %if.merge.42

if.then.42:                                       ; preds = %land.rhs.11
  %35 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %28
  %36 = load i32, i32* %35, align 4
  %37 = mul i32 1, %36
  %38 = add i32 %29, %37
  br label %if.merge.42

if.merge.42:                                      ; preds = %if.then.42, %land.rhs.11, %if.cond.42
  %39 = phi i32 [ %29, %if.cond.42 ], [ %29, %land.rhs.11 ], [ %38, %if.then.42 ]
  %40 = add i32 %28, 1
  br label %while.cond.23

while.exit.23:                                    ; preds = %while.cond.23
  br label %if.cond.43

if.cond.43:                                       ; preds = %while.exit.23
  %41 = icmp ne i32 %29, 0
  br i1 %41, label %if.then.43, label %if.merge.43

if.then.43:                                       ; preds = %if.cond.43
  br label %while.cond.24

while.cond.24:                                    ; preds = %if.merge.58, %if.then.43
  %42 = phi i32 [ %9, %if.then.43 ], [ %153, %if.merge.58 ]
  %43 = phi i32 [ %10, %if.then.43 ], [ %154, %if.merge.58 ]
  %44 = phi i32 [ %11, %if.then.43 ], [ %155, %if.merge.58 ]
  %45 = phi i32 [ %12, %if.then.43 ], [ %145, %if.merge.58 ]
  %46 = phi i32 [ %13, %if.then.43 ], [ %146, %if.merge.58 ]
  %47 = phi i32 [ %14, %if.then.43 ], [ %147, %if.merge.58 ]
  %48 = phi i32 [ 0, %if.then.43 ], [ %148, %if.merge.58 ]
  %49 = phi i32 [ %20, %if.then.43 ], [ %235, %if.merge.58 ]
  %50 = phi i32 [ %18, %if.then.43 ], [ %155, %if.merge.58 ]
  %51 = phi i32 [ %26, %if.then.43 ], [ 1, %if.merge.58 ]
  %52 = phi i32 [ %27, %if.then.43 ], [ %234, %if.merge.58 ]
  %53 = phi i32 [ %28, %if.then.43 ], [ %158, %if.merge.58 ]
  %54 = phi i32 [ %29, %if.then.43 ], [ %235, %if.merge.58 ]
  %55 = icmp ne i32 %49, 0
  br i1 %55, label %while.body.24, label %while.exit.24

while.body.24:                                    ; preds = %while.cond.24
  br label %while.cond.25

while.cond.25:                                    ; preds = %if.merge.44, %while.body.24
  %56 = phi i32 [ 1, %while.body.24 ], [ 0, %if.merge.44 ]
  %57 = phi i32 [ %49, %while.body.24 ], [ %70, %if.merge.44 ]
  %58 = phi i32 [ 0, %while.body.24 ], [ %71, %if.merge.44 ]
  %59 = phi i32 [ 0, %while.body.24 ], [ %69, %if.merge.44 ]
  %60 = icmp slt i32 %58, 16
  br i1 %60, label %while.body.25, label %while.exit.25

while.body.25:                                    ; preds = %while.cond.25
  br label %if.cond.44

if.cond.44:                                       ; preds = %while.body.25
  %61 = srem i32 %57, 2
  %62 = icmp ne i32 %61, 0
  br i1 %62, label %land.rhs.12, label %if.merge.44

land.rhs.12:                                      ; preds = %if.cond.44
  %63 = srem i32 %56, 2
  %64 = icmp ne i32 %63, 0
  br i1 %64, label %if.then.44, label %if.merge.44

if.then.44:                                       ; preds = %land.rhs.12
  %65 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %58
  %66 = load i32, i32* %65, align 4
  %67 = mul i32 1, %66
  %68 = add i32 %59, %67
  br label %if.merge.44

if.merge.44:                                      ; preds = %if.then.44, %land.rhs.12, %if.cond.44
  %69 = phi i32 [ %59, %if.cond.44 ], [ %59, %land.rhs.12 ], [ %68, %if.then.44 ]
  %70 = sdiv i32 %57, 2
  %71 = add i32 %58, 1
  br label %while.cond.25

while.exit.25:                                    ; preds = %while.cond.25
  br label %if.cond.45

if.cond.45:                                       ; preds = %while.exit.25
  %72 = icmp ne i32 %59, 0
  br i1 %72, label %if.then.45, label %if.merge.45

if.then.45:                                       ; preds = %if.cond.45
  br label %while.cond.26

while.cond.26:                                    ; preds = %if.merge.50, %if.then.45
  %73 = phi i32 [ %45, %if.then.45 ], [ %84, %if.merge.50 ]
  %74 = phi i32 [ %50, %if.then.45 ], [ %144, %if.merge.50 ]
  %75 = phi i32 [ %48, %if.then.45 ], [ %84, %if.merge.50 ]
  %76 = phi i32 [ %56, %if.then.45 ], [ %141, %if.merge.50 ]
  %77 = phi i32 [ %57, %if.then.45 ], [ %142, %if.merge.50 ]
  %78 = phi i32 [ %58, %if.then.45 ], [ %143, %if.merge.50 ]
  %79 = phi i32 [ %59, %if.then.45 ], [ %144, %if.merge.50 ]
  %80 = icmp ne i32 %74, 0
  br i1 %80, label %while.body.26, label %while.exit.26

while.body.26:                                    ; preds = %while.cond.26
  br label %while.cond.27

while.cond.27:                                    ; preds = %if.merge.46, %while.body.26
  %81 = phi i32 [ %74, %while.body.26 ], [ %104, %if.merge.46 ]
  %82 = phi i32 [ %75, %while.body.26 ], [ %103, %if.merge.46 ]
  %83 = phi i32 [ 0, %while.body.26 ], [ %105, %if.merge.46 ]
  %84 = phi i32 [ 0, %while.body.26 ], [ %102, %if.merge.46 ]
  %85 = icmp slt i32 %83, 16
  br i1 %85, label %while.body.27, label %while.exit.27

while.body.27:                                    ; preds = %while.cond.27
  br label %if.cond.46

if.cond.46:                                       ; preds = %while.body.27
  %86 = srem i32 %82, 2
  %87 = icmp ne i32 %86, 0
  br i1 %87, label %if.then.46, label %if.else.46

if.then.46:                                       ; preds = %if.cond.46
  br label %if.cond.47

if.cond.47:                                       ; preds = %if.then.46
  %88 = srem i32 %81, 2
  %89 = icmp eq i32 %88, 0
  br i1 %89, label %if.then.47, label %if.merge.47

if.then.47:                                       ; preds = %if.cond.47
  %90 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %83
  %91 = load i32, i32* %90, align 4
  %92 = mul i32 1, %91
  %93 = add i32 %84, %92
  br label %if.merge.47

if.merge.47:                                      ; preds = %if.then.47, %if.cond.47
  %94 = phi i32 [ %84, %if.cond.47 ], [ %93, %if.then.47 ]
  br label %if.merge.46

if.else.46:                                       ; preds = %if.cond.46
  br label %if.cond.48

if.cond.48:                                       ; preds = %if.else.46
  %95 = srem i32 %81, 2
  %96 = icmp ne i32 %95, 0
  br i1 %96, label %if.then.48, label %if.merge.48

if.then.48:                                       ; preds = %if.cond.48
  %97 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %83
  %98 = load i32, i32* %97, align 4
  %99 = mul i32 1, %98
  %100 = add i32 %84, %99
  br label %if.merge.48

if.merge.48:                                      ; preds = %if.then.48, %if.cond.48
  %101 = phi i32 [ %84, %if.cond.48 ], [ %100, %if.then.48 ]
  br label %if.merge.46

if.merge.46:                                      ; preds = %if.merge.48, %if.merge.47
  %102 = phi i32 [ %94, %if.merge.47 ], [ %101, %if.merge.48 ]
  %103 = sdiv i32 %82, 2
  %104 = sdiv i32 %81, 2
  %105 = add i32 %83, 1
  br label %while.cond.27

while.exit.27:                                    ; preds = %while.cond.27
  br label %while.cond.28

while.cond.28:                                    ; preds = %if.merge.49, %while.exit.27
  %106 = phi i32 [ %74, %while.exit.27 ], [ %121, %if.merge.49 ]
  %107 = phi i32 [ %75, %while.exit.27 ], [ %120, %if.merge.49 ]
  %108 = phi i32 [ 0, %while.exit.27 ], [ %122, %if.merge.49 ]
  %109 = phi i32 [ 0, %while.exit.27 ], [ %119, %if.merge.49 ]
  %110 = icmp slt i32 %108, 16
  br i1 %110, label %while.body.28, label %while.exit.28

while.body.28:                                    ; preds = %while.cond.28
  br label %if.cond.49

if.cond.49:                                       ; preds = %while.body.28
  %111 = srem i32 %107, 2
  %112 = icmp ne i32 %111, 0
  br i1 %112, label %land.rhs.13, label %if.merge.49

land.rhs.13:                                      ; preds = %if.cond.49
  %113 = srem i32 %106, 2
  %114 = icmp ne i32 %113, 0
  br i1 %114, label %if.then.49, label %if.merge.49

if.then.49:                                       ; preds = %land.rhs.13
  %115 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %108
  %116 = load i32, i32* %115, align 4
  %117 = mul i32 1, %116
  %118 = add i32 %109, %117
  br label %if.merge.49

if.merge.49:                                      ; preds = %if.then.49, %land.rhs.13, %if.cond.49
  %119 = phi i32 [ %109, %if.cond.49 ], [ %109, %land.rhs.13 ], [ %118, %if.then.49 ]
  %120 = sdiv i32 %107, 2
  %121 = sdiv i32 %106, 2
  %122 = add i32 %108, 1
  br label %while.cond.28

while.exit.28:                                    ; preds = %while.cond.28
  br label %if.cond.50

if.cond.50:                                       ; preds = %while.exit.28
  br i1 false, label %if.then.50, label %if.else.50

if.then.50:                                       ; preds = %if.cond.50
  br label %if.merge.50

if.else.50:                                       ; preds = %if.cond.50
  %123 = mul i32 %109, 2
  br label %while.cond.29

while.cond.29:                                    ; preds = %if.merge.51, %if.else.50
  %124 = phi i32 [ 65535, %if.else.50 ], [ %139, %if.merge.51 ]
  %125 = phi i32 [ %123, %if.else.50 ], [ %138, %if.merge.51 ]
  %126 = phi i32 [ 0, %if.else.50 ], [ %140, %if.merge.51 ]
  %127 = phi i32 [ 0, %if.else.50 ], [ %137, %if.merge.51 ]
  %128 = icmp slt i32 %126, 16
  br i1 %128, label %while.body.29, label %while.exit.29

while.body.29:                                    ; preds = %while.cond.29
  br label %if.cond.51

if.cond.51:                                       ; preds = %while.body.29
  %129 = srem i32 %125, 2
  %130 = icmp ne i32 %129, 0
  br i1 %130, label %land.rhs.14, label %if.merge.51

land.rhs.14:                                      ; preds = %if.cond.51
  %131 = srem i32 %124, 2
  %132 = icmp ne i32 %131, 0
  br i1 %132, label %if.then.51, label %if.merge.51

if.then.51:                                       ; preds = %land.rhs.14
  %133 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %126
  %134 = load i32, i32* %133, align 4
  %135 = mul i32 1, %134
  %136 = add i32 %127, %135
  br label %if.merge.51

if.merge.51:                                      ; preds = %if.then.51, %land.rhs.14, %if.cond.51
  %137 = phi i32 [ %127, %if.cond.51 ], [ %127, %land.rhs.14 ], [ %136, %if.then.51 ]
  %138 = sdiv i32 %125, 2
  %139 = sdiv i32 %124, 2
  %140 = add i32 %126, 1
  br label %while.cond.29

while.exit.29:                                    ; preds = %while.cond.29
  br label %if.merge.50

if.merge.50:                                      ; preds = %while.exit.29, %if.then.50
  %141 = phi i32 [ %106, %if.then.50 ], [ %124, %while.exit.29 ]
  %142 = phi i32 [ %107, %if.then.50 ], [ %125, %while.exit.29 ]
  %143 = phi i32 [ %108, %if.then.50 ], [ %126, %while.exit.29 ]
  %144 = phi i32 [ 0, %if.then.50 ], [ %127, %while.exit.29 ]
  br label %while.cond.26

while.exit.26:                                    ; preds = %while.cond.26
  br label %if.merge.45

if.merge.45:                                      ; preds = %while.exit.26, %if.cond.45
  %145 = phi i32 [ %45, %if.cond.45 ], [ %73, %while.exit.26 ]
  %146 = phi i32 [ %46, %if.cond.45 ], [ %74, %while.exit.26 ]
  %147 = phi i32 [ %47, %if.cond.45 ], [ %75, %while.exit.26 ]
  %148 = phi i32 [ %48, %if.cond.45 ], [ %75, %while.exit.26 ]
  %149 = phi i32 [ %56, %if.cond.45 ], [ %76, %while.exit.26 ]
  %150 = phi i32 [ %57, %if.cond.45 ], [ %77, %while.exit.26 ]
  %151 = phi i32 [ %58, %if.cond.45 ], [ %78, %while.exit.26 ]
  %152 = phi i32 [ %59, %if.cond.45 ], [ %75, %while.exit.26 ]
  br label %while.cond.30

while.cond.30:                                    ; preds = %if.merge.56, %if.merge.45
  %153 = phi i32 [ %42, %if.merge.45 ], [ %164, %if.merge.56 ]
  %154 = phi i32 [ %50, %if.merge.45 ], [ %224, %if.merge.56 ]
  %155 = phi i32 [ %50, %if.merge.45 ], [ %164, %if.merge.56 ]
  %156 = phi i32 [ %149, %if.merge.45 ], [ %221, %if.merge.56 ]
  %157 = phi i32 [ %150, %if.merge.45 ], [ %222, %if.merge.56 ]
  %158 = phi i32 [ %151, %if.merge.45 ], [ %223, %if.merge.56 ]
  %159 = phi i32 [ %152, %if.merge.45 ], [ %224, %if.merge.56 ]
  %160 = icmp ne i32 %154, 0
  br i1 %160, label %while.body.30, label %while.exit.30

while.body.30:                                    ; preds = %while.cond.30
  br label %while.cond.31

while.cond.31:                                    ; preds = %if.merge.52, %while.body.30
  %161 = phi i32 [ %154, %while.body.30 ], [ %184, %if.merge.52 ]
  %162 = phi i32 [ %155, %while.body.30 ], [ %183, %if.merge.52 ]
  %163 = phi i32 [ 0, %while.body.30 ], [ %185, %if.merge.52 ]
  %164 = phi i32 [ 0, %while.body.30 ], [ %182, %if.merge.52 ]
  %165 = icmp slt i32 %163, 16
  br i1 %165, label %while.body.31, label %while.exit.31

while.body.31:                                    ; preds = %while.cond.31
  br label %if.cond.52

if.cond.52:                                       ; preds = %while.body.31
  %166 = srem i32 %162, 2
  %167 = icmp ne i32 %166, 0
  br i1 %167, label %if.then.52, label %if.else.52

if.then.52:                                       ; preds = %if.cond.52
  br label %if.cond.53

if.cond.53:                                       ; preds = %if.then.52
  %168 = srem i32 %161, 2
  %169 = icmp eq i32 %168, 0
  br i1 %169, label %if.then.53, label %if.merge.53

if.then.53:                                       ; preds = %if.cond.53
  %170 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %163
  %171 = load i32, i32* %170, align 4
  %172 = mul i32 1, %171
  %173 = add i32 %164, %172
  br label %if.merge.53

if.merge.53:                                      ; preds = %if.then.53, %if.cond.53
  %174 = phi i32 [ %164, %if.cond.53 ], [ %173, %if.then.53 ]
  br label %if.merge.52

if.else.52:                                       ; preds = %if.cond.52
  br label %if.cond.54

if.cond.54:                                       ; preds = %if.else.52
  %175 = srem i32 %161, 2
  %176 = icmp ne i32 %175, 0
  br i1 %176, label %if.then.54, label %if.merge.54

if.then.54:                                       ; preds = %if.cond.54
  %177 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %163
  %178 = load i32, i32* %177, align 4
  %179 = mul i32 1, %178
  %180 = add i32 %164, %179
  br label %if.merge.54

if.merge.54:                                      ; preds = %if.then.54, %if.cond.54
  %181 = phi i32 [ %164, %if.cond.54 ], [ %180, %if.then.54 ]
  br label %if.merge.52

if.merge.52:                                      ; preds = %if.merge.54, %if.merge.53
  %182 = phi i32 [ %174, %if.merge.53 ], [ %181, %if.merge.54 ]
  %183 = sdiv i32 %162, 2
  %184 = sdiv i32 %161, 2
  %185 = add i32 %163, 1
  br label %while.cond.31

while.exit.31:                                    ; preds = %while.cond.31
  br label %while.cond.32

while.cond.32:                                    ; preds = %if.merge.55, %while.exit.31
  %186 = phi i32 [ %154, %while.exit.31 ], [ %201, %if.merge.55 ]
  %187 = phi i32 [ %155, %while.exit.31 ], [ %200, %if.merge.55 ]
  %188 = phi i32 [ 0, %while.exit.31 ], [ %202, %if.merge.55 ]
  %189 = phi i32 [ 0, %while.exit.31 ], [ %199, %if.merge.55 ]
  %190 = icmp slt i32 %188, 16
  br i1 %190, label %while.body.32, label %while.exit.32

while.body.32:                                    ; preds = %while.cond.32
  br label %if.cond.55

if.cond.55:                                       ; preds = %while.body.32
  %191 = srem i32 %187, 2
  %192 = icmp ne i32 %191, 0
  br i1 %192, label %land.rhs.15, label %if.merge.55

land.rhs.15:                                      ; preds = %if.cond.55
  %193 = srem i32 %186, 2
  %194 = icmp ne i32 %193, 0
  br i1 %194, label %if.then.55, label %if.merge.55

if.then.55:                                       ; preds = %land.rhs.15
  %195 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %188
  %196 = load i32, i32* %195, align 4
  %197 = mul i32 1, %196
  %198 = add i32 %189, %197
  br label %if.merge.55

if.merge.55:                                      ; preds = %if.then.55, %land.rhs.15, %if.cond.55
  %199 = phi i32 [ %189, %if.cond.55 ], [ %189, %land.rhs.15 ], [ %198, %if.then.55 ]
  %200 = sdiv i32 %187, 2
  %201 = sdiv i32 %186, 2
  %202 = add i32 %188, 1
  br label %while.cond.32

while.exit.32:                                    ; preds = %while.cond.32
  br label %if.cond.56

if.cond.56:                                       ; preds = %while.exit.32
  br i1 false, label %if.then.56, label %if.else.56

if.then.56:                                       ; preds = %if.cond.56
  br label %if.merge.56

if.else.56:                                       ; preds = %if.cond.56
  %203 = mul i32 %189, 2
  br label %while.cond.33

while.cond.33:                                    ; preds = %if.merge.57, %if.else.56
  %204 = phi i32 [ 65535, %if.else.56 ], [ %219, %if.merge.57 ]
  %205 = phi i32 [ %203, %if.else.56 ], [ %218, %if.merge.57 ]
  %206 = phi i32 [ 0, %if.else.56 ], [ %220, %if.merge.57 ]
  %207 = phi i32 [ 0, %if.else.56 ], [ %217, %if.merge.57 ]
  %208 = icmp slt i32 %206, 16
  br i1 %208, label %while.body.33, label %while.exit.33

while.body.33:                                    ; preds = %while.cond.33
  br label %if.cond.57

if.cond.57:                                       ; preds = %while.body.33
  %209 = srem i32 %205, 2
  %210 = icmp ne i32 %209, 0
  br i1 %210, label %land.rhs.16, label %if.merge.57

land.rhs.16:                                      ; preds = %if.cond.57
  %211 = srem i32 %204, 2
  %212 = icmp ne i32 %211, 0
  br i1 %212, label %if.then.57, label %if.merge.57

if.then.57:                                       ; preds = %land.rhs.16
  %213 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %206
  %214 = load i32, i32* %213, align 4
  %215 = mul i32 1, %214
  %216 = add i32 %207, %215
  br label %if.merge.57

if.merge.57:                                      ; preds = %if.then.57, %land.rhs.16, %if.cond.57
  %217 = phi i32 [ %207, %if.cond.57 ], [ %207, %land.rhs.16 ], [ %216, %if.then.57 ]
  %218 = sdiv i32 %205, 2
  %219 = sdiv i32 %204, 2
  %220 = add i32 %206, 1
  br label %while.cond.33

while.exit.33:                                    ; preds = %while.cond.33
  br label %if.merge.56

if.merge.56:                                      ; preds = %while.exit.33, %if.then.56
  %221 = phi i32 [ %186, %if.then.56 ], [ %204, %while.exit.33 ]
  %222 = phi i32 [ %187, %if.then.56 ], [ %205, %while.exit.33 ]
  %223 = phi i32 [ %188, %if.then.56 ], [ %206, %while.exit.33 ]
  %224 = phi i32 [ 0, %if.then.56 ], [ %207, %while.exit.33 ]
  br label %while.cond.30

while.exit.30:                                    ; preds = %while.cond.30
  br label %if.cond.58

if.cond.58:                                       ; preds = %while.exit.30
  br i1 false, label %if.then.58, label %if.else.58

if.then.58:                                       ; preds = %if.cond.58
  br label %if.cond.59

if.cond.59:                                       ; preds = %if.then.58
  br i1 undef, label %if.then.59, label %if.else.59

if.then.59:                                       ; preds = %if.cond.59
  br label %if.merge.59

if.else.59:                                       ; preds = %if.cond.59
  br label %if.merge.59

if.merge.59:                                      ; preds = %if.else.59, %if.then.59
  br label %if.merge.58

if.else.58:                                       ; preds = %if.cond.58
  br label %if.cond.60

if.cond.60:                                       ; preds = %if.else.58
  br i1 true, label %if.then.60, label %if.else.60

if.then.60:                                       ; preds = %if.cond.60
  br label %if.cond.61

if.cond.61:                                       ; preds = %if.then.60
  %225 = icmp sgt i32 %49, 32767
  br i1 %225, label %if.then.61, label %if.else.61

if.then.61:                                       ; preds = %if.cond.61
  %226 = sdiv i32 %49, 2
  %227 = add i32 %226, 65536
  %228 = sub i32 %227, 32768
  br label %if.merge.61

if.else.61:                                       ; preds = %if.cond.61
  %229 = sdiv i32 %49, 2
  br label %if.merge.61

if.merge.61:                                      ; preds = %if.else.61, %if.then.61
  %230 = phi i32 [ %226, %if.then.61 ], [ %49, %if.else.61 ]
  %231 = phi i32 [ %228, %if.then.61 ], [ %229, %if.else.61 ]
  br label %if.merge.60

if.else.60:                                       ; preds = %if.cond.60
  br label %if.merge.60

if.merge.60:                                      ; preds = %if.else.60, %if.merge.61
  %232 = phi i32 [ %230, %if.merge.61 ], [ %49, %if.else.60 ]
  %233 = phi i32 [ %231, %if.merge.61 ], [ %49, %if.else.60 ]
  br label %if.merge.58

if.merge.58:                                      ; preds = %if.merge.60, %if.merge.59
  %234 = phi i32 [ %49, %if.merge.59 ], [ %232, %if.merge.60 ]
  %235 = phi i32 [ undef, %if.merge.59 ], [ %233, %if.merge.60 ]
  br label %while.cond.24

while.exit.24:                                    ; preds = %while.cond.24
  br label %if.merge.43

if.merge.43:                                      ; preds = %while.exit.24, %if.cond.43
  %236 = phi i32 [ %9, %if.cond.43 ], [ %42, %while.exit.24 ]
  %237 = phi i32 [ %10, %if.cond.43 ], [ %43, %while.exit.24 ]
  %238 = phi i32 [ %11, %if.cond.43 ], [ %44, %while.exit.24 ]
  %239 = phi i32 [ %12, %if.cond.43 ], [ %45, %while.exit.24 ]
  %240 = phi i32 [ %13, %if.cond.43 ], [ %46, %while.exit.24 ]
  %241 = phi i32 [ %14, %if.cond.43 ], [ %47, %while.exit.24 ]
  %242 = phi i32 [ %15, %if.cond.43 ], [ %48, %while.exit.24 ]
  %243 = phi i32 [ %16, %if.cond.43 ], [ %49, %while.exit.24 ]
  %244 = phi i32 [ %17, %if.cond.43 ], [ %50, %while.exit.24 ]
  %245 = phi i32 [ %18, %if.cond.43 ], [ %48, %while.exit.24 ]
  %246 = phi i32 [ %26, %if.cond.43 ], [ %51, %while.exit.24 ]
  %247 = phi i32 [ %27, %if.cond.43 ], [ %52, %while.exit.24 ]
  %248 = phi i32 [ %28, %if.cond.43 ], [ %53, %while.exit.24 ]
  %249 = phi i32 [ %29, %if.cond.43 ], [ %48, %while.exit.24 ]
  br label %while.cond.34

while.cond.34:                                    ; preds = %if.merge.76, %if.merge.43
  %250 = phi i32 [ %0, %if.merge.43 ], [ %361, %if.merge.76 ]
  %251 = phi i32 [ %1, %if.merge.43 ], [ %362, %if.merge.76 ]
  %252 = phi i32 [ %2, %if.merge.43 ], [ %363, %if.merge.76 ]
  %253 = phi i32 [ %3, %if.merge.43 ], [ %353, %if.merge.76 ]
  %254 = phi i32 [ %4, %if.merge.43 ], [ %354, %if.merge.76 ]
  %255 = phi i32 [ %5, %if.merge.43 ], [ %355, %if.merge.76 ]
  %256 = phi i32 [ 0, %if.merge.43 ], [ %356, %if.merge.76 ]
  %257 = phi i32 [ %20, %if.merge.43 ], [ %443, %if.merge.76 ]
  %258 = phi i32 [ %20, %if.merge.43 ], [ %363, %if.merge.76 ]
  %259 = phi i32 [ %246, %if.merge.43 ], [ 1, %if.merge.76 ]
  %260 = phi i32 [ %247, %if.merge.43 ], [ %442, %if.merge.76 ]
  %261 = phi i32 [ %248, %if.merge.43 ], [ %366, %if.merge.76 ]
  %262 = phi i32 [ %249, %if.merge.43 ], [ %443, %if.merge.76 ]
  %263 = icmp ne i32 %257, 0
  br i1 %263, label %while.body.34, label %while.exit.34

while.body.34:                                    ; preds = %while.cond.34
  br label %while.cond.35

while.cond.35:                                    ; preds = %if.merge.62, %while.body.34
  %264 = phi i32 [ 1, %while.body.34 ], [ 0, %if.merge.62 ]
  %265 = phi i32 [ %257, %while.body.34 ], [ %278, %if.merge.62 ]
  %266 = phi i32 [ 0, %while.body.34 ], [ %279, %if.merge.62 ]
  %267 = phi i32 [ 0, %while.body.34 ], [ %277, %if.merge.62 ]
  %268 = icmp slt i32 %266, 16
  br i1 %268, label %while.body.35, label %while.exit.35

while.body.35:                                    ; preds = %while.cond.35
  br label %if.cond.62

if.cond.62:                                       ; preds = %while.body.35
  %269 = srem i32 %265, 2
  %270 = icmp ne i32 %269, 0
  br i1 %270, label %land.rhs.17, label %if.merge.62

land.rhs.17:                                      ; preds = %if.cond.62
  %271 = srem i32 %264, 2
  %272 = icmp ne i32 %271, 0
  br i1 %272, label %if.then.62, label %if.merge.62

if.then.62:                                       ; preds = %land.rhs.17
  %273 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %266
  %274 = load i32, i32* %273, align 4
  %275 = mul i32 1, %274
  %276 = add i32 %267, %275
  br label %if.merge.62

if.merge.62:                                      ; preds = %if.then.62, %land.rhs.17, %if.cond.62
  %277 = phi i32 [ %267, %if.cond.62 ], [ %267, %land.rhs.17 ], [ %276, %if.then.62 ]
  %278 = sdiv i32 %265, 2
  %279 = add i32 %266, 1
  br label %while.cond.35

while.exit.35:                                    ; preds = %while.cond.35
  br label %if.cond.63

if.cond.63:                                       ; preds = %while.exit.35
  %280 = icmp ne i32 %267, 0
  br i1 %280, label %if.then.63, label %if.merge.63

if.then.63:                                       ; preds = %if.cond.63
  br label %while.cond.36

while.cond.36:                                    ; preds = %if.merge.68, %if.then.63
  %281 = phi i32 [ %253, %if.then.63 ], [ %292, %if.merge.68 ]
  %282 = phi i32 [ %258, %if.then.63 ], [ %352, %if.merge.68 ]
  %283 = phi i32 [ %256, %if.then.63 ], [ %292, %if.merge.68 ]
  %284 = phi i32 [ %264, %if.then.63 ], [ %349, %if.merge.68 ]
  %285 = phi i32 [ %265, %if.then.63 ], [ %350, %if.merge.68 ]
  %286 = phi i32 [ %266, %if.then.63 ], [ %351, %if.merge.68 ]
  %287 = phi i32 [ %267, %if.then.63 ], [ %352, %if.merge.68 ]
  %288 = icmp ne i32 %282, 0
  br i1 %288, label %while.body.36, label %while.exit.36

while.body.36:                                    ; preds = %while.cond.36
  br label %while.cond.37

while.cond.37:                                    ; preds = %if.merge.64, %while.body.36
  %289 = phi i32 [ %282, %while.body.36 ], [ %312, %if.merge.64 ]
  %290 = phi i32 [ %283, %while.body.36 ], [ %311, %if.merge.64 ]
  %291 = phi i32 [ 0, %while.body.36 ], [ %313, %if.merge.64 ]
  %292 = phi i32 [ 0, %while.body.36 ], [ %310, %if.merge.64 ]
  %293 = icmp slt i32 %291, 16
  br i1 %293, label %while.body.37, label %while.exit.37

while.body.37:                                    ; preds = %while.cond.37
  br label %if.cond.64

if.cond.64:                                       ; preds = %while.body.37
  %294 = srem i32 %290, 2
  %295 = icmp ne i32 %294, 0
  br i1 %295, label %if.then.64, label %if.else.64

if.then.64:                                       ; preds = %if.cond.64
  br label %if.cond.65

if.cond.65:                                       ; preds = %if.then.64
  %296 = srem i32 %289, 2
  %297 = icmp eq i32 %296, 0
  br i1 %297, label %if.then.65, label %if.merge.65

if.then.65:                                       ; preds = %if.cond.65
  %298 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %291
  %299 = load i32, i32* %298, align 4
  %300 = mul i32 1, %299
  %301 = add i32 %292, %300
  br label %if.merge.65

if.merge.65:                                      ; preds = %if.then.65, %if.cond.65
  %302 = phi i32 [ %292, %if.cond.65 ], [ %301, %if.then.65 ]
  br label %if.merge.64

if.else.64:                                       ; preds = %if.cond.64
  br label %if.cond.66

if.cond.66:                                       ; preds = %if.else.64
  %303 = srem i32 %289, 2
  %304 = icmp ne i32 %303, 0
  br i1 %304, label %if.then.66, label %if.merge.66

if.then.66:                                       ; preds = %if.cond.66
  %305 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %291
  %306 = load i32, i32* %305, align 4
  %307 = mul i32 1, %306
  %308 = add i32 %292, %307
  br label %if.merge.66

if.merge.66:                                      ; preds = %if.then.66, %if.cond.66
  %309 = phi i32 [ %292, %if.cond.66 ], [ %308, %if.then.66 ]
  br label %if.merge.64

if.merge.64:                                      ; preds = %if.merge.66, %if.merge.65
  %310 = phi i32 [ %302, %if.merge.65 ], [ %309, %if.merge.66 ]
  %311 = sdiv i32 %290, 2
  %312 = sdiv i32 %289, 2
  %313 = add i32 %291, 1
  br label %while.cond.37

while.exit.37:                                    ; preds = %while.cond.37
  br label %while.cond.38

while.cond.38:                                    ; preds = %if.merge.67, %while.exit.37
  %314 = phi i32 [ %282, %while.exit.37 ], [ %329, %if.merge.67 ]
  %315 = phi i32 [ %283, %while.exit.37 ], [ %328, %if.merge.67 ]
  %316 = phi i32 [ 0, %while.exit.37 ], [ %330, %if.merge.67 ]
  %317 = phi i32 [ 0, %while.exit.37 ], [ %327, %if.merge.67 ]
  %318 = icmp slt i32 %316, 16
  br i1 %318, label %while.body.38, label %while.exit.38

while.body.38:                                    ; preds = %while.cond.38
  br label %if.cond.67

if.cond.67:                                       ; preds = %while.body.38
  %319 = srem i32 %315, 2
  %320 = icmp ne i32 %319, 0
  br i1 %320, label %land.rhs.18, label %if.merge.67

land.rhs.18:                                      ; preds = %if.cond.67
  %321 = srem i32 %314, 2
  %322 = icmp ne i32 %321, 0
  br i1 %322, label %if.then.67, label %if.merge.67

if.then.67:                                       ; preds = %land.rhs.18
  %323 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %316
  %324 = load i32, i32* %323, align 4
  %325 = mul i32 1, %324
  %326 = add i32 %317, %325
  br label %if.merge.67

if.merge.67:                                      ; preds = %if.then.67, %land.rhs.18, %if.cond.67
  %327 = phi i32 [ %317, %if.cond.67 ], [ %317, %land.rhs.18 ], [ %326, %if.then.67 ]
  %328 = sdiv i32 %315, 2
  %329 = sdiv i32 %314, 2
  %330 = add i32 %316, 1
  br label %while.cond.38

while.exit.38:                                    ; preds = %while.cond.38
  br label %if.cond.68

if.cond.68:                                       ; preds = %while.exit.38
  br i1 false, label %if.then.68, label %if.else.68

if.then.68:                                       ; preds = %if.cond.68
  br label %if.merge.68

if.else.68:                                       ; preds = %if.cond.68
  %331 = mul i32 %317, 2
  br label %while.cond.39

while.cond.39:                                    ; preds = %if.merge.69, %if.else.68
  %332 = phi i32 [ 65535, %if.else.68 ], [ %347, %if.merge.69 ]
  %333 = phi i32 [ %331, %if.else.68 ], [ %346, %if.merge.69 ]
  %334 = phi i32 [ 0, %if.else.68 ], [ %348, %if.merge.69 ]
  %335 = phi i32 [ 0, %if.else.68 ], [ %345, %if.merge.69 ]
  %336 = icmp slt i32 %334, 16
  br i1 %336, label %while.body.39, label %while.exit.39

while.body.39:                                    ; preds = %while.cond.39
  br label %if.cond.69

if.cond.69:                                       ; preds = %while.body.39
  %337 = srem i32 %333, 2
  %338 = icmp ne i32 %337, 0
  br i1 %338, label %land.rhs.19, label %if.merge.69

land.rhs.19:                                      ; preds = %if.cond.69
  %339 = srem i32 %332, 2
  %340 = icmp ne i32 %339, 0
  br i1 %340, label %if.then.69, label %if.merge.69

if.then.69:                                       ; preds = %land.rhs.19
  %341 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %334
  %342 = load i32, i32* %341, align 4
  %343 = mul i32 1, %342
  %344 = add i32 %335, %343
  br label %if.merge.69

if.merge.69:                                      ; preds = %if.then.69, %land.rhs.19, %if.cond.69
  %345 = phi i32 [ %335, %if.cond.69 ], [ %335, %land.rhs.19 ], [ %344, %if.then.69 ]
  %346 = sdiv i32 %333, 2
  %347 = sdiv i32 %332, 2
  %348 = add i32 %334, 1
  br label %while.cond.39

while.exit.39:                                    ; preds = %while.cond.39
  br label %if.merge.68

if.merge.68:                                      ; preds = %while.exit.39, %if.then.68
  %349 = phi i32 [ %314, %if.then.68 ], [ %332, %while.exit.39 ]
  %350 = phi i32 [ %315, %if.then.68 ], [ %333, %while.exit.39 ]
  %351 = phi i32 [ %316, %if.then.68 ], [ %334, %while.exit.39 ]
  %352 = phi i32 [ 0, %if.then.68 ], [ %335, %while.exit.39 ]
  br label %while.cond.36

while.exit.36:                                    ; preds = %while.cond.36
  br label %if.merge.63

if.merge.63:                                      ; preds = %while.exit.36, %if.cond.63
  %353 = phi i32 [ %253, %if.cond.63 ], [ %281, %while.exit.36 ]
  %354 = phi i32 [ %254, %if.cond.63 ], [ %282, %while.exit.36 ]
  %355 = phi i32 [ %255, %if.cond.63 ], [ %283, %while.exit.36 ]
  %356 = phi i32 [ %256, %if.cond.63 ], [ %283, %while.exit.36 ]
  %357 = phi i32 [ %264, %if.cond.63 ], [ %284, %while.exit.36 ]
  %358 = phi i32 [ %265, %if.cond.63 ], [ %285, %while.exit.36 ]
  %359 = phi i32 [ %266, %if.cond.63 ], [ %286, %while.exit.36 ]
  %360 = phi i32 [ %267, %if.cond.63 ], [ %283, %while.exit.36 ]
  br label %while.cond.40

while.cond.40:                                    ; preds = %if.merge.74, %if.merge.63
  %361 = phi i32 [ %250, %if.merge.63 ], [ %372, %if.merge.74 ]
  %362 = phi i32 [ %258, %if.merge.63 ], [ %432, %if.merge.74 ]
  %363 = phi i32 [ %258, %if.merge.63 ], [ %372, %if.merge.74 ]
  %364 = phi i32 [ %357, %if.merge.63 ], [ %429, %if.merge.74 ]
  %365 = phi i32 [ %358, %if.merge.63 ], [ %430, %if.merge.74 ]
  %366 = phi i32 [ %359, %if.merge.63 ], [ %431, %if.merge.74 ]
  %367 = phi i32 [ %360, %if.merge.63 ], [ %432, %if.merge.74 ]
  %368 = icmp ne i32 %362, 0
  br i1 %368, label %while.body.40, label %while.exit.40

while.body.40:                                    ; preds = %while.cond.40
  br label %while.cond.41

while.cond.41:                                    ; preds = %if.merge.70, %while.body.40
  %369 = phi i32 [ %362, %while.body.40 ], [ %392, %if.merge.70 ]
  %370 = phi i32 [ %363, %while.body.40 ], [ %391, %if.merge.70 ]
  %371 = phi i32 [ 0, %while.body.40 ], [ %393, %if.merge.70 ]
  %372 = phi i32 [ 0, %while.body.40 ], [ %390, %if.merge.70 ]
  %373 = icmp slt i32 %371, 16
  br i1 %373, label %while.body.41, label %while.exit.41

while.body.41:                                    ; preds = %while.cond.41
  br label %if.cond.70

if.cond.70:                                       ; preds = %while.body.41
  %374 = srem i32 %370, 2
  %375 = icmp ne i32 %374, 0
  br i1 %375, label %if.then.70, label %if.else.70

if.then.70:                                       ; preds = %if.cond.70
  br label %if.cond.71

if.cond.71:                                       ; preds = %if.then.70
  %376 = srem i32 %369, 2
  %377 = icmp eq i32 %376, 0
  br i1 %377, label %if.then.71, label %if.merge.71

if.then.71:                                       ; preds = %if.cond.71
  %378 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %371
  %379 = load i32, i32* %378, align 4
  %380 = mul i32 1, %379
  %381 = add i32 %372, %380
  br label %if.merge.71

if.merge.71:                                      ; preds = %if.then.71, %if.cond.71
  %382 = phi i32 [ %372, %if.cond.71 ], [ %381, %if.then.71 ]
  br label %if.merge.70

if.else.70:                                       ; preds = %if.cond.70
  br label %if.cond.72

if.cond.72:                                       ; preds = %if.else.70
  %383 = srem i32 %369, 2
  %384 = icmp ne i32 %383, 0
  br i1 %384, label %if.then.72, label %if.merge.72

if.then.72:                                       ; preds = %if.cond.72
  %385 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %371
  %386 = load i32, i32* %385, align 4
  %387 = mul i32 1, %386
  %388 = add i32 %372, %387
  br label %if.merge.72

if.merge.72:                                      ; preds = %if.then.72, %if.cond.72
  %389 = phi i32 [ %372, %if.cond.72 ], [ %388, %if.then.72 ]
  br label %if.merge.70

if.merge.70:                                      ; preds = %if.merge.72, %if.merge.71
  %390 = phi i32 [ %382, %if.merge.71 ], [ %389, %if.merge.72 ]
  %391 = sdiv i32 %370, 2
  %392 = sdiv i32 %369, 2
  %393 = add i32 %371, 1
  br label %while.cond.41

while.exit.41:                                    ; preds = %while.cond.41
  br label %while.cond.42

while.cond.42:                                    ; preds = %if.merge.73, %while.exit.41
  %394 = phi i32 [ %362, %while.exit.41 ], [ %409, %if.merge.73 ]
  %395 = phi i32 [ %363, %while.exit.41 ], [ %408, %if.merge.73 ]
  %396 = phi i32 [ 0, %while.exit.41 ], [ %410, %if.merge.73 ]
  %397 = phi i32 [ 0, %while.exit.41 ], [ %407, %if.merge.73 ]
  %398 = icmp slt i32 %396, 16
  br i1 %398, label %while.body.42, label %while.exit.42

while.body.42:                                    ; preds = %while.cond.42
  br label %if.cond.73

if.cond.73:                                       ; preds = %while.body.42
  %399 = srem i32 %395, 2
  %400 = icmp ne i32 %399, 0
  br i1 %400, label %land.rhs.20, label %if.merge.73

land.rhs.20:                                      ; preds = %if.cond.73
  %401 = srem i32 %394, 2
  %402 = icmp ne i32 %401, 0
  br i1 %402, label %if.then.73, label %if.merge.73

if.then.73:                                       ; preds = %land.rhs.20
  %403 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %396
  %404 = load i32, i32* %403, align 4
  %405 = mul i32 1, %404
  %406 = add i32 %397, %405
  br label %if.merge.73

if.merge.73:                                      ; preds = %if.then.73, %land.rhs.20, %if.cond.73
  %407 = phi i32 [ %397, %if.cond.73 ], [ %397, %land.rhs.20 ], [ %406, %if.then.73 ]
  %408 = sdiv i32 %395, 2
  %409 = sdiv i32 %394, 2
  %410 = add i32 %396, 1
  br label %while.cond.42

while.exit.42:                                    ; preds = %while.cond.42
  br label %if.cond.74

if.cond.74:                                       ; preds = %while.exit.42
  br i1 false, label %if.then.74, label %if.else.74

if.then.74:                                       ; preds = %if.cond.74
  br label %if.merge.74

if.else.74:                                       ; preds = %if.cond.74
  %411 = mul i32 %397, 2
  br label %while.cond.43

while.cond.43:                                    ; preds = %if.merge.75, %if.else.74
  %412 = phi i32 [ 65535, %if.else.74 ], [ %427, %if.merge.75 ]
  %413 = phi i32 [ %411, %if.else.74 ], [ %426, %if.merge.75 ]
  %414 = phi i32 [ 0, %if.else.74 ], [ %428, %if.merge.75 ]
  %415 = phi i32 [ 0, %if.else.74 ], [ %425, %if.merge.75 ]
  %416 = icmp slt i32 %414, 16
  br i1 %416, label %while.body.43, label %while.exit.43

while.body.43:                                    ; preds = %while.cond.43
  br label %if.cond.75

if.cond.75:                                       ; preds = %while.body.43
  %417 = srem i32 %413, 2
  %418 = icmp ne i32 %417, 0
  br i1 %418, label %land.rhs.21, label %if.merge.75

land.rhs.21:                                      ; preds = %if.cond.75
  %419 = srem i32 %412, 2
  %420 = icmp ne i32 %419, 0
  br i1 %420, label %if.then.75, label %if.merge.75

if.then.75:                                       ; preds = %land.rhs.21
  %421 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %414
  %422 = load i32, i32* %421, align 4
  %423 = mul i32 1, %422
  %424 = add i32 %415, %423
  br label %if.merge.75

if.merge.75:                                      ; preds = %if.then.75, %land.rhs.21, %if.cond.75
  %425 = phi i32 [ %415, %if.cond.75 ], [ %415, %land.rhs.21 ], [ %424, %if.then.75 ]
  %426 = sdiv i32 %413, 2
  %427 = sdiv i32 %412, 2
  %428 = add i32 %414, 1
  br label %while.cond.43

while.exit.43:                                    ; preds = %while.cond.43
  br label %if.merge.74

if.merge.74:                                      ; preds = %while.exit.43, %if.then.74
  %429 = phi i32 [ %394, %if.then.74 ], [ %412, %while.exit.43 ]
  %430 = phi i32 [ %395, %if.then.74 ], [ %413, %while.exit.43 ]
  %431 = phi i32 [ %396, %if.then.74 ], [ %414, %while.exit.43 ]
  %432 = phi i32 [ 0, %if.then.74 ], [ %415, %while.exit.43 ]
  br label %while.cond.40

while.exit.40:                                    ; preds = %while.cond.40
  br label %if.cond.76

if.cond.76:                                       ; preds = %while.exit.40
  br i1 false, label %if.then.76, label %if.else.76

if.then.76:                                       ; preds = %if.cond.76
  br label %if.cond.77

if.cond.77:                                       ; preds = %if.then.76
  br i1 undef, label %if.then.77, label %if.else.77

if.then.77:                                       ; preds = %if.cond.77
  br label %if.merge.77

if.else.77:                                       ; preds = %if.cond.77
  br label %if.merge.77

if.merge.77:                                      ; preds = %if.else.77, %if.then.77
  br label %if.merge.76

if.else.76:                                       ; preds = %if.cond.76
  br label %if.cond.78

if.cond.78:                                       ; preds = %if.else.76
  br i1 true, label %if.then.78, label %if.else.78

if.then.78:                                       ; preds = %if.cond.78
  br label %if.cond.79

if.cond.79:                                       ; preds = %if.then.78
  %433 = icmp sgt i32 %257, 32767
  br i1 %433, label %if.then.79, label %if.else.79

if.then.79:                                       ; preds = %if.cond.79
  %434 = sdiv i32 %257, 2
  %435 = add i32 %434, 65536
  %436 = sub i32 %435, 32768
  br label %if.merge.79

if.else.79:                                       ; preds = %if.cond.79
  %437 = sdiv i32 %257, 2
  br label %if.merge.79

if.merge.79:                                      ; preds = %if.else.79, %if.then.79
  %438 = phi i32 [ %434, %if.then.79 ], [ %257, %if.else.79 ]
  %439 = phi i32 [ %436, %if.then.79 ], [ %437, %if.else.79 ]
  br label %if.merge.78

if.else.78:                                       ; preds = %if.cond.78
  br label %if.merge.78

if.merge.78:                                      ; preds = %if.else.78, %if.merge.79
  %440 = phi i32 [ %438, %if.merge.79 ], [ %257, %if.else.78 ]
  %441 = phi i32 [ %439, %if.merge.79 ], [ %257, %if.else.78 ]
  br label %if.merge.76

if.merge.76:                                      ; preds = %if.merge.78, %if.merge.77
  %442 = phi i32 [ %257, %if.merge.77 ], [ %440, %if.merge.78 ]
  %443 = phi i32 [ undef, %if.merge.77 ], [ %441, %if.merge.78 ]
  br label %while.cond.34

while.exit.34:                                    ; preds = %while.cond.34
  br label %if.cond.80

if.cond.80:                                       ; preds = %while.exit.34
  br i1 false, label %if.then.80, label %if.else.80

if.then.80:                                       ; preds = %if.cond.80
  br label %if.cond.81

if.cond.81:                                       ; preds = %if.then.80
  br i1 undef, label %if.then.81, label %if.else.81

if.then.81:                                       ; preds = %if.cond.81
  br label %if.merge.81

if.else.81:                                       ; preds = %if.cond.81
  br label %if.merge.81

if.merge.81:                                      ; preds = %if.else.81, %if.then.81
  br label %if.merge.80

if.else.80:                                       ; preds = %if.cond.80
  br label %if.cond.82

if.cond.82:                                       ; preds = %if.else.80
  br i1 true, label %if.then.82, label %if.else.82

if.then.82:                                       ; preds = %if.cond.82
  br label %if.cond.83

if.cond.83:                                       ; preds = %if.then.82
  br i1 false, label %if.then.83, label %if.else.83

if.then.83:                                       ; preds = %if.cond.83
  br label %if.merge.83

if.else.83:                                       ; preds = %if.cond.83
  br label %if.merge.83

if.merge.83:                                      ; preds = %if.else.83, %if.then.83
  %444 = phi i32 [ undef, %if.then.83 ], [ %19, %if.else.83 ]
  br label %if.merge.82

if.else.82:                                       ; preds = %if.cond.82
  br label %if.merge.82

if.merge.82:                                      ; preds = %if.else.82, %if.merge.83
  %445 = phi i32 [ %444, %if.merge.83 ], [ %19, %if.else.82 ]
  br label %if.merge.80

if.merge.80:                                      ; preds = %if.merge.82, %if.merge.81
  %446 = phi i32 [ %19, %if.merge.81 ], [ %445, %if.merge.82 ]
  br label %while.cond.22

while.exit.22:                                    ; preds = %while.cond.22
  call void @putint(i32 %18)
  call void @putch(i32 10)
  br label %while.cond.44

while.cond.44:                                    ; preds = %while.exit.45, %while.exit.22
  %447 = phi i32 [ 0, %while.exit.22 ], [ %474, %while.exit.45 ]
  %448 = phi i32 [ 0, %while.exit.22 ], [ %475, %while.exit.45 ]
  %449 = phi i32 [ 0, %while.exit.22 ], [ %476, %while.exit.45 ]
  %450 = phi i32 [ 0, %while.exit.22 ], [ %477, %while.exit.45 ]
  %451 = phi i32 [ 0, %while.exit.22 ], [ %478, %while.exit.45 ]
  %452 = phi i32 [ 0, %while.exit.22 ], [ %479, %while.exit.45 ]
  %453 = phi i32 [ 0, %while.exit.22 ], [ %480, %while.exit.45 ]
  %454 = phi i32 [ 0, %while.exit.22 ], [ %481, %while.exit.45 ]
  %455 = phi i32 [ 0, %while.exit.22 ], [ %482, %while.exit.45 ]
  %456 = phi i32 [ 0, %while.exit.22 ], [ %483, %while.exit.45 ]
  %457 = phi i32 [ 0, %while.exit.22 ], [ %484, %while.exit.45 ]
  %458 = phi i32 [ 0, %while.exit.22 ], [ %485, %while.exit.45 ]
  %459 = phi i32 [ 0, %while.exit.22 ], [ %486, %while.exit.45 ]
  %460 = phi i32 [ 0, %while.exit.22 ], [ %487, %while.exit.45 ]
  %461 = phi i32 [ 0, %while.exit.22 ], [ %488, %while.exit.45 ]
  %462 = phi i32 [ 0, %while.exit.22 ], [ %489, %while.exit.45 ]
  %463 = phi i32 [ 0, %while.exit.22 ], [ %490, %while.exit.45 ]
  %464 = phi i32 [ 0, %while.exit.22 ], [ %491, %while.exit.45 ]
  %465 = phi i32 [ 0, %while.exit.22 ], [ %492, %while.exit.45 ]
  %466 = phi i32 [ 0, %while.exit.22 ], [ %493, %while.exit.45 ]
  %467 = phi i32 [ 0, %while.exit.22 ], [ %494, %while.exit.45 ]
  %468 = phi i32 [ 2, %while.exit.22 ], [ %930, %while.exit.45 ]
  %469 = phi i32 [ %21, %while.exit.22 ], [ %495, %while.exit.45 ]
  %470 = phi i32 [ %22, %while.exit.22 ], [ %496, %while.exit.45 ]
  %471 = phi i32 [ %23, %while.exit.22 ], [ %497, %while.exit.45 ]
  %472 = phi i32 [ %18, %while.exit.22 ], [ %492, %while.exit.45 ]
  %473 = icmp slt i32 %468, 16
  br i1 %473, label %while.body.44, label %while.exit.44

while.body.44:                                    ; preds = %while.cond.44
  br label %while.cond.45

while.cond.45:                                    ; preds = %if.merge.122, %while.body.44
  %474 = phi i32 [ %447, %while.body.44 ], [ %725, %if.merge.122 ]
  %475 = phi i32 [ %448, %while.body.44 ], [ %726, %if.merge.122 ]
  %476 = phi i32 [ %449, %while.body.44 ], [ %727, %if.merge.122 ]
  %477 = phi i32 [ %450, %while.body.44 ], [ %728, %if.merge.122 ]
  %478 = phi i32 [ %451, %while.body.44 ], [ %729, %if.merge.122 ]
  %479 = phi i32 [ %452, %while.body.44 ], [ %730, %if.merge.122 ]
  %480 = phi i32 [ %453, %while.body.44 ], [ %731, %if.merge.122 ]
  %481 = phi i32 [ %454, %while.body.44 ], [ %732, %if.merge.122 ]
  %482 = phi i32 [ %455, %while.body.44 ], [ %733, %if.merge.122 ]
  %483 = phi i32 [ %456, %while.body.44 ], [ %711, %if.merge.122 ]
  %484 = phi i32 [ %457, %while.body.44 ], [ %712, %if.merge.122 ]
  %485 = phi i32 [ %458, %while.body.44 ], [ %713, %if.merge.122 ]
  %486 = phi i32 [ %459, %while.body.44 ], [ %714, %if.merge.122 ]
  %487 = phi i32 [ %460, %while.body.44 ], [ %715, %if.merge.122 ]
  %488 = phi i32 [ %461, %while.body.44 ], [ %716, %if.merge.122 ]
  %489 = phi i32 [ %462, %while.body.44 ], [ %717, %if.merge.122 ]
  %490 = phi i32 [ %463, %while.body.44 ], [ %718, %if.merge.122 ]
  %491 = phi i32 [ %464, %while.body.44 ], [ %719, %if.merge.122 ]
  %492 = phi i32 [ 1, %while.body.44 ], [ %720, %if.merge.122 ]
  %493 = phi i32 [ %468, %while.body.44 ], [ %929, %if.merge.122 ]
  %494 = phi i32 [ 2, %while.body.44 ], [ %731, %if.merge.122 ]
  %495 = phi i32 [ %469, %while.body.44 ], [ 1, %if.merge.122 ]
  %496 = phi i32 [ %470, %while.body.44 ], [ %928, %if.merge.122 ]
  %497 = phi i32 [ %471, %while.body.44 ], [ %736, %if.merge.122 ]
  %498 = phi i32 [ %472, %while.body.44 ], [ %929, %if.merge.122 ]
  %499 = icmp sgt i32 %493, 0
  br i1 %499, label %while.body.45, label %while.exit.45

while.body.45:                                    ; preds = %while.cond.45
  br label %while.cond.46

while.cond.46:                                    ; preds = %if.merge.84, %while.body.45
  %500 = phi i32 [ 1, %while.body.45 ], [ 0, %if.merge.84 ]
  %501 = phi i32 [ %493, %while.body.45 ], [ %514, %if.merge.84 ]
  %502 = phi i32 [ 0, %while.body.45 ], [ %515, %if.merge.84 ]
  %503 = phi i32 [ 0, %while.body.45 ], [ %513, %if.merge.84 ]
  %504 = icmp slt i32 %502, 16
  br i1 %504, label %while.body.46, label %while.exit.46

while.body.46:                                    ; preds = %while.cond.46
  br label %if.cond.84

if.cond.84:                                       ; preds = %while.body.46
  %505 = srem i32 %501, 2
  %506 = icmp ne i32 %505, 0
  br i1 %506, label %land.rhs.22, label %if.merge.84

land.rhs.22:                                      ; preds = %if.cond.84
  %507 = srem i32 %500, 2
  %508 = icmp ne i32 %507, 0
  br i1 %508, label %if.then.84, label %if.merge.84

if.then.84:                                       ; preds = %land.rhs.22
  %509 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %502
  %510 = load i32, i32* %509, align 4
  %511 = mul i32 1, %510
  %512 = add i32 %503, %511
  br label %if.merge.84

if.merge.84:                                      ; preds = %if.then.84, %land.rhs.22, %if.cond.84
  %513 = phi i32 [ %503, %if.cond.84 ], [ %503, %land.rhs.22 ], [ %512, %if.then.84 ]
  %514 = sdiv i32 %501, 2
  %515 = add i32 %502, 1
  br label %while.cond.46

while.exit.46:                                    ; preds = %while.cond.46
  br label %if.cond.85

if.cond.85:                                       ; preds = %while.exit.46
  %516 = icmp ne i32 %503, 0
  br i1 %516, label %if.then.85, label %if.merge.85

if.then.85:                                       ; preds = %if.cond.85
  br label %while.cond.47

while.cond.47:                                    ; preds = %if.merge.100, %if.then.85
  %517 = phi i32 [ %483, %if.then.85 ], [ %628, %if.merge.100 ]
  %518 = phi i32 [ %484, %if.then.85 ], [ %629, %if.merge.100 ]
  %519 = phi i32 [ %485, %if.then.85 ], [ %630, %if.merge.100 ]
  %520 = phi i32 [ %486, %if.then.85 ], [ %620, %if.merge.100 ]
  %521 = phi i32 [ %487, %if.then.85 ], [ %621, %if.merge.100 ]
  %522 = phi i32 [ %488, %if.then.85 ], [ %622, %if.merge.100 ]
  %523 = phi i32 [ 0, %if.then.85 ], [ %623, %if.merge.100 ]
  %524 = phi i32 [ %494, %if.then.85 ], [ %710, %if.merge.100 ]
  %525 = phi i32 [ %492, %if.then.85 ], [ %630, %if.merge.100 ]
  %526 = phi i32 [ %500, %if.then.85 ], [ 1, %if.merge.100 ]
  %527 = phi i32 [ %501, %if.then.85 ], [ %709, %if.merge.100 ]
  %528 = phi i32 [ %502, %if.then.85 ], [ %633, %if.merge.100 ]
  %529 = phi i32 [ %503, %if.then.85 ], [ %710, %if.merge.100 ]
  %530 = icmp ne i32 %524, 0
  br i1 %530, label %while.body.47, label %while.exit.47

while.body.47:                                    ; preds = %while.cond.47
  br label %while.cond.48

while.cond.48:                                    ; preds = %if.merge.86, %while.body.47
  %531 = phi i32 [ 1, %while.body.47 ], [ 0, %if.merge.86 ]
  %532 = phi i32 [ %524, %while.body.47 ], [ %545, %if.merge.86 ]
  %533 = phi i32 [ 0, %while.body.47 ], [ %546, %if.merge.86 ]
  %534 = phi i32 [ 0, %while.body.47 ], [ %544, %if.merge.86 ]
  %535 = icmp slt i32 %533, 16
  br i1 %535, label %while.body.48, label %while.exit.48

while.body.48:                                    ; preds = %while.cond.48
  br label %if.cond.86

if.cond.86:                                       ; preds = %while.body.48
  %536 = srem i32 %532, 2
  %537 = icmp ne i32 %536, 0
  br i1 %537, label %land.rhs.23, label %if.merge.86

land.rhs.23:                                      ; preds = %if.cond.86
  %538 = srem i32 %531, 2
  %539 = icmp ne i32 %538, 0
  br i1 %539, label %if.then.86, label %if.merge.86

if.then.86:                                       ; preds = %land.rhs.23
  %540 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %533
  %541 = load i32, i32* %540, align 4
  %542 = mul i32 1, %541
  %543 = add i32 %534, %542
  br label %if.merge.86

if.merge.86:                                      ; preds = %if.then.86, %land.rhs.23, %if.cond.86
  %544 = phi i32 [ %534, %if.cond.86 ], [ %534, %land.rhs.23 ], [ %543, %if.then.86 ]
  %545 = sdiv i32 %532, 2
  %546 = add i32 %533, 1
  br label %while.cond.48

while.exit.48:                                    ; preds = %while.cond.48
  br label %if.cond.87

if.cond.87:                                       ; preds = %while.exit.48
  %547 = icmp ne i32 %534, 0
  br i1 %547, label %if.then.87, label %if.merge.87

if.then.87:                                       ; preds = %if.cond.87
  br label %while.cond.49

while.cond.49:                                    ; preds = %if.merge.92, %if.then.87
  %548 = phi i32 [ %520, %if.then.87 ], [ %559, %if.merge.92 ]
  %549 = phi i32 [ %525, %if.then.87 ], [ %619, %if.merge.92 ]
  %550 = phi i32 [ %523, %if.then.87 ], [ %559, %if.merge.92 ]
  %551 = phi i32 [ %531, %if.then.87 ], [ %616, %if.merge.92 ]
  %552 = phi i32 [ %532, %if.then.87 ], [ %617, %if.merge.92 ]
  %553 = phi i32 [ %533, %if.then.87 ], [ %618, %if.merge.92 ]
  %554 = phi i32 [ %534, %if.then.87 ], [ %619, %if.merge.92 ]
  %555 = icmp ne i32 %549, 0
  br i1 %555, label %while.body.49, label %while.exit.49

while.body.49:                                    ; preds = %while.cond.49
  br label %while.cond.50

while.cond.50:                                    ; preds = %if.merge.88, %while.body.49
  %556 = phi i32 [ %549, %while.body.49 ], [ %579, %if.merge.88 ]
  %557 = phi i32 [ %550, %while.body.49 ], [ %578, %if.merge.88 ]
  %558 = phi i32 [ 0, %while.body.49 ], [ %580, %if.merge.88 ]
  %559 = phi i32 [ 0, %while.body.49 ], [ %577, %if.merge.88 ]
  %560 = icmp slt i32 %558, 16
  br i1 %560, label %while.body.50, label %while.exit.50

while.body.50:                                    ; preds = %while.cond.50
  br label %if.cond.88

if.cond.88:                                       ; preds = %while.body.50
  %561 = srem i32 %557, 2
  %562 = icmp ne i32 %561, 0
  br i1 %562, label %if.then.88, label %if.else.88

if.then.88:                                       ; preds = %if.cond.88
  br label %if.cond.89

if.cond.89:                                       ; preds = %if.then.88
  %563 = srem i32 %556, 2
  %564 = icmp eq i32 %563, 0
  br i1 %564, label %if.then.89, label %if.merge.89

if.then.89:                                       ; preds = %if.cond.89
  %565 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %558
  %566 = load i32, i32* %565, align 4
  %567 = mul i32 1, %566
  %568 = add i32 %559, %567
  br label %if.merge.89

if.merge.89:                                      ; preds = %if.then.89, %if.cond.89
  %569 = phi i32 [ %559, %if.cond.89 ], [ %568, %if.then.89 ]
  br label %if.merge.88

if.else.88:                                       ; preds = %if.cond.88
  br label %if.cond.90

if.cond.90:                                       ; preds = %if.else.88
  %570 = srem i32 %556, 2
  %571 = icmp ne i32 %570, 0
  br i1 %571, label %if.then.90, label %if.merge.90

if.then.90:                                       ; preds = %if.cond.90
  %572 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %558
  %573 = load i32, i32* %572, align 4
  %574 = mul i32 1, %573
  %575 = add i32 %559, %574
  br label %if.merge.90

if.merge.90:                                      ; preds = %if.then.90, %if.cond.90
  %576 = phi i32 [ %559, %if.cond.90 ], [ %575, %if.then.90 ]
  br label %if.merge.88

if.merge.88:                                      ; preds = %if.merge.90, %if.merge.89
  %577 = phi i32 [ %569, %if.merge.89 ], [ %576, %if.merge.90 ]
  %578 = sdiv i32 %557, 2
  %579 = sdiv i32 %556, 2
  %580 = add i32 %558, 1
  br label %while.cond.50

while.exit.50:                                    ; preds = %while.cond.50
  br label %while.cond.51

while.cond.51:                                    ; preds = %if.merge.91, %while.exit.50
  %581 = phi i32 [ %549, %while.exit.50 ], [ %596, %if.merge.91 ]
  %582 = phi i32 [ %550, %while.exit.50 ], [ %595, %if.merge.91 ]
  %583 = phi i32 [ 0, %while.exit.50 ], [ %597, %if.merge.91 ]
  %584 = phi i32 [ 0, %while.exit.50 ], [ %594, %if.merge.91 ]
  %585 = icmp slt i32 %583, 16
  br i1 %585, label %while.body.51, label %while.exit.51

while.body.51:                                    ; preds = %while.cond.51
  br label %if.cond.91

if.cond.91:                                       ; preds = %while.body.51
  %586 = srem i32 %582, 2
  %587 = icmp ne i32 %586, 0
  br i1 %587, label %land.rhs.24, label %if.merge.91

land.rhs.24:                                      ; preds = %if.cond.91
  %588 = srem i32 %581, 2
  %589 = icmp ne i32 %588, 0
  br i1 %589, label %if.then.91, label %if.merge.91

if.then.91:                                       ; preds = %land.rhs.24
  %590 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %583
  %591 = load i32, i32* %590, align 4
  %592 = mul i32 1, %591
  %593 = add i32 %584, %592
  br label %if.merge.91

if.merge.91:                                      ; preds = %if.then.91, %land.rhs.24, %if.cond.91
  %594 = phi i32 [ %584, %if.cond.91 ], [ %584, %land.rhs.24 ], [ %593, %if.then.91 ]
  %595 = sdiv i32 %582, 2
  %596 = sdiv i32 %581, 2
  %597 = add i32 %583, 1
  br label %while.cond.51

while.exit.51:                                    ; preds = %while.cond.51
  br label %if.cond.92

if.cond.92:                                       ; preds = %while.exit.51
  br i1 false, label %if.then.92, label %if.else.92

if.then.92:                                       ; preds = %if.cond.92
  br label %if.merge.92

if.else.92:                                       ; preds = %if.cond.92
  %598 = mul i32 %584, 2
  br label %while.cond.52

while.cond.52:                                    ; preds = %if.merge.93, %if.else.92
  %599 = phi i32 [ 65535, %if.else.92 ], [ %614, %if.merge.93 ]
  %600 = phi i32 [ %598, %if.else.92 ], [ %613, %if.merge.93 ]
  %601 = phi i32 [ 0, %if.else.92 ], [ %615, %if.merge.93 ]
  %602 = phi i32 [ 0, %if.else.92 ], [ %612, %if.merge.93 ]
  %603 = icmp slt i32 %601, 16
  br i1 %603, label %while.body.52, label %while.exit.52

while.body.52:                                    ; preds = %while.cond.52
  br label %if.cond.93

if.cond.93:                                       ; preds = %while.body.52
  %604 = srem i32 %600, 2
  %605 = icmp ne i32 %604, 0
  br i1 %605, label %land.rhs.25, label %if.merge.93

land.rhs.25:                                      ; preds = %if.cond.93
  %606 = srem i32 %599, 2
  %607 = icmp ne i32 %606, 0
  br i1 %607, label %if.then.93, label %if.merge.93

if.then.93:                                       ; preds = %land.rhs.25
  %608 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %601
  %609 = load i32, i32* %608, align 4
  %610 = mul i32 1, %609
  %611 = add i32 %602, %610
  br label %if.merge.93

if.merge.93:                                      ; preds = %if.then.93, %land.rhs.25, %if.cond.93
  %612 = phi i32 [ %602, %if.cond.93 ], [ %602, %land.rhs.25 ], [ %611, %if.then.93 ]
  %613 = sdiv i32 %600, 2
  %614 = sdiv i32 %599, 2
  %615 = add i32 %601, 1
  br label %while.cond.52

while.exit.52:                                    ; preds = %while.cond.52
  br label %if.merge.92

if.merge.92:                                      ; preds = %while.exit.52, %if.then.92
  %616 = phi i32 [ %581, %if.then.92 ], [ %599, %while.exit.52 ]
  %617 = phi i32 [ %582, %if.then.92 ], [ %600, %while.exit.52 ]
  %618 = phi i32 [ %583, %if.then.92 ], [ %601, %while.exit.52 ]
  %619 = phi i32 [ 0, %if.then.92 ], [ %602, %while.exit.52 ]
  br label %while.cond.49

while.exit.49:                                    ; preds = %while.cond.49
  br label %if.merge.87

if.merge.87:                                      ; preds = %while.exit.49, %if.cond.87
  %620 = phi i32 [ %520, %if.cond.87 ], [ %548, %while.exit.49 ]
  %621 = phi i32 [ %521, %if.cond.87 ], [ %549, %while.exit.49 ]
  %622 = phi i32 [ %522, %if.cond.87 ], [ %550, %while.exit.49 ]
  %623 = phi i32 [ %523, %if.cond.87 ], [ %550, %while.exit.49 ]
  %624 = phi i32 [ %531, %if.cond.87 ], [ %551, %while.exit.49 ]
  %625 = phi i32 [ %532, %if.cond.87 ], [ %552, %while.exit.49 ]
  %626 = phi i32 [ %533, %if.cond.87 ], [ %553, %while.exit.49 ]
  %627 = phi i32 [ %534, %if.cond.87 ], [ %550, %while.exit.49 ]
  br label %while.cond.53

while.cond.53:                                    ; preds = %if.merge.98, %if.merge.87
  %628 = phi i32 [ %517, %if.merge.87 ], [ %639, %if.merge.98 ]
  %629 = phi i32 [ %525, %if.merge.87 ], [ %699, %if.merge.98 ]
  %630 = phi i32 [ %525, %if.merge.87 ], [ %639, %if.merge.98 ]
  %631 = phi i32 [ %624, %if.merge.87 ], [ %696, %if.merge.98 ]
  %632 = phi i32 [ %625, %if.merge.87 ], [ %697, %if.merge.98 ]
  %633 = phi i32 [ %626, %if.merge.87 ], [ %698, %if.merge.98 ]
  %634 = phi i32 [ %627, %if.merge.87 ], [ %699, %if.merge.98 ]
  %635 = icmp ne i32 %629, 0
  br i1 %635, label %while.body.53, label %while.exit.53

while.body.53:                                    ; preds = %while.cond.53
  br label %while.cond.54

while.cond.54:                                    ; preds = %if.merge.94, %while.body.53
  %636 = phi i32 [ %629, %while.body.53 ], [ %659, %if.merge.94 ]
  %637 = phi i32 [ %630, %while.body.53 ], [ %658, %if.merge.94 ]
  %638 = phi i32 [ 0, %while.body.53 ], [ %660, %if.merge.94 ]
  %639 = phi i32 [ 0, %while.body.53 ], [ %657, %if.merge.94 ]
  %640 = icmp slt i32 %638, 16
  br i1 %640, label %while.body.54, label %while.exit.54

while.body.54:                                    ; preds = %while.cond.54
  br label %if.cond.94

if.cond.94:                                       ; preds = %while.body.54
  %641 = srem i32 %637, 2
  %642 = icmp ne i32 %641, 0
  br i1 %642, label %if.then.94, label %if.else.94

if.then.94:                                       ; preds = %if.cond.94
  br label %if.cond.95

if.cond.95:                                       ; preds = %if.then.94
  %643 = srem i32 %636, 2
  %644 = icmp eq i32 %643, 0
  br i1 %644, label %if.then.95, label %if.merge.95

if.then.95:                                       ; preds = %if.cond.95
  %645 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %638
  %646 = load i32, i32* %645, align 4
  %647 = mul i32 1, %646
  %648 = add i32 %639, %647
  br label %if.merge.95

if.merge.95:                                      ; preds = %if.then.95, %if.cond.95
  %649 = phi i32 [ %639, %if.cond.95 ], [ %648, %if.then.95 ]
  br label %if.merge.94

if.else.94:                                       ; preds = %if.cond.94
  br label %if.cond.96

if.cond.96:                                       ; preds = %if.else.94
  %650 = srem i32 %636, 2
  %651 = icmp ne i32 %650, 0
  br i1 %651, label %if.then.96, label %if.merge.96

if.then.96:                                       ; preds = %if.cond.96
  %652 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %638
  %653 = load i32, i32* %652, align 4
  %654 = mul i32 1, %653
  %655 = add i32 %639, %654
  br label %if.merge.96

if.merge.96:                                      ; preds = %if.then.96, %if.cond.96
  %656 = phi i32 [ %639, %if.cond.96 ], [ %655, %if.then.96 ]
  br label %if.merge.94

if.merge.94:                                      ; preds = %if.merge.96, %if.merge.95
  %657 = phi i32 [ %649, %if.merge.95 ], [ %656, %if.merge.96 ]
  %658 = sdiv i32 %637, 2
  %659 = sdiv i32 %636, 2
  %660 = add i32 %638, 1
  br label %while.cond.54

while.exit.54:                                    ; preds = %while.cond.54
  br label %while.cond.55

while.cond.55:                                    ; preds = %if.merge.97, %while.exit.54
  %661 = phi i32 [ %629, %while.exit.54 ], [ %676, %if.merge.97 ]
  %662 = phi i32 [ %630, %while.exit.54 ], [ %675, %if.merge.97 ]
  %663 = phi i32 [ 0, %while.exit.54 ], [ %677, %if.merge.97 ]
  %664 = phi i32 [ 0, %while.exit.54 ], [ %674, %if.merge.97 ]
  %665 = icmp slt i32 %663, 16
  br i1 %665, label %while.body.55, label %while.exit.55

while.body.55:                                    ; preds = %while.cond.55
  br label %if.cond.97

if.cond.97:                                       ; preds = %while.body.55
  %666 = srem i32 %662, 2
  %667 = icmp ne i32 %666, 0
  br i1 %667, label %land.rhs.26, label %if.merge.97

land.rhs.26:                                      ; preds = %if.cond.97
  %668 = srem i32 %661, 2
  %669 = icmp ne i32 %668, 0
  br i1 %669, label %if.then.97, label %if.merge.97

if.then.97:                                       ; preds = %land.rhs.26
  %670 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %663
  %671 = load i32, i32* %670, align 4
  %672 = mul i32 1, %671
  %673 = add i32 %664, %672
  br label %if.merge.97

if.merge.97:                                      ; preds = %if.then.97, %land.rhs.26, %if.cond.97
  %674 = phi i32 [ %664, %if.cond.97 ], [ %664, %land.rhs.26 ], [ %673, %if.then.97 ]
  %675 = sdiv i32 %662, 2
  %676 = sdiv i32 %661, 2
  %677 = add i32 %663, 1
  br label %while.cond.55

while.exit.55:                                    ; preds = %while.cond.55
  br label %if.cond.98

if.cond.98:                                       ; preds = %while.exit.55
  br i1 false, label %if.then.98, label %if.else.98

if.then.98:                                       ; preds = %if.cond.98
  br label %if.merge.98

if.else.98:                                       ; preds = %if.cond.98
  %678 = mul i32 %664, 2
  br label %while.cond.56

while.cond.56:                                    ; preds = %if.merge.99, %if.else.98
  %679 = phi i32 [ 65535, %if.else.98 ], [ %694, %if.merge.99 ]
  %680 = phi i32 [ %678, %if.else.98 ], [ %693, %if.merge.99 ]
  %681 = phi i32 [ 0, %if.else.98 ], [ %695, %if.merge.99 ]
  %682 = phi i32 [ 0, %if.else.98 ], [ %692, %if.merge.99 ]
  %683 = icmp slt i32 %681, 16
  br i1 %683, label %while.body.56, label %while.exit.56

while.body.56:                                    ; preds = %while.cond.56
  br label %if.cond.99

if.cond.99:                                       ; preds = %while.body.56
  %684 = srem i32 %680, 2
  %685 = icmp ne i32 %684, 0
  br i1 %685, label %land.rhs.27, label %if.merge.99

land.rhs.27:                                      ; preds = %if.cond.99
  %686 = srem i32 %679, 2
  %687 = icmp ne i32 %686, 0
  br i1 %687, label %if.then.99, label %if.merge.99

if.then.99:                                       ; preds = %land.rhs.27
  %688 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %681
  %689 = load i32, i32* %688, align 4
  %690 = mul i32 1, %689
  %691 = add i32 %682, %690
  br label %if.merge.99

if.merge.99:                                      ; preds = %if.then.99, %land.rhs.27, %if.cond.99
  %692 = phi i32 [ %682, %if.cond.99 ], [ %682, %land.rhs.27 ], [ %691, %if.then.99 ]
  %693 = sdiv i32 %680, 2
  %694 = sdiv i32 %679, 2
  %695 = add i32 %681, 1
  br label %while.cond.56

while.exit.56:                                    ; preds = %while.cond.56
  br label %if.merge.98

if.merge.98:                                      ; preds = %while.exit.56, %if.then.98
  %696 = phi i32 [ %661, %if.then.98 ], [ %679, %while.exit.56 ]
  %697 = phi i32 [ %662, %if.then.98 ], [ %680, %while.exit.56 ]
  %698 = phi i32 [ %663, %if.then.98 ], [ %681, %while.exit.56 ]
  %699 = phi i32 [ 0, %if.then.98 ], [ %682, %while.exit.56 ]
  br label %while.cond.53

while.exit.53:                                    ; preds = %while.cond.53
  br label %if.cond.100

if.cond.100:                                      ; preds = %while.exit.53
  br i1 false, label %if.then.100, label %if.else.100

if.then.100:                                      ; preds = %if.cond.100
  br label %if.cond.101

if.cond.101:                                      ; preds = %if.then.100
  br i1 undef, label %if.then.101, label %if.else.101

if.then.101:                                      ; preds = %if.cond.101
  br label %if.merge.101

if.else.101:                                      ; preds = %if.cond.101
  br label %if.merge.101

if.merge.101:                                     ; preds = %if.else.101, %if.then.101
  br label %if.merge.100

if.else.100:                                      ; preds = %if.cond.100
  br label %if.cond.102

if.cond.102:                                      ; preds = %if.else.100
  br i1 true, label %if.then.102, label %if.else.102

if.then.102:                                      ; preds = %if.cond.102
  br label %if.cond.103

if.cond.103:                                      ; preds = %if.then.102
  %700 = icmp sgt i32 %524, 32767
  br i1 %700, label %if.then.103, label %if.else.103

if.then.103:                                      ; preds = %if.cond.103
  %701 = sdiv i32 %524, 2
  %702 = add i32 %701, 65536
  %703 = sub i32 %702, 32768
  br label %if.merge.103

if.else.103:                                      ; preds = %if.cond.103
  %704 = sdiv i32 %524, 2
  br label %if.merge.103

if.merge.103:                                     ; preds = %if.else.103, %if.then.103
  %705 = phi i32 [ %701, %if.then.103 ], [ %524, %if.else.103 ]
  %706 = phi i32 [ %703, %if.then.103 ], [ %704, %if.else.103 ]
  br label %if.merge.102

if.else.102:                                      ; preds = %if.cond.102
  br label %if.merge.102

if.merge.102:                                     ; preds = %if.else.102, %if.merge.103
  %707 = phi i32 [ %705, %if.merge.103 ], [ %524, %if.else.102 ]
  %708 = phi i32 [ %706, %if.merge.103 ], [ %524, %if.else.102 ]
  br label %if.merge.100

if.merge.100:                                     ; preds = %if.merge.102, %if.merge.101
  %709 = phi i32 [ %524, %if.merge.101 ], [ %707, %if.merge.102 ]
  %710 = phi i32 [ undef, %if.merge.101 ], [ %708, %if.merge.102 ]
  br label %while.cond.47

while.exit.47:                                    ; preds = %while.cond.47
  br label %if.merge.85

if.merge.85:                                      ; preds = %while.exit.47, %if.cond.85
  %711 = phi i32 [ %483, %if.cond.85 ], [ %517, %while.exit.47 ]
  %712 = phi i32 [ %484, %if.cond.85 ], [ %518, %while.exit.47 ]
  %713 = phi i32 [ %485, %if.cond.85 ], [ %519, %while.exit.47 ]
  %714 = phi i32 [ %486, %if.cond.85 ], [ %520, %while.exit.47 ]
  %715 = phi i32 [ %487, %if.cond.85 ], [ %521, %while.exit.47 ]
  %716 = phi i32 [ %488, %if.cond.85 ], [ %522, %while.exit.47 ]
  %717 = phi i32 [ %489, %if.cond.85 ], [ %523, %while.exit.47 ]
  %718 = phi i32 [ %490, %if.cond.85 ], [ %524, %while.exit.47 ]
  %719 = phi i32 [ %491, %if.cond.85 ], [ %525, %while.exit.47 ]
  %720 = phi i32 [ %492, %if.cond.85 ], [ %523, %while.exit.47 ]
  %721 = phi i32 [ %500, %if.cond.85 ], [ %526, %while.exit.47 ]
  %722 = phi i32 [ %501, %if.cond.85 ], [ %527, %while.exit.47 ]
  %723 = phi i32 [ %502, %if.cond.85 ], [ %528, %while.exit.47 ]
  %724 = phi i32 [ %503, %if.cond.85 ], [ %523, %while.exit.47 ]
  br label %while.cond.57

while.cond.57:                                    ; preds = %if.merge.118, %if.merge.85
  %725 = phi i32 [ %474, %if.merge.85 ], [ %836, %if.merge.118 ]
  %726 = phi i32 [ %475, %if.merge.85 ], [ %837, %if.merge.118 ]
  %727 = phi i32 [ %476, %if.merge.85 ], [ %838, %if.merge.118 ]
  %728 = phi i32 [ %477, %if.merge.85 ], [ %828, %if.merge.118 ]
  %729 = phi i32 [ %478, %if.merge.85 ], [ %829, %if.merge.118 ]
  %730 = phi i32 [ %479, %if.merge.85 ], [ %830, %if.merge.118 ]
  %731 = phi i32 [ 0, %if.merge.85 ], [ %831, %if.merge.118 ]
  %732 = phi i32 [ %494, %if.merge.85 ], [ %918, %if.merge.118 ]
  %733 = phi i32 [ %494, %if.merge.85 ], [ %838, %if.merge.118 ]
  %734 = phi i32 [ %721, %if.merge.85 ], [ 1, %if.merge.118 ]
  %735 = phi i32 [ %722, %if.merge.85 ], [ %917, %if.merge.118 ]
  %736 = phi i32 [ %723, %if.merge.85 ], [ %841, %if.merge.118 ]
  %737 = phi i32 [ %724, %if.merge.85 ], [ %918, %if.merge.118 ]
  %738 = icmp ne i32 %732, 0
  br i1 %738, label %while.body.57, label %while.exit.57

while.body.57:                                    ; preds = %while.cond.57
  br label %while.cond.58

while.cond.58:                                    ; preds = %if.merge.104, %while.body.57
  %739 = phi i32 [ 1, %while.body.57 ], [ 0, %if.merge.104 ]
  %740 = phi i32 [ %732, %while.body.57 ], [ %753, %if.merge.104 ]
  %741 = phi i32 [ 0, %while.body.57 ], [ %754, %if.merge.104 ]
  %742 = phi i32 [ 0, %while.body.57 ], [ %752, %if.merge.104 ]
  %743 = icmp slt i32 %741, 16
  br i1 %743, label %while.body.58, label %while.exit.58

while.body.58:                                    ; preds = %while.cond.58
  br label %if.cond.104

if.cond.104:                                      ; preds = %while.body.58
  %744 = srem i32 %740, 2
  %745 = icmp ne i32 %744, 0
  br i1 %745, label %land.rhs.28, label %if.merge.104

land.rhs.28:                                      ; preds = %if.cond.104
  %746 = srem i32 %739, 2
  %747 = icmp ne i32 %746, 0
  br i1 %747, label %if.then.104, label %if.merge.104

if.then.104:                                      ; preds = %land.rhs.28
  %748 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %741
  %749 = load i32, i32* %748, align 4
  %750 = mul i32 1, %749
  %751 = add i32 %742, %750
  br label %if.merge.104

if.merge.104:                                     ; preds = %if.then.104, %land.rhs.28, %if.cond.104
  %752 = phi i32 [ %742, %if.cond.104 ], [ %742, %land.rhs.28 ], [ %751, %if.then.104 ]
  %753 = sdiv i32 %740, 2
  %754 = add i32 %741, 1
  br label %while.cond.58

while.exit.58:                                    ; preds = %while.cond.58
  br label %if.cond.105

if.cond.105:                                      ; preds = %while.exit.58
  %755 = icmp ne i32 %742, 0
  br i1 %755, label %if.then.105, label %if.merge.105

if.then.105:                                      ; preds = %if.cond.105
  br label %while.cond.59

while.cond.59:                                    ; preds = %if.merge.110, %if.then.105
  %756 = phi i32 [ %728, %if.then.105 ], [ %767, %if.merge.110 ]
  %757 = phi i32 [ %733, %if.then.105 ], [ %827, %if.merge.110 ]
  %758 = phi i32 [ %731, %if.then.105 ], [ %767, %if.merge.110 ]
  %759 = phi i32 [ %739, %if.then.105 ], [ %824, %if.merge.110 ]
  %760 = phi i32 [ %740, %if.then.105 ], [ %825, %if.merge.110 ]
  %761 = phi i32 [ %741, %if.then.105 ], [ %826, %if.merge.110 ]
  %762 = phi i32 [ %742, %if.then.105 ], [ %827, %if.merge.110 ]
  %763 = icmp ne i32 %757, 0
  br i1 %763, label %while.body.59, label %while.exit.59

while.body.59:                                    ; preds = %while.cond.59
  br label %while.cond.60

while.cond.60:                                    ; preds = %if.merge.106, %while.body.59
  %764 = phi i32 [ %757, %while.body.59 ], [ %787, %if.merge.106 ]
  %765 = phi i32 [ %758, %while.body.59 ], [ %786, %if.merge.106 ]
  %766 = phi i32 [ 0, %while.body.59 ], [ %788, %if.merge.106 ]
  %767 = phi i32 [ 0, %while.body.59 ], [ %785, %if.merge.106 ]
  %768 = icmp slt i32 %766, 16
  br i1 %768, label %while.body.60, label %while.exit.60

while.body.60:                                    ; preds = %while.cond.60
  br label %if.cond.106

if.cond.106:                                      ; preds = %while.body.60
  %769 = srem i32 %765, 2
  %770 = icmp ne i32 %769, 0
  br i1 %770, label %if.then.106, label %if.else.106

if.then.106:                                      ; preds = %if.cond.106
  br label %if.cond.107

if.cond.107:                                      ; preds = %if.then.106
  %771 = srem i32 %764, 2
  %772 = icmp eq i32 %771, 0
  br i1 %772, label %if.then.107, label %if.merge.107

if.then.107:                                      ; preds = %if.cond.107
  %773 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %766
  %774 = load i32, i32* %773, align 4
  %775 = mul i32 1, %774
  %776 = add i32 %767, %775
  br label %if.merge.107

if.merge.107:                                     ; preds = %if.then.107, %if.cond.107
  %777 = phi i32 [ %767, %if.cond.107 ], [ %776, %if.then.107 ]
  br label %if.merge.106

if.else.106:                                      ; preds = %if.cond.106
  br label %if.cond.108

if.cond.108:                                      ; preds = %if.else.106
  %778 = srem i32 %764, 2
  %779 = icmp ne i32 %778, 0
  br i1 %779, label %if.then.108, label %if.merge.108

if.then.108:                                      ; preds = %if.cond.108
  %780 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %766
  %781 = load i32, i32* %780, align 4
  %782 = mul i32 1, %781
  %783 = add i32 %767, %782
  br label %if.merge.108

if.merge.108:                                     ; preds = %if.then.108, %if.cond.108
  %784 = phi i32 [ %767, %if.cond.108 ], [ %783, %if.then.108 ]
  br label %if.merge.106

if.merge.106:                                     ; preds = %if.merge.108, %if.merge.107
  %785 = phi i32 [ %777, %if.merge.107 ], [ %784, %if.merge.108 ]
  %786 = sdiv i32 %765, 2
  %787 = sdiv i32 %764, 2
  %788 = add i32 %766, 1
  br label %while.cond.60

while.exit.60:                                    ; preds = %while.cond.60
  br label %while.cond.61

while.cond.61:                                    ; preds = %if.merge.109, %while.exit.60
  %789 = phi i32 [ %757, %while.exit.60 ], [ %804, %if.merge.109 ]
  %790 = phi i32 [ %758, %while.exit.60 ], [ %803, %if.merge.109 ]
  %791 = phi i32 [ 0, %while.exit.60 ], [ %805, %if.merge.109 ]
  %792 = phi i32 [ 0, %while.exit.60 ], [ %802, %if.merge.109 ]
  %793 = icmp slt i32 %791, 16
  br i1 %793, label %while.body.61, label %while.exit.61

while.body.61:                                    ; preds = %while.cond.61
  br label %if.cond.109

if.cond.109:                                      ; preds = %while.body.61
  %794 = srem i32 %790, 2
  %795 = icmp ne i32 %794, 0
  br i1 %795, label %land.rhs.29, label %if.merge.109

land.rhs.29:                                      ; preds = %if.cond.109
  %796 = srem i32 %789, 2
  %797 = icmp ne i32 %796, 0
  br i1 %797, label %if.then.109, label %if.merge.109

if.then.109:                                      ; preds = %land.rhs.29
  %798 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %791
  %799 = load i32, i32* %798, align 4
  %800 = mul i32 1, %799
  %801 = add i32 %792, %800
  br label %if.merge.109

if.merge.109:                                     ; preds = %if.then.109, %land.rhs.29, %if.cond.109
  %802 = phi i32 [ %792, %if.cond.109 ], [ %792, %land.rhs.29 ], [ %801, %if.then.109 ]
  %803 = sdiv i32 %790, 2
  %804 = sdiv i32 %789, 2
  %805 = add i32 %791, 1
  br label %while.cond.61

while.exit.61:                                    ; preds = %while.cond.61
  br label %if.cond.110

if.cond.110:                                      ; preds = %while.exit.61
  br i1 false, label %if.then.110, label %if.else.110

if.then.110:                                      ; preds = %if.cond.110
  br label %if.merge.110

if.else.110:                                      ; preds = %if.cond.110
  %806 = mul i32 %792, 2
  br label %while.cond.62

while.cond.62:                                    ; preds = %if.merge.111, %if.else.110
  %807 = phi i32 [ 65535, %if.else.110 ], [ %822, %if.merge.111 ]
  %808 = phi i32 [ %806, %if.else.110 ], [ %821, %if.merge.111 ]
  %809 = phi i32 [ 0, %if.else.110 ], [ %823, %if.merge.111 ]
  %810 = phi i32 [ 0, %if.else.110 ], [ %820, %if.merge.111 ]
  %811 = icmp slt i32 %809, 16
  br i1 %811, label %while.body.62, label %while.exit.62

while.body.62:                                    ; preds = %while.cond.62
  br label %if.cond.111

if.cond.111:                                      ; preds = %while.body.62
  %812 = srem i32 %808, 2
  %813 = icmp ne i32 %812, 0
  br i1 %813, label %land.rhs.30, label %if.merge.111

land.rhs.30:                                      ; preds = %if.cond.111
  %814 = srem i32 %807, 2
  %815 = icmp ne i32 %814, 0
  br i1 %815, label %if.then.111, label %if.merge.111

if.then.111:                                      ; preds = %land.rhs.30
  %816 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %809
  %817 = load i32, i32* %816, align 4
  %818 = mul i32 1, %817
  %819 = add i32 %810, %818
  br label %if.merge.111

if.merge.111:                                     ; preds = %if.then.111, %land.rhs.30, %if.cond.111
  %820 = phi i32 [ %810, %if.cond.111 ], [ %810, %land.rhs.30 ], [ %819, %if.then.111 ]
  %821 = sdiv i32 %808, 2
  %822 = sdiv i32 %807, 2
  %823 = add i32 %809, 1
  br label %while.cond.62

while.exit.62:                                    ; preds = %while.cond.62
  br label %if.merge.110

if.merge.110:                                     ; preds = %while.exit.62, %if.then.110
  %824 = phi i32 [ %789, %if.then.110 ], [ %807, %while.exit.62 ]
  %825 = phi i32 [ %790, %if.then.110 ], [ %808, %while.exit.62 ]
  %826 = phi i32 [ %791, %if.then.110 ], [ %809, %while.exit.62 ]
  %827 = phi i32 [ 0, %if.then.110 ], [ %810, %while.exit.62 ]
  br label %while.cond.59

while.exit.59:                                    ; preds = %while.cond.59
  br label %if.merge.105

if.merge.105:                                     ; preds = %while.exit.59, %if.cond.105
  %828 = phi i32 [ %728, %if.cond.105 ], [ %756, %while.exit.59 ]
  %829 = phi i32 [ %729, %if.cond.105 ], [ %757, %while.exit.59 ]
  %830 = phi i32 [ %730, %if.cond.105 ], [ %758, %while.exit.59 ]
  %831 = phi i32 [ %731, %if.cond.105 ], [ %758, %while.exit.59 ]
  %832 = phi i32 [ %739, %if.cond.105 ], [ %759, %while.exit.59 ]
  %833 = phi i32 [ %740, %if.cond.105 ], [ %760, %while.exit.59 ]
  %834 = phi i32 [ %741, %if.cond.105 ], [ %761, %while.exit.59 ]
  %835 = phi i32 [ %742, %if.cond.105 ], [ %758, %while.exit.59 ]
  br label %while.cond.63

while.cond.63:                                    ; preds = %if.merge.116, %if.merge.105
  %836 = phi i32 [ %725, %if.merge.105 ], [ %847, %if.merge.116 ]
  %837 = phi i32 [ %733, %if.merge.105 ], [ %907, %if.merge.116 ]
  %838 = phi i32 [ %733, %if.merge.105 ], [ %847, %if.merge.116 ]
  %839 = phi i32 [ %832, %if.merge.105 ], [ %904, %if.merge.116 ]
  %840 = phi i32 [ %833, %if.merge.105 ], [ %905, %if.merge.116 ]
  %841 = phi i32 [ %834, %if.merge.105 ], [ %906, %if.merge.116 ]
  %842 = phi i32 [ %835, %if.merge.105 ], [ %907, %if.merge.116 ]
  %843 = icmp ne i32 %837, 0
  br i1 %843, label %while.body.63, label %while.exit.63

while.body.63:                                    ; preds = %while.cond.63
  br label %while.cond.64

while.cond.64:                                    ; preds = %if.merge.112, %while.body.63
  %844 = phi i32 [ %837, %while.body.63 ], [ %867, %if.merge.112 ]
  %845 = phi i32 [ %838, %while.body.63 ], [ %866, %if.merge.112 ]
  %846 = phi i32 [ 0, %while.body.63 ], [ %868, %if.merge.112 ]
  %847 = phi i32 [ 0, %while.body.63 ], [ %865, %if.merge.112 ]
  %848 = icmp slt i32 %846, 16
  br i1 %848, label %while.body.64, label %while.exit.64

while.body.64:                                    ; preds = %while.cond.64
  br label %if.cond.112

if.cond.112:                                      ; preds = %while.body.64
  %849 = srem i32 %845, 2
  %850 = icmp ne i32 %849, 0
  br i1 %850, label %if.then.112, label %if.else.112

if.then.112:                                      ; preds = %if.cond.112
  br label %if.cond.113

if.cond.113:                                      ; preds = %if.then.112
  %851 = srem i32 %844, 2
  %852 = icmp eq i32 %851, 0
  br i1 %852, label %if.then.113, label %if.merge.113

if.then.113:                                      ; preds = %if.cond.113
  %853 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %846
  %854 = load i32, i32* %853, align 4
  %855 = mul i32 1, %854
  %856 = add i32 %847, %855
  br label %if.merge.113

if.merge.113:                                     ; preds = %if.then.113, %if.cond.113
  %857 = phi i32 [ %847, %if.cond.113 ], [ %856, %if.then.113 ]
  br label %if.merge.112

if.else.112:                                      ; preds = %if.cond.112
  br label %if.cond.114

if.cond.114:                                      ; preds = %if.else.112
  %858 = srem i32 %844, 2
  %859 = icmp ne i32 %858, 0
  br i1 %859, label %if.then.114, label %if.merge.114

if.then.114:                                      ; preds = %if.cond.114
  %860 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %846
  %861 = load i32, i32* %860, align 4
  %862 = mul i32 1, %861
  %863 = add i32 %847, %862
  br label %if.merge.114

if.merge.114:                                     ; preds = %if.then.114, %if.cond.114
  %864 = phi i32 [ %847, %if.cond.114 ], [ %863, %if.then.114 ]
  br label %if.merge.112

if.merge.112:                                     ; preds = %if.merge.114, %if.merge.113
  %865 = phi i32 [ %857, %if.merge.113 ], [ %864, %if.merge.114 ]
  %866 = sdiv i32 %845, 2
  %867 = sdiv i32 %844, 2
  %868 = add i32 %846, 1
  br label %while.cond.64

while.exit.64:                                    ; preds = %while.cond.64
  br label %while.cond.65

while.cond.65:                                    ; preds = %if.merge.115, %while.exit.64
  %869 = phi i32 [ %837, %while.exit.64 ], [ %884, %if.merge.115 ]
  %870 = phi i32 [ %838, %while.exit.64 ], [ %883, %if.merge.115 ]
  %871 = phi i32 [ 0, %while.exit.64 ], [ %885, %if.merge.115 ]
  %872 = phi i32 [ 0, %while.exit.64 ], [ %882, %if.merge.115 ]
  %873 = icmp slt i32 %871, 16
  br i1 %873, label %while.body.65, label %while.exit.65

while.body.65:                                    ; preds = %while.cond.65
  br label %if.cond.115

if.cond.115:                                      ; preds = %while.body.65
  %874 = srem i32 %870, 2
  %875 = icmp ne i32 %874, 0
  br i1 %875, label %land.rhs.31, label %if.merge.115

land.rhs.31:                                      ; preds = %if.cond.115
  %876 = srem i32 %869, 2
  %877 = icmp ne i32 %876, 0
  br i1 %877, label %if.then.115, label %if.merge.115

if.then.115:                                      ; preds = %land.rhs.31
  %878 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %871
  %879 = load i32, i32* %878, align 4
  %880 = mul i32 1, %879
  %881 = add i32 %872, %880
  br label %if.merge.115

if.merge.115:                                     ; preds = %if.then.115, %land.rhs.31, %if.cond.115
  %882 = phi i32 [ %872, %if.cond.115 ], [ %872, %land.rhs.31 ], [ %881, %if.then.115 ]
  %883 = sdiv i32 %870, 2
  %884 = sdiv i32 %869, 2
  %885 = add i32 %871, 1
  br label %while.cond.65

while.exit.65:                                    ; preds = %while.cond.65
  br label %if.cond.116

if.cond.116:                                      ; preds = %while.exit.65
  br i1 false, label %if.then.116, label %if.else.116

if.then.116:                                      ; preds = %if.cond.116
  br label %if.merge.116

if.else.116:                                      ; preds = %if.cond.116
  %886 = mul i32 %872, 2
  br label %while.cond.66

while.cond.66:                                    ; preds = %if.merge.117, %if.else.116
  %887 = phi i32 [ 65535, %if.else.116 ], [ %902, %if.merge.117 ]
  %888 = phi i32 [ %886, %if.else.116 ], [ %901, %if.merge.117 ]
  %889 = phi i32 [ 0, %if.else.116 ], [ %903, %if.merge.117 ]
  %890 = phi i32 [ 0, %if.else.116 ], [ %900, %if.merge.117 ]
  %891 = icmp slt i32 %889, 16
  br i1 %891, label %while.body.66, label %while.exit.66

while.body.66:                                    ; preds = %while.cond.66
  br label %if.cond.117

if.cond.117:                                      ; preds = %while.body.66
  %892 = srem i32 %888, 2
  %893 = icmp ne i32 %892, 0
  br i1 %893, label %land.rhs.32, label %if.merge.117

land.rhs.32:                                      ; preds = %if.cond.117
  %894 = srem i32 %887, 2
  %895 = icmp ne i32 %894, 0
  br i1 %895, label %if.then.117, label %if.merge.117

if.then.117:                                      ; preds = %land.rhs.32
  %896 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %889
  %897 = load i32, i32* %896, align 4
  %898 = mul i32 1, %897
  %899 = add i32 %890, %898
  br label %if.merge.117

if.merge.117:                                     ; preds = %if.then.117, %land.rhs.32, %if.cond.117
  %900 = phi i32 [ %890, %if.cond.117 ], [ %890, %land.rhs.32 ], [ %899, %if.then.117 ]
  %901 = sdiv i32 %888, 2
  %902 = sdiv i32 %887, 2
  %903 = add i32 %889, 1
  br label %while.cond.66

while.exit.66:                                    ; preds = %while.cond.66
  br label %if.merge.116

if.merge.116:                                     ; preds = %while.exit.66, %if.then.116
  %904 = phi i32 [ %869, %if.then.116 ], [ %887, %while.exit.66 ]
  %905 = phi i32 [ %870, %if.then.116 ], [ %888, %while.exit.66 ]
  %906 = phi i32 [ %871, %if.then.116 ], [ %889, %while.exit.66 ]
  %907 = phi i32 [ 0, %if.then.116 ], [ %890, %while.exit.66 ]
  br label %while.cond.63

while.exit.63:                                    ; preds = %while.cond.63
  br label %if.cond.118

if.cond.118:                                      ; preds = %while.exit.63
  br i1 false, label %if.then.118, label %if.else.118

if.then.118:                                      ; preds = %if.cond.118
  br label %if.cond.119

if.cond.119:                                      ; preds = %if.then.118
  br i1 undef, label %if.then.119, label %if.else.119

if.then.119:                                      ; preds = %if.cond.119
  br label %if.merge.119

if.else.119:                                      ; preds = %if.cond.119
  br label %if.merge.119

if.merge.119:                                     ; preds = %if.else.119, %if.then.119
  br label %if.merge.118

if.else.118:                                      ; preds = %if.cond.118
  br label %if.cond.120

if.cond.120:                                      ; preds = %if.else.118
  br i1 true, label %if.then.120, label %if.else.120

if.then.120:                                      ; preds = %if.cond.120
  br label %if.cond.121

if.cond.121:                                      ; preds = %if.then.120
  %908 = icmp sgt i32 %732, 32767
  br i1 %908, label %if.then.121, label %if.else.121

if.then.121:                                      ; preds = %if.cond.121
  %909 = sdiv i32 %732, 2
  %910 = add i32 %909, 65536
  %911 = sub i32 %910, 32768
  br label %if.merge.121

if.else.121:                                      ; preds = %if.cond.121
  %912 = sdiv i32 %732, 2
  br label %if.merge.121

if.merge.121:                                     ; preds = %if.else.121, %if.then.121
  %913 = phi i32 [ %909, %if.then.121 ], [ %732, %if.else.121 ]
  %914 = phi i32 [ %911, %if.then.121 ], [ %912, %if.else.121 ]
  br label %if.merge.120

if.else.120:                                      ; preds = %if.cond.120
  br label %if.merge.120

if.merge.120:                                     ; preds = %if.else.120, %if.merge.121
  %915 = phi i32 [ %913, %if.merge.121 ], [ %732, %if.else.120 ]
  %916 = phi i32 [ %914, %if.merge.121 ], [ %732, %if.else.120 ]
  br label %if.merge.118

if.merge.118:                                     ; preds = %if.merge.120, %if.merge.119
  %917 = phi i32 [ %732, %if.merge.119 ], [ %915, %if.merge.120 ]
  %918 = phi i32 [ undef, %if.merge.119 ], [ %916, %if.merge.120 ]
  br label %while.cond.57

while.exit.57:                                    ; preds = %while.cond.57
  br label %if.cond.122

if.cond.122:                                      ; preds = %while.exit.57
  br i1 false, label %if.then.122, label %if.else.122

if.then.122:                                      ; preds = %if.cond.122
  br label %if.cond.123

if.cond.123:                                      ; preds = %if.then.122
  br i1 undef, label %if.then.123, label %if.else.123

if.then.123:                                      ; preds = %if.cond.123
  br label %if.merge.123

if.else.123:                                      ; preds = %if.cond.123
  br label %if.merge.123

if.merge.123:                                     ; preds = %if.else.123, %if.then.123
  br label %if.merge.122

if.else.122:                                      ; preds = %if.cond.122
  br label %if.cond.124

if.cond.124:                                      ; preds = %if.else.122
  br i1 true, label %if.then.124, label %if.else.124

if.then.124:                                      ; preds = %if.cond.124
  br label %if.cond.125

if.cond.125:                                      ; preds = %if.then.124
  %919 = icmp sgt i32 %493, 32767
  br i1 %919, label %if.then.125, label %if.else.125

if.then.125:                                      ; preds = %if.cond.125
  %920 = sdiv i32 %493, 2
  %921 = add i32 %920, 65536
  %922 = sub i32 %921, 32768
  br label %if.merge.125

if.else.125:                                      ; preds = %if.cond.125
  %923 = sdiv i32 %493, 2
  br label %if.merge.125

if.merge.125:                                     ; preds = %if.else.125, %if.then.125
  %924 = phi i32 [ %920, %if.then.125 ], [ %493, %if.else.125 ]
  %925 = phi i32 [ %922, %if.then.125 ], [ %923, %if.else.125 ]
  br label %if.merge.124

if.else.124:                                      ; preds = %if.cond.124
  br label %if.merge.124

if.merge.124:                                     ; preds = %if.else.124, %if.merge.125
  %926 = phi i32 [ %924, %if.merge.125 ], [ %493, %if.else.124 ]
  %927 = phi i32 [ %925, %if.merge.125 ], [ %493, %if.else.124 ]
  br label %if.merge.122

if.merge.122:                                     ; preds = %if.merge.124, %if.merge.123
  %928 = phi i32 [ %493, %if.merge.123 ], [ %926, %if.merge.124 ]
  %929 = phi i32 [ undef, %if.merge.123 ], [ %927, %if.merge.124 ]
  br label %while.cond.45

while.exit.45:                                    ; preds = %while.cond.45
  call void @putint(i32 %492)
  call void @putch(i32 10)
  %930 = add i32 %468, 1
  br label %while.cond.44

while.exit.44:                                    ; preds = %while.cond.44
  br label %while.cond.67

while.cond.67:                                    ; preds = %if.merge.168, %while.exit.44
  %931 = phi i32 [ 0, %while.exit.44 ], [ %958, %if.merge.168 ]
  %932 = phi i32 [ 0, %while.exit.44 ], [ %959, %if.merge.168 ]
  %933 = phi i32 [ 0, %while.exit.44 ], [ %960, %if.merge.168 ]
  %934 = phi i32 [ 0, %while.exit.44 ], [ %961, %if.merge.168 ]
  %935 = phi i32 [ 0, %while.exit.44 ], [ %962, %if.merge.168 ]
  %936 = phi i32 [ 0, %while.exit.44 ], [ %963, %if.merge.168 ]
  %937 = phi i32 [ 0, %while.exit.44 ], [ %964, %if.merge.168 ]
  %938 = phi i32 [ 0, %while.exit.44 ], [ %965, %if.merge.168 ]
  %939 = phi i32 [ 0, %while.exit.44 ], [ %966, %if.merge.168 ]
  %940 = phi i32 [ 0, %while.exit.44 ], [ %967, %if.merge.168 ]
  %941 = phi i32 [ 0, %while.exit.44 ], [ %968, %if.merge.168 ]
  %942 = phi i32 [ 0, %while.exit.44 ], [ %969, %if.merge.168 ]
  %943 = phi i32 [ 0, %while.exit.44 ], [ %970, %if.merge.168 ]
  %944 = phi i32 [ 0, %while.exit.44 ], [ %971, %if.merge.168 ]
  %945 = phi i32 [ 0, %while.exit.44 ], [ %972, %if.merge.168 ]
  %946 = phi i32 [ 0, %while.exit.44 ], [ %973, %if.merge.168 ]
  %947 = phi i32 [ 0, %while.exit.44 ], [ %974, %if.merge.168 ]
  %948 = phi i32 [ 0, %while.exit.44 ], [ %975, %if.merge.168 ]
  %949 = phi i32 [ 0, %while.exit.44 ], [ %976, %if.merge.168 ]
  %950 = phi i32 [ 0, %while.exit.44 ], [ %977, %if.merge.168 ]
  %951 = phi i32 [ 0, %while.exit.44 ], [ %978, %if.merge.168 ]
  %952 = phi i32 [ 0, %while.exit.44 ], [ %1417, %if.merge.168 ]
  %953 = phi i32 [ %469, %while.exit.44 ], [ %979, %if.merge.168 ]
  %954 = phi i32 [ %470, %while.exit.44 ], [ %980, %if.merge.168 ]
  %955 = phi i32 [ %471, %while.exit.44 ], [ %981, %if.merge.168 ]
  %956 = phi i32 [ %472, %while.exit.44 ], [ %976, %if.merge.168 ]
  %957 = icmp slt i32 %952, 16
  br i1 %957, label %while.body.67, label %while.exit.67

while.body.67:                                    ; preds = %while.cond.67
  br label %while.cond.68

while.cond.68:                                    ; preds = %if.merge.164, %while.body.67
  %958 = phi i32 [ %931, %while.body.67 ], [ %1209, %if.merge.164 ]
  %959 = phi i32 [ %932, %while.body.67 ], [ %1210, %if.merge.164 ]
  %960 = phi i32 [ %933, %while.body.67 ], [ %1211, %if.merge.164 ]
  %961 = phi i32 [ %934, %while.body.67 ], [ %1212, %if.merge.164 ]
  %962 = phi i32 [ %935, %while.body.67 ], [ %1213, %if.merge.164 ]
  %963 = phi i32 [ %936, %while.body.67 ], [ %1214, %if.merge.164 ]
  %964 = phi i32 [ %937, %while.body.67 ], [ %1215, %if.merge.164 ]
  %965 = phi i32 [ %938, %while.body.67 ], [ %1216, %if.merge.164 ]
  %966 = phi i32 [ %939, %while.body.67 ], [ %1217, %if.merge.164 ]
  %967 = phi i32 [ %940, %while.body.67 ], [ %1195, %if.merge.164 ]
  %968 = phi i32 [ %941, %while.body.67 ], [ %1196, %if.merge.164 ]
  %969 = phi i32 [ %942, %while.body.67 ], [ %1197, %if.merge.164 ]
  %970 = phi i32 [ %943, %while.body.67 ], [ %1198, %if.merge.164 ]
  %971 = phi i32 [ %944, %while.body.67 ], [ %1199, %if.merge.164 ]
  %972 = phi i32 [ %945, %while.body.67 ], [ %1200, %if.merge.164 ]
  %973 = phi i32 [ %946, %while.body.67 ], [ %1201, %if.merge.164 ]
  %974 = phi i32 [ %947, %while.body.67 ], [ %1202, %if.merge.164 ]
  %975 = phi i32 [ %948, %while.body.67 ], [ %1203, %if.merge.164 ]
  %976 = phi i32 [ 1, %while.body.67 ], [ %1204, %if.merge.164 ]
  %977 = phi i32 [ %952, %while.body.67 ], [ %1413, %if.merge.164 ]
  %978 = phi i32 [ 2, %while.body.67 ], [ %1215, %if.merge.164 ]
  %979 = phi i32 [ %953, %while.body.67 ], [ 1, %if.merge.164 ]
  %980 = phi i32 [ %954, %while.body.67 ], [ %1412, %if.merge.164 ]
  %981 = phi i32 [ %955, %while.body.67 ], [ %1220, %if.merge.164 ]
  %982 = phi i32 [ %956, %while.body.67 ], [ %1413, %if.merge.164 ]
  %983 = icmp sgt i32 %977, 0
  br i1 %983, label %while.body.68, label %while.exit.68

while.body.68:                                    ; preds = %while.cond.68
  br label %while.cond.69

while.cond.69:                                    ; preds = %if.merge.126, %while.body.68
  %984 = phi i32 [ 1, %while.body.68 ], [ 0, %if.merge.126 ]
  %985 = phi i32 [ %977, %while.body.68 ], [ %998, %if.merge.126 ]
  %986 = phi i32 [ 0, %while.body.68 ], [ %999, %if.merge.126 ]
  %987 = phi i32 [ 0, %while.body.68 ], [ %997, %if.merge.126 ]
  %988 = icmp slt i32 %986, 16
  br i1 %988, label %while.body.69, label %while.exit.69

while.body.69:                                    ; preds = %while.cond.69
  br label %if.cond.126

if.cond.126:                                      ; preds = %while.body.69
  %989 = srem i32 %985, 2
  %990 = icmp ne i32 %989, 0
  br i1 %990, label %land.rhs.33, label %if.merge.126

land.rhs.33:                                      ; preds = %if.cond.126
  %991 = srem i32 %984, 2
  %992 = icmp ne i32 %991, 0
  br i1 %992, label %if.then.126, label %if.merge.126

if.then.126:                                      ; preds = %land.rhs.33
  %993 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %986
  %994 = load i32, i32* %993, align 4
  %995 = mul i32 1, %994
  %996 = add i32 %987, %995
  br label %if.merge.126

if.merge.126:                                     ; preds = %if.then.126, %land.rhs.33, %if.cond.126
  %997 = phi i32 [ %987, %if.cond.126 ], [ %987, %land.rhs.33 ], [ %996, %if.then.126 ]
  %998 = sdiv i32 %985, 2
  %999 = add i32 %986, 1
  br label %while.cond.69

while.exit.69:                                    ; preds = %while.cond.69
  br label %if.cond.127

if.cond.127:                                      ; preds = %while.exit.69
  %1000 = icmp ne i32 %987, 0
  br i1 %1000, label %if.then.127, label %if.merge.127

if.then.127:                                      ; preds = %if.cond.127
  br label %while.cond.70

while.cond.70:                                    ; preds = %if.merge.142, %if.then.127
  %1001 = phi i32 [ %967, %if.then.127 ], [ %1112, %if.merge.142 ]
  %1002 = phi i32 [ %968, %if.then.127 ], [ %1113, %if.merge.142 ]
  %1003 = phi i32 [ %969, %if.then.127 ], [ %1114, %if.merge.142 ]
  %1004 = phi i32 [ %970, %if.then.127 ], [ %1104, %if.merge.142 ]
  %1005 = phi i32 [ %971, %if.then.127 ], [ %1105, %if.merge.142 ]
  %1006 = phi i32 [ %972, %if.then.127 ], [ %1106, %if.merge.142 ]
  %1007 = phi i32 [ 0, %if.then.127 ], [ %1107, %if.merge.142 ]
  %1008 = phi i32 [ %978, %if.then.127 ], [ %1194, %if.merge.142 ]
  %1009 = phi i32 [ %976, %if.then.127 ], [ %1114, %if.merge.142 ]
  %1010 = phi i32 [ %984, %if.then.127 ], [ 1, %if.merge.142 ]
  %1011 = phi i32 [ %985, %if.then.127 ], [ %1193, %if.merge.142 ]
  %1012 = phi i32 [ %986, %if.then.127 ], [ %1117, %if.merge.142 ]
  %1013 = phi i32 [ %987, %if.then.127 ], [ %1194, %if.merge.142 ]
  %1014 = icmp ne i32 %1008, 0
  br i1 %1014, label %while.body.70, label %while.exit.70

while.body.70:                                    ; preds = %while.cond.70
  br label %while.cond.71

while.cond.71:                                    ; preds = %if.merge.128, %while.body.70
  %1015 = phi i32 [ 1, %while.body.70 ], [ 0, %if.merge.128 ]
  %1016 = phi i32 [ %1008, %while.body.70 ], [ %1029, %if.merge.128 ]
  %1017 = phi i32 [ 0, %while.body.70 ], [ %1030, %if.merge.128 ]
  %1018 = phi i32 [ 0, %while.body.70 ], [ %1028, %if.merge.128 ]
  %1019 = icmp slt i32 %1017, 16
  br i1 %1019, label %while.body.71, label %while.exit.71

while.body.71:                                    ; preds = %while.cond.71
  br label %if.cond.128

if.cond.128:                                      ; preds = %while.body.71
  %1020 = srem i32 %1016, 2
  %1021 = icmp ne i32 %1020, 0
  br i1 %1021, label %land.rhs.34, label %if.merge.128

land.rhs.34:                                      ; preds = %if.cond.128
  %1022 = srem i32 %1015, 2
  %1023 = icmp ne i32 %1022, 0
  br i1 %1023, label %if.then.128, label %if.merge.128

if.then.128:                                      ; preds = %land.rhs.34
  %1024 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1017
  %1025 = load i32, i32* %1024, align 4
  %1026 = mul i32 1, %1025
  %1027 = add i32 %1018, %1026
  br label %if.merge.128

if.merge.128:                                     ; preds = %if.then.128, %land.rhs.34, %if.cond.128
  %1028 = phi i32 [ %1018, %if.cond.128 ], [ %1018, %land.rhs.34 ], [ %1027, %if.then.128 ]
  %1029 = sdiv i32 %1016, 2
  %1030 = add i32 %1017, 1
  br label %while.cond.71

while.exit.71:                                    ; preds = %while.cond.71
  br label %if.cond.129

if.cond.129:                                      ; preds = %while.exit.71
  %1031 = icmp ne i32 %1018, 0
  br i1 %1031, label %if.then.129, label %if.merge.129

if.then.129:                                      ; preds = %if.cond.129
  br label %while.cond.72

while.cond.72:                                    ; preds = %if.merge.134, %if.then.129
  %1032 = phi i32 [ %1004, %if.then.129 ], [ %1043, %if.merge.134 ]
  %1033 = phi i32 [ %1009, %if.then.129 ], [ %1103, %if.merge.134 ]
  %1034 = phi i32 [ %1007, %if.then.129 ], [ %1043, %if.merge.134 ]
  %1035 = phi i32 [ %1015, %if.then.129 ], [ %1100, %if.merge.134 ]
  %1036 = phi i32 [ %1016, %if.then.129 ], [ %1101, %if.merge.134 ]
  %1037 = phi i32 [ %1017, %if.then.129 ], [ %1102, %if.merge.134 ]
  %1038 = phi i32 [ %1018, %if.then.129 ], [ %1103, %if.merge.134 ]
  %1039 = icmp ne i32 %1033, 0
  br i1 %1039, label %while.body.72, label %while.exit.72

while.body.72:                                    ; preds = %while.cond.72
  br label %while.cond.73

while.cond.73:                                    ; preds = %if.merge.130, %while.body.72
  %1040 = phi i32 [ %1033, %while.body.72 ], [ %1063, %if.merge.130 ]
  %1041 = phi i32 [ %1034, %while.body.72 ], [ %1062, %if.merge.130 ]
  %1042 = phi i32 [ 0, %while.body.72 ], [ %1064, %if.merge.130 ]
  %1043 = phi i32 [ 0, %while.body.72 ], [ %1061, %if.merge.130 ]
  %1044 = icmp slt i32 %1042, 16
  br i1 %1044, label %while.body.73, label %while.exit.73

while.body.73:                                    ; preds = %while.cond.73
  br label %if.cond.130

if.cond.130:                                      ; preds = %while.body.73
  %1045 = srem i32 %1041, 2
  %1046 = icmp ne i32 %1045, 0
  br i1 %1046, label %if.then.130, label %if.else.130

if.then.130:                                      ; preds = %if.cond.130
  br label %if.cond.131

if.cond.131:                                      ; preds = %if.then.130
  %1047 = srem i32 %1040, 2
  %1048 = icmp eq i32 %1047, 0
  br i1 %1048, label %if.then.131, label %if.merge.131

if.then.131:                                      ; preds = %if.cond.131
  %1049 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1042
  %1050 = load i32, i32* %1049, align 4
  %1051 = mul i32 1, %1050
  %1052 = add i32 %1043, %1051
  br label %if.merge.131

if.merge.131:                                     ; preds = %if.then.131, %if.cond.131
  %1053 = phi i32 [ %1043, %if.cond.131 ], [ %1052, %if.then.131 ]
  br label %if.merge.130

if.else.130:                                      ; preds = %if.cond.130
  br label %if.cond.132

if.cond.132:                                      ; preds = %if.else.130
  %1054 = srem i32 %1040, 2
  %1055 = icmp ne i32 %1054, 0
  br i1 %1055, label %if.then.132, label %if.merge.132

if.then.132:                                      ; preds = %if.cond.132
  %1056 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1042
  %1057 = load i32, i32* %1056, align 4
  %1058 = mul i32 1, %1057
  %1059 = add i32 %1043, %1058
  br label %if.merge.132

if.merge.132:                                     ; preds = %if.then.132, %if.cond.132
  %1060 = phi i32 [ %1043, %if.cond.132 ], [ %1059, %if.then.132 ]
  br label %if.merge.130

if.merge.130:                                     ; preds = %if.merge.132, %if.merge.131
  %1061 = phi i32 [ %1053, %if.merge.131 ], [ %1060, %if.merge.132 ]
  %1062 = sdiv i32 %1041, 2
  %1063 = sdiv i32 %1040, 2
  %1064 = add i32 %1042, 1
  br label %while.cond.73

while.exit.73:                                    ; preds = %while.cond.73
  br label %while.cond.74

while.cond.74:                                    ; preds = %if.merge.133, %while.exit.73
  %1065 = phi i32 [ %1033, %while.exit.73 ], [ %1080, %if.merge.133 ]
  %1066 = phi i32 [ %1034, %while.exit.73 ], [ %1079, %if.merge.133 ]
  %1067 = phi i32 [ 0, %while.exit.73 ], [ %1081, %if.merge.133 ]
  %1068 = phi i32 [ 0, %while.exit.73 ], [ %1078, %if.merge.133 ]
  %1069 = icmp slt i32 %1067, 16
  br i1 %1069, label %while.body.74, label %while.exit.74

while.body.74:                                    ; preds = %while.cond.74
  br label %if.cond.133

if.cond.133:                                      ; preds = %while.body.74
  %1070 = srem i32 %1066, 2
  %1071 = icmp ne i32 %1070, 0
  br i1 %1071, label %land.rhs.35, label %if.merge.133

land.rhs.35:                                      ; preds = %if.cond.133
  %1072 = srem i32 %1065, 2
  %1073 = icmp ne i32 %1072, 0
  br i1 %1073, label %if.then.133, label %if.merge.133

if.then.133:                                      ; preds = %land.rhs.35
  %1074 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1067
  %1075 = load i32, i32* %1074, align 4
  %1076 = mul i32 1, %1075
  %1077 = add i32 %1068, %1076
  br label %if.merge.133

if.merge.133:                                     ; preds = %if.then.133, %land.rhs.35, %if.cond.133
  %1078 = phi i32 [ %1068, %if.cond.133 ], [ %1068, %land.rhs.35 ], [ %1077, %if.then.133 ]
  %1079 = sdiv i32 %1066, 2
  %1080 = sdiv i32 %1065, 2
  %1081 = add i32 %1067, 1
  br label %while.cond.74

while.exit.74:                                    ; preds = %while.cond.74
  br label %if.cond.134

if.cond.134:                                      ; preds = %while.exit.74
  br i1 false, label %if.then.134, label %if.else.134

if.then.134:                                      ; preds = %if.cond.134
  br label %if.merge.134

if.else.134:                                      ; preds = %if.cond.134
  %1082 = mul i32 %1068, 2
  br label %while.cond.75

while.cond.75:                                    ; preds = %if.merge.135, %if.else.134
  %1083 = phi i32 [ 65535, %if.else.134 ], [ %1098, %if.merge.135 ]
  %1084 = phi i32 [ %1082, %if.else.134 ], [ %1097, %if.merge.135 ]
  %1085 = phi i32 [ 0, %if.else.134 ], [ %1099, %if.merge.135 ]
  %1086 = phi i32 [ 0, %if.else.134 ], [ %1096, %if.merge.135 ]
  %1087 = icmp slt i32 %1085, 16
  br i1 %1087, label %while.body.75, label %while.exit.75

while.body.75:                                    ; preds = %while.cond.75
  br label %if.cond.135

if.cond.135:                                      ; preds = %while.body.75
  %1088 = srem i32 %1084, 2
  %1089 = icmp ne i32 %1088, 0
  br i1 %1089, label %land.rhs.36, label %if.merge.135

land.rhs.36:                                      ; preds = %if.cond.135
  %1090 = srem i32 %1083, 2
  %1091 = icmp ne i32 %1090, 0
  br i1 %1091, label %if.then.135, label %if.merge.135

if.then.135:                                      ; preds = %land.rhs.36
  %1092 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1085
  %1093 = load i32, i32* %1092, align 4
  %1094 = mul i32 1, %1093
  %1095 = add i32 %1086, %1094
  br label %if.merge.135

if.merge.135:                                     ; preds = %if.then.135, %land.rhs.36, %if.cond.135
  %1096 = phi i32 [ %1086, %if.cond.135 ], [ %1086, %land.rhs.36 ], [ %1095, %if.then.135 ]
  %1097 = sdiv i32 %1084, 2
  %1098 = sdiv i32 %1083, 2
  %1099 = add i32 %1085, 1
  br label %while.cond.75

while.exit.75:                                    ; preds = %while.cond.75
  br label %if.merge.134

if.merge.134:                                     ; preds = %while.exit.75, %if.then.134
  %1100 = phi i32 [ %1065, %if.then.134 ], [ %1083, %while.exit.75 ]
  %1101 = phi i32 [ %1066, %if.then.134 ], [ %1084, %while.exit.75 ]
  %1102 = phi i32 [ %1067, %if.then.134 ], [ %1085, %while.exit.75 ]
  %1103 = phi i32 [ 0, %if.then.134 ], [ %1086, %while.exit.75 ]
  br label %while.cond.72

while.exit.72:                                    ; preds = %while.cond.72
  br label %if.merge.129

if.merge.129:                                     ; preds = %while.exit.72, %if.cond.129
  %1104 = phi i32 [ %1004, %if.cond.129 ], [ %1032, %while.exit.72 ]
  %1105 = phi i32 [ %1005, %if.cond.129 ], [ %1033, %while.exit.72 ]
  %1106 = phi i32 [ %1006, %if.cond.129 ], [ %1034, %while.exit.72 ]
  %1107 = phi i32 [ %1007, %if.cond.129 ], [ %1034, %while.exit.72 ]
  %1108 = phi i32 [ %1015, %if.cond.129 ], [ %1035, %while.exit.72 ]
  %1109 = phi i32 [ %1016, %if.cond.129 ], [ %1036, %while.exit.72 ]
  %1110 = phi i32 [ %1017, %if.cond.129 ], [ %1037, %while.exit.72 ]
  %1111 = phi i32 [ %1018, %if.cond.129 ], [ %1034, %while.exit.72 ]
  br label %while.cond.76

while.cond.76:                                    ; preds = %if.merge.140, %if.merge.129
  %1112 = phi i32 [ %1001, %if.merge.129 ], [ %1123, %if.merge.140 ]
  %1113 = phi i32 [ %1009, %if.merge.129 ], [ %1183, %if.merge.140 ]
  %1114 = phi i32 [ %1009, %if.merge.129 ], [ %1123, %if.merge.140 ]
  %1115 = phi i32 [ %1108, %if.merge.129 ], [ %1180, %if.merge.140 ]
  %1116 = phi i32 [ %1109, %if.merge.129 ], [ %1181, %if.merge.140 ]
  %1117 = phi i32 [ %1110, %if.merge.129 ], [ %1182, %if.merge.140 ]
  %1118 = phi i32 [ %1111, %if.merge.129 ], [ %1183, %if.merge.140 ]
  %1119 = icmp ne i32 %1113, 0
  br i1 %1119, label %while.body.76, label %while.exit.76

while.body.76:                                    ; preds = %while.cond.76
  br label %while.cond.77

while.cond.77:                                    ; preds = %if.merge.136, %while.body.76
  %1120 = phi i32 [ %1113, %while.body.76 ], [ %1143, %if.merge.136 ]
  %1121 = phi i32 [ %1114, %while.body.76 ], [ %1142, %if.merge.136 ]
  %1122 = phi i32 [ 0, %while.body.76 ], [ %1144, %if.merge.136 ]
  %1123 = phi i32 [ 0, %while.body.76 ], [ %1141, %if.merge.136 ]
  %1124 = icmp slt i32 %1122, 16
  br i1 %1124, label %while.body.77, label %while.exit.77

while.body.77:                                    ; preds = %while.cond.77
  br label %if.cond.136

if.cond.136:                                      ; preds = %while.body.77
  %1125 = srem i32 %1121, 2
  %1126 = icmp ne i32 %1125, 0
  br i1 %1126, label %if.then.136, label %if.else.136

if.then.136:                                      ; preds = %if.cond.136
  br label %if.cond.137

if.cond.137:                                      ; preds = %if.then.136
  %1127 = srem i32 %1120, 2
  %1128 = icmp eq i32 %1127, 0
  br i1 %1128, label %if.then.137, label %if.merge.137

if.then.137:                                      ; preds = %if.cond.137
  %1129 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1122
  %1130 = load i32, i32* %1129, align 4
  %1131 = mul i32 1, %1130
  %1132 = add i32 %1123, %1131
  br label %if.merge.137

if.merge.137:                                     ; preds = %if.then.137, %if.cond.137
  %1133 = phi i32 [ %1123, %if.cond.137 ], [ %1132, %if.then.137 ]
  br label %if.merge.136

if.else.136:                                      ; preds = %if.cond.136
  br label %if.cond.138

if.cond.138:                                      ; preds = %if.else.136
  %1134 = srem i32 %1120, 2
  %1135 = icmp ne i32 %1134, 0
  br i1 %1135, label %if.then.138, label %if.merge.138

if.then.138:                                      ; preds = %if.cond.138
  %1136 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1122
  %1137 = load i32, i32* %1136, align 4
  %1138 = mul i32 1, %1137
  %1139 = add i32 %1123, %1138
  br label %if.merge.138

if.merge.138:                                     ; preds = %if.then.138, %if.cond.138
  %1140 = phi i32 [ %1123, %if.cond.138 ], [ %1139, %if.then.138 ]
  br label %if.merge.136

if.merge.136:                                     ; preds = %if.merge.138, %if.merge.137
  %1141 = phi i32 [ %1133, %if.merge.137 ], [ %1140, %if.merge.138 ]
  %1142 = sdiv i32 %1121, 2
  %1143 = sdiv i32 %1120, 2
  %1144 = add i32 %1122, 1
  br label %while.cond.77

while.exit.77:                                    ; preds = %while.cond.77
  br label %while.cond.78

while.cond.78:                                    ; preds = %if.merge.139, %while.exit.77
  %1145 = phi i32 [ %1113, %while.exit.77 ], [ %1160, %if.merge.139 ]
  %1146 = phi i32 [ %1114, %while.exit.77 ], [ %1159, %if.merge.139 ]
  %1147 = phi i32 [ 0, %while.exit.77 ], [ %1161, %if.merge.139 ]
  %1148 = phi i32 [ 0, %while.exit.77 ], [ %1158, %if.merge.139 ]
  %1149 = icmp slt i32 %1147, 16
  br i1 %1149, label %while.body.78, label %while.exit.78

while.body.78:                                    ; preds = %while.cond.78
  br label %if.cond.139

if.cond.139:                                      ; preds = %while.body.78
  %1150 = srem i32 %1146, 2
  %1151 = icmp ne i32 %1150, 0
  br i1 %1151, label %land.rhs.37, label %if.merge.139

land.rhs.37:                                      ; preds = %if.cond.139
  %1152 = srem i32 %1145, 2
  %1153 = icmp ne i32 %1152, 0
  br i1 %1153, label %if.then.139, label %if.merge.139

if.then.139:                                      ; preds = %land.rhs.37
  %1154 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1147
  %1155 = load i32, i32* %1154, align 4
  %1156 = mul i32 1, %1155
  %1157 = add i32 %1148, %1156
  br label %if.merge.139

if.merge.139:                                     ; preds = %if.then.139, %land.rhs.37, %if.cond.139
  %1158 = phi i32 [ %1148, %if.cond.139 ], [ %1148, %land.rhs.37 ], [ %1157, %if.then.139 ]
  %1159 = sdiv i32 %1146, 2
  %1160 = sdiv i32 %1145, 2
  %1161 = add i32 %1147, 1
  br label %while.cond.78

while.exit.78:                                    ; preds = %while.cond.78
  br label %if.cond.140

if.cond.140:                                      ; preds = %while.exit.78
  br i1 false, label %if.then.140, label %if.else.140

if.then.140:                                      ; preds = %if.cond.140
  br label %if.merge.140

if.else.140:                                      ; preds = %if.cond.140
  %1162 = mul i32 %1148, 2
  br label %while.cond.79

while.cond.79:                                    ; preds = %if.merge.141, %if.else.140
  %1163 = phi i32 [ 65535, %if.else.140 ], [ %1178, %if.merge.141 ]
  %1164 = phi i32 [ %1162, %if.else.140 ], [ %1177, %if.merge.141 ]
  %1165 = phi i32 [ 0, %if.else.140 ], [ %1179, %if.merge.141 ]
  %1166 = phi i32 [ 0, %if.else.140 ], [ %1176, %if.merge.141 ]
  %1167 = icmp slt i32 %1165, 16
  br i1 %1167, label %while.body.79, label %while.exit.79

while.body.79:                                    ; preds = %while.cond.79
  br label %if.cond.141

if.cond.141:                                      ; preds = %while.body.79
  %1168 = srem i32 %1164, 2
  %1169 = icmp ne i32 %1168, 0
  br i1 %1169, label %land.rhs.38, label %if.merge.141

land.rhs.38:                                      ; preds = %if.cond.141
  %1170 = srem i32 %1163, 2
  %1171 = icmp ne i32 %1170, 0
  br i1 %1171, label %if.then.141, label %if.merge.141

if.then.141:                                      ; preds = %land.rhs.38
  %1172 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1165
  %1173 = load i32, i32* %1172, align 4
  %1174 = mul i32 1, %1173
  %1175 = add i32 %1166, %1174
  br label %if.merge.141

if.merge.141:                                     ; preds = %if.then.141, %land.rhs.38, %if.cond.141
  %1176 = phi i32 [ %1166, %if.cond.141 ], [ %1166, %land.rhs.38 ], [ %1175, %if.then.141 ]
  %1177 = sdiv i32 %1164, 2
  %1178 = sdiv i32 %1163, 2
  %1179 = add i32 %1165, 1
  br label %while.cond.79

while.exit.79:                                    ; preds = %while.cond.79
  br label %if.merge.140

if.merge.140:                                     ; preds = %while.exit.79, %if.then.140
  %1180 = phi i32 [ %1145, %if.then.140 ], [ %1163, %while.exit.79 ]
  %1181 = phi i32 [ %1146, %if.then.140 ], [ %1164, %while.exit.79 ]
  %1182 = phi i32 [ %1147, %if.then.140 ], [ %1165, %while.exit.79 ]
  %1183 = phi i32 [ 0, %if.then.140 ], [ %1166, %while.exit.79 ]
  br label %while.cond.76

while.exit.76:                                    ; preds = %while.cond.76
  br label %if.cond.142

if.cond.142:                                      ; preds = %while.exit.76
  br i1 false, label %if.then.142, label %if.else.142

if.then.142:                                      ; preds = %if.cond.142
  br label %if.cond.143

if.cond.143:                                      ; preds = %if.then.142
  br i1 undef, label %if.then.143, label %if.else.143

if.then.143:                                      ; preds = %if.cond.143
  br label %if.merge.143

if.else.143:                                      ; preds = %if.cond.143
  br label %if.merge.143

if.merge.143:                                     ; preds = %if.else.143, %if.then.143
  br label %if.merge.142

if.else.142:                                      ; preds = %if.cond.142
  br label %if.cond.144

if.cond.144:                                      ; preds = %if.else.142
  br i1 true, label %if.then.144, label %if.else.144

if.then.144:                                      ; preds = %if.cond.144
  br label %if.cond.145

if.cond.145:                                      ; preds = %if.then.144
  %1184 = icmp sgt i32 %1008, 32767
  br i1 %1184, label %if.then.145, label %if.else.145

if.then.145:                                      ; preds = %if.cond.145
  %1185 = sdiv i32 %1008, 2
  %1186 = add i32 %1185, 65536
  %1187 = sub i32 %1186, 32768
  br label %if.merge.145

if.else.145:                                      ; preds = %if.cond.145
  %1188 = sdiv i32 %1008, 2
  br label %if.merge.145

if.merge.145:                                     ; preds = %if.else.145, %if.then.145
  %1189 = phi i32 [ %1185, %if.then.145 ], [ %1008, %if.else.145 ]
  %1190 = phi i32 [ %1187, %if.then.145 ], [ %1188, %if.else.145 ]
  br label %if.merge.144

if.else.144:                                      ; preds = %if.cond.144
  br label %if.merge.144

if.merge.144:                                     ; preds = %if.else.144, %if.merge.145
  %1191 = phi i32 [ %1189, %if.merge.145 ], [ %1008, %if.else.144 ]
  %1192 = phi i32 [ %1190, %if.merge.145 ], [ %1008, %if.else.144 ]
  br label %if.merge.142

if.merge.142:                                     ; preds = %if.merge.144, %if.merge.143
  %1193 = phi i32 [ %1008, %if.merge.143 ], [ %1191, %if.merge.144 ]
  %1194 = phi i32 [ undef, %if.merge.143 ], [ %1192, %if.merge.144 ]
  br label %while.cond.70

while.exit.70:                                    ; preds = %while.cond.70
  br label %if.merge.127

if.merge.127:                                     ; preds = %while.exit.70, %if.cond.127
  %1195 = phi i32 [ %967, %if.cond.127 ], [ %1001, %while.exit.70 ]
  %1196 = phi i32 [ %968, %if.cond.127 ], [ %1002, %while.exit.70 ]
  %1197 = phi i32 [ %969, %if.cond.127 ], [ %1003, %while.exit.70 ]
  %1198 = phi i32 [ %970, %if.cond.127 ], [ %1004, %while.exit.70 ]
  %1199 = phi i32 [ %971, %if.cond.127 ], [ %1005, %while.exit.70 ]
  %1200 = phi i32 [ %972, %if.cond.127 ], [ %1006, %while.exit.70 ]
  %1201 = phi i32 [ %973, %if.cond.127 ], [ %1007, %while.exit.70 ]
  %1202 = phi i32 [ %974, %if.cond.127 ], [ %1008, %while.exit.70 ]
  %1203 = phi i32 [ %975, %if.cond.127 ], [ %1009, %while.exit.70 ]
  %1204 = phi i32 [ %976, %if.cond.127 ], [ %1007, %while.exit.70 ]
  %1205 = phi i32 [ %984, %if.cond.127 ], [ %1010, %while.exit.70 ]
  %1206 = phi i32 [ %985, %if.cond.127 ], [ %1011, %while.exit.70 ]
  %1207 = phi i32 [ %986, %if.cond.127 ], [ %1012, %while.exit.70 ]
  %1208 = phi i32 [ %987, %if.cond.127 ], [ %1007, %while.exit.70 ]
  br label %while.cond.80

while.cond.80:                                    ; preds = %if.merge.160, %if.merge.127
  %1209 = phi i32 [ %958, %if.merge.127 ], [ %1320, %if.merge.160 ]
  %1210 = phi i32 [ %959, %if.merge.127 ], [ %1321, %if.merge.160 ]
  %1211 = phi i32 [ %960, %if.merge.127 ], [ %1322, %if.merge.160 ]
  %1212 = phi i32 [ %961, %if.merge.127 ], [ %1312, %if.merge.160 ]
  %1213 = phi i32 [ %962, %if.merge.127 ], [ %1313, %if.merge.160 ]
  %1214 = phi i32 [ %963, %if.merge.127 ], [ %1314, %if.merge.160 ]
  %1215 = phi i32 [ 0, %if.merge.127 ], [ %1315, %if.merge.160 ]
  %1216 = phi i32 [ %978, %if.merge.127 ], [ %1402, %if.merge.160 ]
  %1217 = phi i32 [ %978, %if.merge.127 ], [ %1322, %if.merge.160 ]
  %1218 = phi i32 [ %1205, %if.merge.127 ], [ 1, %if.merge.160 ]
  %1219 = phi i32 [ %1206, %if.merge.127 ], [ %1401, %if.merge.160 ]
  %1220 = phi i32 [ %1207, %if.merge.127 ], [ %1325, %if.merge.160 ]
  %1221 = phi i32 [ %1208, %if.merge.127 ], [ %1402, %if.merge.160 ]
  %1222 = icmp ne i32 %1216, 0
  br i1 %1222, label %while.body.80, label %while.exit.80

while.body.80:                                    ; preds = %while.cond.80
  br label %while.cond.81

while.cond.81:                                    ; preds = %if.merge.146, %while.body.80
  %1223 = phi i32 [ 1, %while.body.80 ], [ 0, %if.merge.146 ]
  %1224 = phi i32 [ %1216, %while.body.80 ], [ %1237, %if.merge.146 ]
  %1225 = phi i32 [ 0, %while.body.80 ], [ %1238, %if.merge.146 ]
  %1226 = phi i32 [ 0, %while.body.80 ], [ %1236, %if.merge.146 ]
  %1227 = icmp slt i32 %1225, 16
  br i1 %1227, label %while.body.81, label %while.exit.81

while.body.81:                                    ; preds = %while.cond.81
  br label %if.cond.146

if.cond.146:                                      ; preds = %while.body.81
  %1228 = srem i32 %1224, 2
  %1229 = icmp ne i32 %1228, 0
  br i1 %1229, label %land.rhs.39, label %if.merge.146

land.rhs.39:                                      ; preds = %if.cond.146
  %1230 = srem i32 %1223, 2
  %1231 = icmp ne i32 %1230, 0
  br i1 %1231, label %if.then.146, label %if.merge.146

if.then.146:                                      ; preds = %land.rhs.39
  %1232 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1225
  %1233 = load i32, i32* %1232, align 4
  %1234 = mul i32 1, %1233
  %1235 = add i32 %1226, %1234
  br label %if.merge.146

if.merge.146:                                     ; preds = %if.then.146, %land.rhs.39, %if.cond.146
  %1236 = phi i32 [ %1226, %if.cond.146 ], [ %1226, %land.rhs.39 ], [ %1235, %if.then.146 ]
  %1237 = sdiv i32 %1224, 2
  %1238 = add i32 %1225, 1
  br label %while.cond.81

while.exit.81:                                    ; preds = %while.cond.81
  br label %if.cond.147

if.cond.147:                                      ; preds = %while.exit.81
  %1239 = icmp ne i32 %1226, 0
  br i1 %1239, label %if.then.147, label %if.merge.147

if.then.147:                                      ; preds = %if.cond.147
  br label %while.cond.82

while.cond.82:                                    ; preds = %if.merge.152, %if.then.147
  %1240 = phi i32 [ %1212, %if.then.147 ], [ %1251, %if.merge.152 ]
  %1241 = phi i32 [ %1217, %if.then.147 ], [ %1311, %if.merge.152 ]
  %1242 = phi i32 [ %1215, %if.then.147 ], [ %1251, %if.merge.152 ]
  %1243 = phi i32 [ %1223, %if.then.147 ], [ %1308, %if.merge.152 ]
  %1244 = phi i32 [ %1224, %if.then.147 ], [ %1309, %if.merge.152 ]
  %1245 = phi i32 [ %1225, %if.then.147 ], [ %1310, %if.merge.152 ]
  %1246 = phi i32 [ %1226, %if.then.147 ], [ %1311, %if.merge.152 ]
  %1247 = icmp ne i32 %1241, 0
  br i1 %1247, label %while.body.82, label %while.exit.82

while.body.82:                                    ; preds = %while.cond.82
  br label %while.cond.83

while.cond.83:                                    ; preds = %if.merge.148, %while.body.82
  %1248 = phi i32 [ %1241, %while.body.82 ], [ %1271, %if.merge.148 ]
  %1249 = phi i32 [ %1242, %while.body.82 ], [ %1270, %if.merge.148 ]
  %1250 = phi i32 [ 0, %while.body.82 ], [ %1272, %if.merge.148 ]
  %1251 = phi i32 [ 0, %while.body.82 ], [ %1269, %if.merge.148 ]
  %1252 = icmp slt i32 %1250, 16
  br i1 %1252, label %while.body.83, label %while.exit.83

while.body.83:                                    ; preds = %while.cond.83
  br label %if.cond.148

if.cond.148:                                      ; preds = %while.body.83
  %1253 = srem i32 %1249, 2
  %1254 = icmp ne i32 %1253, 0
  br i1 %1254, label %if.then.148, label %if.else.148

if.then.148:                                      ; preds = %if.cond.148
  br label %if.cond.149

if.cond.149:                                      ; preds = %if.then.148
  %1255 = srem i32 %1248, 2
  %1256 = icmp eq i32 %1255, 0
  br i1 %1256, label %if.then.149, label %if.merge.149

if.then.149:                                      ; preds = %if.cond.149
  %1257 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1250
  %1258 = load i32, i32* %1257, align 4
  %1259 = mul i32 1, %1258
  %1260 = add i32 %1251, %1259
  br label %if.merge.149

if.merge.149:                                     ; preds = %if.then.149, %if.cond.149
  %1261 = phi i32 [ %1251, %if.cond.149 ], [ %1260, %if.then.149 ]
  br label %if.merge.148

if.else.148:                                      ; preds = %if.cond.148
  br label %if.cond.150

if.cond.150:                                      ; preds = %if.else.148
  %1262 = srem i32 %1248, 2
  %1263 = icmp ne i32 %1262, 0
  br i1 %1263, label %if.then.150, label %if.merge.150

if.then.150:                                      ; preds = %if.cond.150
  %1264 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1250
  %1265 = load i32, i32* %1264, align 4
  %1266 = mul i32 1, %1265
  %1267 = add i32 %1251, %1266
  br label %if.merge.150

if.merge.150:                                     ; preds = %if.then.150, %if.cond.150
  %1268 = phi i32 [ %1251, %if.cond.150 ], [ %1267, %if.then.150 ]
  br label %if.merge.148

if.merge.148:                                     ; preds = %if.merge.150, %if.merge.149
  %1269 = phi i32 [ %1261, %if.merge.149 ], [ %1268, %if.merge.150 ]
  %1270 = sdiv i32 %1249, 2
  %1271 = sdiv i32 %1248, 2
  %1272 = add i32 %1250, 1
  br label %while.cond.83

while.exit.83:                                    ; preds = %while.cond.83
  br label %while.cond.84

while.cond.84:                                    ; preds = %if.merge.151, %while.exit.83
  %1273 = phi i32 [ %1241, %while.exit.83 ], [ %1288, %if.merge.151 ]
  %1274 = phi i32 [ %1242, %while.exit.83 ], [ %1287, %if.merge.151 ]
  %1275 = phi i32 [ 0, %while.exit.83 ], [ %1289, %if.merge.151 ]
  %1276 = phi i32 [ 0, %while.exit.83 ], [ %1286, %if.merge.151 ]
  %1277 = icmp slt i32 %1275, 16
  br i1 %1277, label %while.body.84, label %while.exit.84

while.body.84:                                    ; preds = %while.cond.84
  br label %if.cond.151

if.cond.151:                                      ; preds = %while.body.84
  %1278 = srem i32 %1274, 2
  %1279 = icmp ne i32 %1278, 0
  br i1 %1279, label %land.rhs.40, label %if.merge.151

land.rhs.40:                                      ; preds = %if.cond.151
  %1280 = srem i32 %1273, 2
  %1281 = icmp ne i32 %1280, 0
  br i1 %1281, label %if.then.151, label %if.merge.151

if.then.151:                                      ; preds = %land.rhs.40
  %1282 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1275
  %1283 = load i32, i32* %1282, align 4
  %1284 = mul i32 1, %1283
  %1285 = add i32 %1276, %1284
  br label %if.merge.151

if.merge.151:                                     ; preds = %if.then.151, %land.rhs.40, %if.cond.151
  %1286 = phi i32 [ %1276, %if.cond.151 ], [ %1276, %land.rhs.40 ], [ %1285, %if.then.151 ]
  %1287 = sdiv i32 %1274, 2
  %1288 = sdiv i32 %1273, 2
  %1289 = add i32 %1275, 1
  br label %while.cond.84

while.exit.84:                                    ; preds = %while.cond.84
  br label %if.cond.152

if.cond.152:                                      ; preds = %while.exit.84
  br i1 false, label %if.then.152, label %if.else.152

if.then.152:                                      ; preds = %if.cond.152
  br label %if.merge.152

if.else.152:                                      ; preds = %if.cond.152
  %1290 = mul i32 %1276, 2
  br label %while.cond.85

while.cond.85:                                    ; preds = %if.merge.153, %if.else.152
  %1291 = phi i32 [ 65535, %if.else.152 ], [ %1306, %if.merge.153 ]
  %1292 = phi i32 [ %1290, %if.else.152 ], [ %1305, %if.merge.153 ]
  %1293 = phi i32 [ 0, %if.else.152 ], [ %1307, %if.merge.153 ]
  %1294 = phi i32 [ 0, %if.else.152 ], [ %1304, %if.merge.153 ]
  %1295 = icmp slt i32 %1293, 16
  br i1 %1295, label %while.body.85, label %while.exit.85

while.body.85:                                    ; preds = %while.cond.85
  br label %if.cond.153

if.cond.153:                                      ; preds = %while.body.85
  %1296 = srem i32 %1292, 2
  %1297 = icmp ne i32 %1296, 0
  br i1 %1297, label %land.rhs.41, label %if.merge.153

land.rhs.41:                                      ; preds = %if.cond.153
  %1298 = srem i32 %1291, 2
  %1299 = icmp ne i32 %1298, 0
  br i1 %1299, label %if.then.153, label %if.merge.153

if.then.153:                                      ; preds = %land.rhs.41
  %1300 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1293
  %1301 = load i32, i32* %1300, align 4
  %1302 = mul i32 1, %1301
  %1303 = add i32 %1294, %1302
  br label %if.merge.153

if.merge.153:                                     ; preds = %if.then.153, %land.rhs.41, %if.cond.153
  %1304 = phi i32 [ %1294, %if.cond.153 ], [ %1294, %land.rhs.41 ], [ %1303, %if.then.153 ]
  %1305 = sdiv i32 %1292, 2
  %1306 = sdiv i32 %1291, 2
  %1307 = add i32 %1293, 1
  br label %while.cond.85

while.exit.85:                                    ; preds = %while.cond.85
  br label %if.merge.152

if.merge.152:                                     ; preds = %while.exit.85, %if.then.152
  %1308 = phi i32 [ %1273, %if.then.152 ], [ %1291, %while.exit.85 ]
  %1309 = phi i32 [ %1274, %if.then.152 ], [ %1292, %while.exit.85 ]
  %1310 = phi i32 [ %1275, %if.then.152 ], [ %1293, %while.exit.85 ]
  %1311 = phi i32 [ 0, %if.then.152 ], [ %1294, %while.exit.85 ]
  br label %while.cond.82

while.exit.82:                                    ; preds = %while.cond.82
  br label %if.merge.147

if.merge.147:                                     ; preds = %while.exit.82, %if.cond.147
  %1312 = phi i32 [ %1212, %if.cond.147 ], [ %1240, %while.exit.82 ]
  %1313 = phi i32 [ %1213, %if.cond.147 ], [ %1241, %while.exit.82 ]
  %1314 = phi i32 [ %1214, %if.cond.147 ], [ %1242, %while.exit.82 ]
  %1315 = phi i32 [ %1215, %if.cond.147 ], [ %1242, %while.exit.82 ]
  %1316 = phi i32 [ %1223, %if.cond.147 ], [ %1243, %while.exit.82 ]
  %1317 = phi i32 [ %1224, %if.cond.147 ], [ %1244, %while.exit.82 ]
  %1318 = phi i32 [ %1225, %if.cond.147 ], [ %1245, %while.exit.82 ]
  %1319 = phi i32 [ %1226, %if.cond.147 ], [ %1242, %while.exit.82 ]
  br label %while.cond.86

while.cond.86:                                    ; preds = %if.merge.158, %if.merge.147
  %1320 = phi i32 [ %1209, %if.merge.147 ], [ %1331, %if.merge.158 ]
  %1321 = phi i32 [ %1217, %if.merge.147 ], [ %1391, %if.merge.158 ]
  %1322 = phi i32 [ %1217, %if.merge.147 ], [ %1331, %if.merge.158 ]
  %1323 = phi i32 [ %1316, %if.merge.147 ], [ %1388, %if.merge.158 ]
  %1324 = phi i32 [ %1317, %if.merge.147 ], [ %1389, %if.merge.158 ]
  %1325 = phi i32 [ %1318, %if.merge.147 ], [ %1390, %if.merge.158 ]
  %1326 = phi i32 [ %1319, %if.merge.147 ], [ %1391, %if.merge.158 ]
  %1327 = icmp ne i32 %1321, 0
  br i1 %1327, label %while.body.86, label %while.exit.86

while.body.86:                                    ; preds = %while.cond.86
  br label %while.cond.87

while.cond.87:                                    ; preds = %if.merge.154, %while.body.86
  %1328 = phi i32 [ %1321, %while.body.86 ], [ %1351, %if.merge.154 ]
  %1329 = phi i32 [ %1322, %while.body.86 ], [ %1350, %if.merge.154 ]
  %1330 = phi i32 [ 0, %while.body.86 ], [ %1352, %if.merge.154 ]
  %1331 = phi i32 [ 0, %while.body.86 ], [ %1349, %if.merge.154 ]
  %1332 = icmp slt i32 %1330, 16
  br i1 %1332, label %while.body.87, label %while.exit.87

while.body.87:                                    ; preds = %while.cond.87
  br label %if.cond.154

if.cond.154:                                      ; preds = %while.body.87
  %1333 = srem i32 %1329, 2
  %1334 = icmp ne i32 %1333, 0
  br i1 %1334, label %if.then.154, label %if.else.154

if.then.154:                                      ; preds = %if.cond.154
  br label %if.cond.155

if.cond.155:                                      ; preds = %if.then.154
  %1335 = srem i32 %1328, 2
  %1336 = icmp eq i32 %1335, 0
  br i1 %1336, label %if.then.155, label %if.merge.155

if.then.155:                                      ; preds = %if.cond.155
  %1337 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1330
  %1338 = load i32, i32* %1337, align 4
  %1339 = mul i32 1, %1338
  %1340 = add i32 %1331, %1339
  br label %if.merge.155

if.merge.155:                                     ; preds = %if.then.155, %if.cond.155
  %1341 = phi i32 [ %1331, %if.cond.155 ], [ %1340, %if.then.155 ]
  br label %if.merge.154

if.else.154:                                      ; preds = %if.cond.154
  br label %if.cond.156

if.cond.156:                                      ; preds = %if.else.154
  %1342 = srem i32 %1328, 2
  %1343 = icmp ne i32 %1342, 0
  br i1 %1343, label %if.then.156, label %if.merge.156

if.then.156:                                      ; preds = %if.cond.156
  %1344 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1330
  %1345 = load i32, i32* %1344, align 4
  %1346 = mul i32 1, %1345
  %1347 = add i32 %1331, %1346
  br label %if.merge.156

if.merge.156:                                     ; preds = %if.then.156, %if.cond.156
  %1348 = phi i32 [ %1331, %if.cond.156 ], [ %1347, %if.then.156 ]
  br label %if.merge.154

if.merge.154:                                     ; preds = %if.merge.156, %if.merge.155
  %1349 = phi i32 [ %1341, %if.merge.155 ], [ %1348, %if.merge.156 ]
  %1350 = sdiv i32 %1329, 2
  %1351 = sdiv i32 %1328, 2
  %1352 = add i32 %1330, 1
  br label %while.cond.87

while.exit.87:                                    ; preds = %while.cond.87
  br label %while.cond.88

while.cond.88:                                    ; preds = %if.merge.157, %while.exit.87
  %1353 = phi i32 [ %1321, %while.exit.87 ], [ %1368, %if.merge.157 ]
  %1354 = phi i32 [ %1322, %while.exit.87 ], [ %1367, %if.merge.157 ]
  %1355 = phi i32 [ 0, %while.exit.87 ], [ %1369, %if.merge.157 ]
  %1356 = phi i32 [ 0, %while.exit.87 ], [ %1366, %if.merge.157 ]
  %1357 = icmp slt i32 %1355, 16
  br i1 %1357, label %while.body.88, label %while.exit.88

while.body.88:                                    ; preds = %while.cond.88
  br label %if.cond.157

if.cond.157:                                      ; preds = %while.body.88
  %1358 = srem i32 %1354, 2
  %1359 = icmp ne i32 %1358, 0
  br i1 %1359, label %land.rhs.42, label %if.merge.157

land.rhs.42:                                      ; preds = %if.cond.157
  %1360 = srem i32 %1353, 2
  %1361 = icmp ne i32 %1360, 0
  br i1 %1361, label %if.then.157, label %if.merge.157

if.then.157:                                      ; preds = %land.rhs.42
  %1362 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1355
  %1363 = load i32, i32* %1362, align 4
  %1364 = mul i32 1, %1363
  %1365 = add i32 %1356, %1364
  br label %if.merge.157

if.merge.157:                                     ; preds = %if.then.157, %land.rhs.42, %if.cond.157
  %1366 = phi i32 [ %1356, %if.cond.157 ], [ %1356, %land.rhs.42 ], [ %1365, %if.then.157 ]
  %1367 = sdiv i32 %1354, 2
  %1368 = sdiv i32 %1353, 2
  %1369 = add i32 %1355, 1
  br label %while.cond.88

while.exit.88:                                    ; preds = %while.cond.88
  br label %if.cond.158

if.cond.158:                                      ; preds = %while.exit.88
  br i1 false, label %if.then.158, label %if.else.158

if.then.158:                                      ; preds = %if.cond.158
  br label %if.merge.158

if.else.158:                                      ; preds = %if.cond.158
  %1370 = mul i32 %1356, 2
  br label %while.cond.89

while.cond.89:                                    ; preds = %if.merge.159, %if.else.158
  %1371 = phi i32 [ 65535, %if.else.158 ], [ %1386, %if.merge.159 ]
  %1372 = phi i32 [ %1370, %if.else.158 ], [ %1385, %if.merge.159 ]
  %1373 = phi i32 [ 0, %if.else.158 ], [ %1387, %if.merge.159 ]
  %1374 = phi i32 [ 0, %if.else.158 ], [ %1384, %if.merge.159 ]
  %1375 = icmp slt i32 %1373, 16
  br i1 %1375, label %while.body.89, label %while.exit.89

while.body.89:                                    ; preds = %while.cond.89
  br label %if.cond.159

if.cond.159:                                      ; preds = %while.body.89
  %1376 = srem i32 %1372, 2
  %1377 = icmp ne i32 %1376, 0
  br i1 %1377, label %land.rhs.43, label %if.merge.159

land.rhs.43:                                      ; preds = %if.cond.159
  %1378 = srem i32 %1371, 2
  %1379 = icmp ne i32 %1378, 0
  br i1 %1379, label %if.then.159, label %if.merge.159

if.then.159:                                      ; preds = %land.rhs.43
  %1380 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %1373
  %1381 = load i32, i32* %1380, align 4
  %1382 = mul i32 1, %1381
  %1383 = add i32 %1374, %1382
  br label %if.merge.159

if.merge.159:                                     ; preds = %if.then.159, %land.rhs.43, %if.cond.159
  %1384 = phi i32 [ %1374, %if.cond.159 ], [ %1374, %land.rhs.43 ], [ %1383, %if.then.159 ]
  %1385 = sdiv i32 %1372, 2
  %1386 = sdiv i32 %1371, 2
  %1387 = add i32 %1373, 1
  br label %while.cond.89

while.exit.89:                                    ; preds = %while.cond.89
  br label %if.merge.158

if.merge.158:                                     ; preds = %while.exit.89, %if.then.158
  %1388 = phi i32 [ %1353, %if.then.158 ], [ %1371, %while.exit.89 ]
  %1389 = phi i32 [ %1354, %if.then.158 ], [ %1372, %while.exit.89 ]
  %1390 = phi i32 [ %1355, %if.then.158 ], [ %1373, %while.exit.89 ]
  %1391 = phi i32 [ 0, %if.then.158 ], [ %1374, %while.exit.89 ]
  br label %while.cond.86

while.exit.86:                                    ; preds = %while.cond.86
  br label %if.cond.160

if.cond.160:                                      ; preds = %while.exit.86
  br i1 false, label %if.then.160, label %if.else.160

if.then.160:                                      ; preds = %if.cond.160
  br label %if.cond.161

if.cond.161:                                      ; preds = %if.then.160
  br i1 undef, label %if.then.161, label %if.else.161

if.then.161:                                      ; preds = %if.cond.161
  br label %if.merge.161

if.else.161:                                      ; preds = %if.cond.161
  br label %if.merge.161

if.merge.161:                                     ; preds = %if.else.161, %if.then.161
  br label %if.merge.160

if.else.160:                                      ; preds = %if.cond.160
  br label %if.cond.162

if.cond.162:                                      ; preds = %if.else.160
  br i1 true, label %if.then.162, label %if.else.162

if.then.162:                                      ; preds = %if.cond.162
  br label %if.cond.163

if.cond.163:                                      ; preds = %if.then.162
  %1392 = icmp sgt i32 %1216, 32767
  br i1 %1392, label %if.then.163, label %if.else.163

if.then.163:                                      ; preds = %if.cond.163
  %1393 = sdiv i32 %1216, 2
  %1394 = add i32 %1393, 65536
  %1395 = sub i32 %1394, 32768
  br label %if.merge.163

if.else.163:                                      ; preds = %if.cond.163
  %1396 = sdiv i32 %1216, 2
  br label %if.merge.163

if.merge.163:                                     ; preds = %if.else.163, %if.then.163
  %1397 = phi i32 [ %1393, %if.then.163 ], [ %1216, %if.else.163 ]
  %1398 = phi i32 [ %1395, %if.then.163 ], [ %1396, %if.else.163 ]
  br label %if.merge.162

if.else.162:                                      ; preds = %if.cond.162
  br label %if.merge.162

if.merge.162:                                     ; preds = %if.else.162, %if.merge.163
  %1399 = phi i32 [ %1397, %if.merge.163 ], [ %1216, %if.else.162 ]
  %1400 = phi i32 [ %1398, %if.merge.163 ], [ %1216, %if.else.162 ]
  br label %if.merge.160

if.merge.160:                                     ; preds = %if.merge.162, %if.merge.161
  %1401 = phi i32 [ %1216, %if.merge.161 ], [ %1399, %if.merge.162 ]
  %1402 = phi i32 [ undef, %if.merge.161 ], [ %1400, %if.merge.162 ]
  br label %while.cond.80

while.exit.80:                                    ; preds = %while.cond.80
  br label %if.cond.164

if.cond.164:                                      ; preds = %while.exit.80
  br i1 false, label %if.then.164, label %if.else.164

if.then.164:                                      ; preds = %if.cond.164
  br label %if.cond.165

if.cond.165:                                      ; preds = %if.then.164
  br i1 undef, label %if.then.165, label %if.else.165

if.then.165:                                      ; preds = %if.cond.165
  br label %if.merge.165

if.else.165:                                      ; preds = %if.cond.165
  br label %if.merge.165

if.merge.165:                                     ; preds = %if.else.165, %if.then.165
  br label %if.merge.164

if.else.164:                                      ; preds = %if.cond.164
  br label %if.cond.166

if.cond.166:                                      ; preds = %if.else.164
  br i1 true, label %if.then.166, label %if.else.166

if.then.166:                                      ; preds = %if.cond.166
  br label %if.cond.167

if.cond.167:                                      ; preds = %if.then.166
  %1403 = icmp sgt i32 %977, 32767
  br i1 %1403, label %if.then.167, label %if.else.167

if.then.167:                                      ; preds = %if.cond.167
  %1404 = sdiv i32 %977, 2
  %1405 = add i32 %1404, 65536
  %1406 = sub i32 %1405, 32768
  br label %if.merge.167

if.else.167:                                      ; preds = %if.cond.167
  %1407 = sdiv i32 %977, 2
  br label %if.merge.167

if.merge.167:                                     ; preds = %if.else.167, %if.then.167
  %1408 = phi i32 [ %1404, %if.then.167 ], [ %977, %if.else.167 ]
  %1409 = phi i32 [ %1406, %if.then.167 ], [ %1407, %if.else.167 ]
  br label %if.merge.166

if.else.166:                                      ; preds = %if.cond.166
  br label %if.merge.166

if.merge.166:                                     ; preds = %if.else.166, %if.merge.167
  %1410 = phi i32 [ %1408, %if.merge.167 ], [ %977, %if.else.166 ]
  %1411 = phi i32 [ %1409, %if.merge.167 ], [ %977, %if.else.166 ]
  br label %if.merge.164

if.merge.164:                                     ; preds = %if.merge.166, %if.merge.165
  %1412 = phi i32 [ %977, %if.merge.165 ], [ %1410, %if.merge.166 ]
  %1413 = phi i32 [ undef, %if.merge.165 ], [ %1411, %if.merge.166 ]
  br label %while.cond.68

while.exit.68:                                    ; preds = %while.cond.68
  br label %if.cond.168

if.cond.168:                                      ; preds = %while.exit.68
  %1414 = getelementptr inbounds [16 x i32], [16 x i32]* @SHIFT_TABL, i32 0, i32 %952
  %1415 = load i32, i32* %1414, align 4
  %1416 = icmp ne i32 %1415, %976
  br i1 %1416, label %if.then.168, label %if.merge.168

if.then.168:                                      ; preds = %if.cond.168
  ret i32 1

if.merge.168:                                     ; preds = %if.cond.168
  %1417 = add i32 %952, 1
  br label %while.cond.67

while.exit.67:                                    ; preds = %while.cond.67
  ret i32 0
}

define i32 @main() {
entry:
  %0 = call i32 @long_func()
  ret i32 %0
}
