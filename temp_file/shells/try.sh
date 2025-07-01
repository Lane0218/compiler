TESTFILE=./classtest/mytest/simple.sy
./build/bin/compiler --enable-ir-opt "$TESTFILE" -o test_output.s -d -l trys.log
./build/bin/compiler --emit-ir --enable-ir-opt "$TESTFILE" -o test_output.ir
./build/bin/compiler --emit-mir "$TESTFILE" -o test_output.mir -d -l trym.log