./build/bin/compiler ./classtest/mytest/simple.sy -o test_output.s
./build/bin/compiler --emit-ir ./classtest/mytest/simple.sy -o test_output.ir
./build/bin/compiler --emit-mir ./classtest/mytest/simple.sy -o test_output.mir -d -l try.mlog