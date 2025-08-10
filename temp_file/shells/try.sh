TESTFILE=./classtest/mytest/simple.sy
rm -f ./test_results/trym.log ./test_results/trys.log ./test_results/trym_iropt.log ./test_results/trys_iropt.log
./build/bin/compiler --emit-ir "$TESTFILE" -o ./test_results/test_output.ir 
./build/bin/compiler --emit-mir "$TESTFILE" -o ./test_results/test_output.mir -d -l ./test_results/trym.log
./build/bin/compiler "$TESTFILE" -o ./test_results/test_output.s -d -l ./test_results/trys.log
./build/bin/compiler --emit-opt-ir "$TESTFILE" -o ./test_results/test_output_iropt.ir
./build/bin/compiler --emit-mir --enable-ir-opt "$TESTFILE" -o ./test_results/test_output_iropt.mir -d -l ./test_results/trym_iropt.log
./build/bin/compiler --enable-ir-opt "$TESTFILE" -o ./test_results/test_output_iropt.s -l ./test_results/trys_iropt.log