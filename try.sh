TESTFILE=./classtest/mytest/simple.sy
rm -f ./test_results/trys_iropt.log
./build/bin/compiler --enable-ir-opt "$TESTFILE" -o ./test_results/test_output_iropt.s -d -l ./test_results/trys_iropt.log
aarch64-linux-gnu-gcc -static -o ./test_results/test_output_iropt ./test_results/test_output_iropt.s
qemu-aarch64 ./test_results/test_output_iropt
ret=$?
echo -e "${ret}"
rm -f ./test_results/test_output_iropt