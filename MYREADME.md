## 解决antlr编译报错问题
```bash
cd antlr/antlr4-runtime-4.13.2/
cmake -S . -B build -DANTLR_JAR_LOCATION=$(realpath ../antlr-4.13.2-complete.jar) -DWITH_DEMO=True
cmake --build build -j4
cp dist/libantlr4-runtime.a runtime/libantlr4-runtime.a
cd ..
cd ..
rm -rf build/
cmake -S . -B build
cmake --build build -j8
./build/bin/sysyc -s ir ./classtest/test/01_add.sy
```