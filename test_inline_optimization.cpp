#include "IR.h"
#include "IRBuilder.h"
#include "IRPassManager.h"
#include "passes/FunctionInlining.h"
#include <iostream>
#include <memory>

using namespace sysy;
using namespace IRpass;

// 创建一个简单的测试模块，模拟神经网络推理中的ReLU函数
std::unique_ptr<Module> createTestModule() {
    auto module = std::make_unique<Module>();
    
    // 创建ReLU函数: int relu_reg(int a)
    auto i32Type = Type::getI32Type();
    auto reluFuncType = FunctionType::get(i32Type, {i32Type});
    auto reluFunc = module->createFunction("relu_reg", reluFuncType);
    
    IRBuilder builder(reluFunc->getEntryBlock());
    
    // 获取参数
    auto arg = reluFunc->getEntryBlock()->getArgument(0);
    
    // 创建常量
    auto const127 = ConstantInt::get(i32Type, 127);  // 0x7F
    auto const0 = ConstantInt::get(i32Type, 0);
    
    // 创建基本块
    auto checkUpperBB = reluFunc->addBasicBlock("check_upper");
    auto checkLowerBB = reluFunc->addBasicBlock("check_lower");
    auto returnUpperBB = reluFunc->addBasicBlock("return_upper");
    auto returnLowerBB = reluFunc->addBasicBlock("return_lower");
    auto returnArgBB = reluFunc->addBasicBlock("return_arg");
    
    // Entry block: if (a > 0x7F)
    auto cmpUpper = builder.createICmpGTInst(arg, const127);
    builder.createCondBrInst(cmpUpper, returnUpperBB, checkLowerBB, {}, {});
    
    // Return upper block: return 0x7F
    builder.setInsertPoint(returnUpperBB);
    builder.createReturnInst(const127);
    
    // Check lower block: if (a < 0)
    builder.setInsertPoint(checkLowerBB);
    auto cmpLower = builder.createICmpLTInst(arg, const0);
    builder.createCondBrInst(cmpLower, returnLowerBB, returnArgBB, {}, {});
    
    // Return lower block: return 0
    builder.setInsertPoint(returnLowerBB);
    builder.createReturnInst(const0);
    
    // Return arg block: return a
    builder.setInsertPoint(returnArgBB);
    builder.createReturnInst(arg);
    
    // 创建计算函数，调用多次ReLU
    auto computeFuncType = FunctionType::get(i32Type, {i32Type, i32Type});
    auto computeFunc = module->createFunction("compute", computeFuncType);
    
    builder.setInsertPoint(computeFunc->getEntryBlock());
    auto arg1 = computeFunc->getEntryBlock()->getArgument(0);
    auto arg2 = computeFunc->getEntryBlock()->getArgument(1);
    
    // 模拟神经网络计算：多次调用ReLU
    auto sum = builder.createAddInst(arg1, arg2, "sum");
    auto relu1 = builder.createCallInst(reluFunc, {sum}, "relu1");
    
    auto mul = builder.createMulInst(arg1, arg2, "mul");
    auto relu2 = builder.createCallInst(reluFunc, {mul}, "relu2");
    
    auto result = builder.createAddInst(relu1, relu2, "result");
    auto finalRelu = builder.createCallInst(reluFunc, {result}, "final_relu");
    
    builder.createReturnInst(finalRelu);
    
    // 创建main函数
    auto mainFuncType = FunctionType::get(i32Type, {});
    auto mainFunc = module->createFunction("main", mainFuncType);
    
    builder.setInsertPoint(mainFunc->getEntryBlock());
    auto const10 = ConstantInt::get(i32Type, 10);
    auto const20 = ConstantInt::get(i32Type, 20);
    
    auto computeResult = builder.createCallInst(computeFunc, {const10, const20}, "compute_result");
    builder.createReturnInst(computeResult);
    
    return module;
}

void printModuleStats(Module* module, const std::string& phase) {
    std::cout << "\n=== " << phase << " ===" << std::endl;
    
    auto functions = module->getFunctions();
    for (auto& pair : *functions) {
        Function* func = pair.second;
        if (func->isExternal()) continue;
        
        int instCount = 0;
        int bbCount = func->getBasicBlocks().size();
        
        for (auto& bb : func->getBasicBlocks()) {
            instCount += bb->getInstructions().size();
        }
        
        std::cout << "Function " << func->getName() 
                  << ": " << bbCount << " blocks, " 
                  << instCount << " instructions" << std::endl;
    }
}

int main() {
    std::cout << "=== Function Inlining Optimization Test ===" << std::endl;
    
    // 创建测试模块
    auto module = createTestModule();
    
    // 打印优化前的统计信息
    printModuleStats(module.get(), "Before Optimization");
    
    // 创建Pass管理器并添加函数内联优化
    IRPassManager passManager(module.get());
    auto inlinePass = std::make_unique<FunctionInliningPass>();
    
    passManager.addPass(std::move(inlinePass));
    
    // 运行优化
    std::cout << "\n=== Running Function Inlining Optimization ===" << std::endl;
    bool changed = passManager.runOnModule(module.get());
    
    if (changed) {
        std::cout << "✓ Optimization applied successfully!" << std::endl;
    } else {
        std::cout << "✗ No optimizations were applied." << std::endl;
    }
    
    // 打印优化后的统计信息
    printModuleStats(module.get(), "After Optimization");
    
    // 打印优化统计
    passManager.printStatistics();
    
    std::cout << "\n=== Test completed ===" << std::endl;
    
    return 0;
}
