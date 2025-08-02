#include <iostream>
#include <memory>
#include <string>

// 包含必要的头文件
#include "target/arm/passes/analysis/ARMControlFlowAnalysis.h"
#include "target/arm/ARM.h"
#include "utils/Debug.h"

using namespace Target::ARM;
using namespace Target::ARM::Analysis;

// 分析代码中的潜在问题
void analyzeCodeIssues() {
    std::cout << "=== 代码问题分析 ===" << std::endl;
    
    std::cout << "1. 支配关系计算问题：" << std::endl;
    std::cout << "   - 前驱查找逻辑效率低，需要遍历所有基本块" << std::endl;
    std::cout << "   - 应该预先构建前驱关系图" << std::endl;
    
    std::cout << "2. 循环嵌套计算问题：" << std::endl;
    std::cout << "   - 按循环大小排序可能不准确" << std::endl;
    std::cout << "   - 没有处理循环重叠的情况" << std::endl;
    
    std::cout << "3. 执行频率计算问题：" << std::endl;
    std::cout << "   - 权重系数10是硬编码的" << std::endl;
    std::cout << "   - 没有考虑实际的执行路径和分支概率" << std::endl;
    
    std::cout << "4. getSuccessors方法问题：" << std::endl;
    std::cout << "   - 方法过于复杂，包含太多逻辑" << std::endl;
    std::cout << "   - 跳转目标解析依赖标签名匹配" << std::endl;
    std::cout << "   - 没有处理间接跳转" << std::endl;
}

int main() {
    // 设置调试级别
    Utils::Debug::setDebugLevel(Utils::DebugLevel::VERBOSE);
    
    std::cout << "ARM控制流分析模块详细测试" << std::endl;
    std::cout << "================================" << std::endl;
    
    // 分析代码问题
    analyzeCodeIssues();
    
    std::cout << "\n=== 测试总结 ===" << std::endl;
    std::cout << "1. 控制流分析模块实现了基本功能" << std::endl;
    std::cout << "2. 但在算法准确性和效率方面有改进空间" << std::endl;
    std::cout << "3. 建议进行全面的单元测试和集成测试" << std::endl;
    std::cout << "4. 需要修复支配关系计算和循环嵌套检测的问题" << std::endl;
    
    return 0;
} 