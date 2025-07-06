/**
 * @file ARMPass.h
 * @brief ARM指令级优化Pass基类
 * 
 * 本文件定义了ARM指令级优化Pass的基类，作为所有具体优化Pass的共同接口。
 * 每个具体的优化Pass都应该继承自这个基类，并实现其中的方法。
 */

#ifndef ARM_PASS_H
#define ARM_PASS_H

#include "ARM.h"
#include <string>

namespace Target {
namespace ARM {

/**
 * @brief ARM优化Pass基类
 * 
 * 所有ARM指令级优化Pass都应继承此类，并实现runOnFunction和getName方法。
 */
class ARMPass {
public:
    ARMPass() = default;
    virtual ~ARMPass() = default;

    /**
     * @brief 对单个函数执行优化
     * 
     * @param func ARM函数
     * @return true 如果函数被修改
     * @return false 如果函数未被修改
     */
    virtual bool runOnFunction(ARMFunction* func) = 0;

    /**
     * @brief 获取Pass名称
     * 
     * @return Pass名称
     */
    virtual std::string getName() const = 0;
};

} // namespace ARM
} // namespace Target

#endif // ARM_PASS_H 