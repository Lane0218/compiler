#pragma once

#ifdef __cplusplus
extern "C" {
#endif

/**
 * @brief 并行运行时支持库
 * 
 * 提供轻量级的线程管理和同步原语，用于支持自动并行化的循环
 */

// 线程管理
typedef struct {
    int thread_id;
    void* func_ptr;
    void* args;
    volatile int* barrier_counter;
} thread_info_t;

/**
 * @brief 创建指定数量的线程
 * @param num_threads 线程数量
 * @param func_ptr 线程执行的函数指针
 * @param args 传递给线程函数的参数
 * @return 0表示成功，非0表示失败
 */
int __create_threads(int num_threads, void* func_ptr, void* args);

/**
 * @brief 等待所有线程完成
 */
void __join_threads(void);

/**
 * @brief 获取当前线程ID
 * @return 线程ID (0到num_threads-1)
 */
int __get_thread_id(void);

/**
 * @brief 屏障同步 - 等待所有线程到达屏障点
 * @param barrier_counter 屏障计数器的指针
 */
void __barrier_wait(volatile int* barrier_counter);

/**
 * @brief 初始化屏障计数器
 * @param barrier_counter 屏障计数器的指针
 * @param num_threads 参与同步的线程数量
 */
void __barrier_init(volatile int* barrier_counter, int num_threads);

/**
 * @brief 锁操作（简单的自旋锁）
 * @param lock_ptr 锁变量的指针
 */
void __lock(volatile int* lock_ptr);

/**
 * @brief 解锁操作
 * @param lock_ptr 锁变量的指针
 */
void __unlock(volatile int* lock_ptr);

/**
 * @brief 原子递减操作
 * @param ptr 要递减的变量指针
 * @return 递减后的值
 */
int __atomic_dec(volatile int* ptr);

/**
 * @brief 原子递增操作
 * @param ptr 要递增的变量指针
 * @return 递增后的值
 */
int __atomic_inc(volatile int* ptr);

/**
 * @brief 原子比较并交换操作
 * @param ptr 目标变量指针
 * @param expected 期望值
 * @param desired 新值
 * @return 如果交换成功返回1，否则返回0
 */
int __atomic_cas(volatile int* ptr, int expected, int desired);

/**
 * @brief CPU暂停指令（用于自旋等待时减少功耗）
 */
void __cpu_pause(void);

/**
 * @brief 获取CPU核心数量
 * @return CPU核心数量
 */
int __get_cpu_count(void);

/**
 * @brief 设置线程亲和性（绑定到特定CPU核心）
 * @param thread_id 线程ID
 * @param cpu_id CPU核心ID
 * @return 0表示成功，非0表示失败
 */
int __set_thread_affinity(int thread_id, int cpu_id);

#ifdef __cplusplus
}
#endif
