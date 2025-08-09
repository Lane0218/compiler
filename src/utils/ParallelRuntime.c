#include "ParallelRuntime.h"
#include <pthread.h>
#include <stdlib.h>
#include <unistd.h>
#include <sched.h>
#include <stdatomic.h>

// 全局变量
static pthread_t* threads = NULL;
static thread_info_t* thread_infos = NULL;
static int current_num_threads = 0;
static __thread int thread_local_id = -1;

// 线程入口函数
static void* thread_entry(void* arg) {
    thread_info_t* info = (thread_info_t*)arg;
    thread_local_id = info->thread_id;
    
    // 执行用户函数
    if (info->func_ptr) {
        void (*user_func)(void*) = (void (*)(void*))info->func_ptr;
        user_func(info->args);
    }
    
    // 线程完成时递减屏障计数器
    if (info->barrier_counter) {
        __atomic_dec((volatile int*)info->barrier_counter);
    }
    
    return NULL;
}

int __create_threads(int num_threads, void* func_ptr, void* args) {
    if (num_threads <= 0 || num_threads > 64) {
        return -1; // 限制最大线程数
    }
    
    // 清理之前的线程资源
    if (threads) {
        __join_threads();
    }
    
    // 分配内存
    threads = (pthread_t*)malloc(num_threads * sizeof(pthread_t));
    thread_infos = (thread_info_t*)malloc(num_threads * sizeof(thread_info_t));
    
    if (!threads || !thread_infos) {
        free(threads);
        free(thread_infos);
        return -1;
    }
    
    current_num_threads = num_threads;
    
    // 创建线程
    for (int i = 0; i < num_threads; i++) {
        thread_infos[i].thread_id = i;
        thread_infos[i].func_ptr = func_ptr;
        thread_infos[i].args = args;
        thread_infos[i].barrier_counter = NULL;
        
        if (pthread_create(&threads[i], NULL, thread_entry, &thread_infos[i]) != 0) {
            // 创建失败，清理已创建的线程
            for (int j = 0; j < i; j++) {
                pthread_cancel(threads[j]);
                pthread_join(threads[j], NULL);
            }
            free(threads);
            free(thread_infos);
            threads = NULL;
            thread_infos = NULL;
            current_num_threads = 0;
            return -1;
        }
    }
    
    return 0;
}

void __join_threads(void) {
    if (!threads || current_num_threads <= 0) {
        return;
    }
    
    // 等待所有线程完成
    for (int i = 0; i < current_num_threads; i++) {
        pthread_join(threads[i], NULL);
    }
    
    // 清理资源
    free(threads);
    free(thread_infos);
    threads = NULL;
    thread_infos = NULL;
    current_num_threads = 0;
}

int __get_thread_id(void) {
    return thread_local_id;
}

void __barrier_wait(volatile int* barrier_counter) {
    if (!barrier_counter) return;
    
    // 自旋等待直到所有线程完成
    while (*barrier_counter > 0) {
        __cpu_pause();
    }
}

void __barrier_init(volatile int* barrier_counter, int num_threads) {
    if (barrier_counter) {
        *barrier_counter = num_threads;
    }
}

void __lock(volatile int* lock_ptr) {
    if (!lock_ptr) return;
    
    // 简单的自旋锁实现
    while (__atomic_cas(lock_ptr, 0, 1) == 0) {
        __cpu_pause();
    }
}

void __unlock(volatile int* lock_ptr) {
    if (lock_ptr) {
        *lock_ptr = 0;
    }
}

int __atomic_dec(volatile int* ptr) {
    if (!ptr) return 0;
    return atomic_fetch_sub((atomic_int*)ptr, 1) - 1;
}

int __atomic_inc(volatile int* ptr) {
    if (!ptr) return 0;
    return atomic_fetch_add((atomic_int*)ptr, 1) + 1;
}

int __atomic_cas(volatile int* ptr, int expected, int desired) {
    if (!ptr) return 0;
    return atomic_compare_exchange_strong((atomic_int*)ptr, &expected, desired) ? 1 : 0;
}

void __cpu_pause(void) {
#if defined(__x86_64__) || defined(__i386__)
    __asm__ __volatile__("pause" ::: "memory");
#elif defined(__aarch64__) || defined(__arm__)
    __asm__ __volatile__("yield" ::: "memory");
#else
    // 通用实现：短暂睡眠
    usleep(1);
#endif
}

int __get_cpu_count(void) {
    return sysconf(_SC_NPROCESSORS_ONLN);
}

int __set_thread_affinity(int thread_id, int cpu_id) {
    if (thread_id < 0 || thread_id >= current_num_threads || !threads) {
        return -1;
    }
    
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(cpu_id, &cpuset);
    
    return pthread_setaffinity_np(threads[thread_id], sizeof(cpu_set_t), &cpuset);
}
