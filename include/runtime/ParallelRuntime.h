#pragma once

#ifdef __cplusplus
extern "C" {
#endif

// 并行运行时接口定义

// 获取可用线程数
int get_num_threads(void);

// 设置线程数
void set_num_threads(int num_threads);

// 线程创建和管理
typedef struct {
    void (*func)(int start, int end, void** args);
    int start;
    int end;
    void** args;
    int thread_id;
} thread_task_t;

// 创建线程执行任务
int clone_thread(void (*func)(int, int, void**), int start, int end, void** args);

// 等待指定线程完成
void wait_thread(int thread_id);

// 等待所有线程完成
void wait_all_threads(int* thread_ids, int count);

// 线程同步原语
typedef struct {
    volatile int value;
    int padding[15]; // 避免false sharing
} atomic_int_t;

// 原子操作
int atomic_add(atomic_int_t* ptr, int value);
int atomic_sub(atomic_int_t* ptr, int value);
int atomic_cas(atomic_int_t* ptr, int expected, int desired);

// 归约操作支持
typedef enum {
    REDUCTION_ADD,
    REDUCTION_MUL,
    REDUCTION_MIN,
    REDUCTION_MAX,
    REDUCTION_AND,
    REDUCTION_OR,
    REDUCTION_XOR
} reduction_op_t;

// 执行归约操作
void perform_reduction(void* local_results, void* global_result, 
                      int count, int element_size, reduction_op_t op);

// 内存管理
void* parallel_malloc(size_t size);
void parallel_free(void* ptr);

// 线程本地存储
void* get_thread_local_storage(int thread_id);
void set_thread_local_storage(int thread_id, void* data);

// 负载均衡支持
typedef struct {
    int total_iterations;
    int num_threads;
    int chunk_size;
    volatile int next_chunk;
    atomic_int_t completed_chunks;
} work_scheduler_t;

// 初始化工作调度器
void init_work_scheduler(work_scheduler_t* scheduler, int total_iterations, 
                        int num_threads, int chunk_size);

// 获取下一个工作块
int get_next_work_chunk(work_scheduler_t* scheduler, int* start, int* end);

// 标记工作块完成
void mark_chunk_completed(work_scheduler_t* scheduler);

// NUMA支持（如果需要）
#ifdef ENABLE_NUMA
int get_numa_node_count(void);
void bind_thread_to_numa_node(int thread_id, int node_id);
void* numa_alloc(size_t size, int node_id);
void numa_free(void* ptr, size_t size);
#endif

// 性能监控
typedef struct {
    long long start_time;
    long long end_time;
    int thread_count;
    int total_iterations;
    double efficiency;
} parallel_stats_t;

void start_parallel_timing(parallel_stats_t* stats);
void end_parallel_timing(parallel_stats_t* stats);
double calculate_parallel_efficiency(const parallel_stats_t* stats);

#ifdef __cplusplus
}
#endif
