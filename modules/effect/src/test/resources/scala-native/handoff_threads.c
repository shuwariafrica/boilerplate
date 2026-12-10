#include <stdint.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#endif

/* A C library's own threads, unknown to Scala, each calling back into Scala `per` times. */
typedef void (*handoff_callback)(int32_t value, int64_t thread);

typedef struct {
    handoff_callback callback;
    int32_t base;
    int32_t per;
} handoff_job;

#ifdef _WIN32
static DWORD WINAPI handoff_thread(LPVOID arg)
#else
static void *handoff_thread(void *arg)
#endif
{
    handoff_job *job = (handoff_job *)arg;
    for (int32_t i = 0; i < job->per; i++) job->callback(job->base + i, (int64_t)(job->base / job->per));
    return 0;
}

/* Starts `threads` threads, at most 64, thread t calling `callback` with t * per to t * per + per - 1 in order, and
 * joins them. Returns 0, or -1 for a count out of range and -2 where a thread could not start. */
int32_t handoff_run(handoff_callback callback, int32_t threads, int32_t per) {
    handoff_job jobs[64];
#ifdef _WIN32
    HANDLE ids[64];
#else
    pthread_t ids[64];
#endif
    if (threads < 1 || threads > 64 || per < 1) return -1;
    int32_t started = 0;
    for (int32_t t = 0; t < threads; t++) {
        jobs[t] = (handoff_job){callback, t * per, per};
#ifdef _WIN32
        ids[t] = CreateThread(0, 0, handoff_thread, &jobs[t], 0, 0);
        if (ids[t] == 0) break;
#else
        if (pthread_create(&ids[t], 0, handoff_thread, &jobs[t]) != 0) break;
#endif
        started++;
    }
    for (int32_t t = 0; t < started; t++) {
#ifdef _WIN32
        WaitForSingleObject(ids[t], INFINITE);
        CloseHandle(ids[t]);
#else
        pthread_join(ids[t], 0);
#endif
    }
    return started == threads ? 0 : -2;
}
