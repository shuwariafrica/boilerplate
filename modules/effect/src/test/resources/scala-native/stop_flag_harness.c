/*
 * Copyright (c) 2025, 2026 Boilerplate contributors.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

/* Scala Native compiles C as ISO C, under which glibc declares clock_gettime only on request. */
#if defined(__linux__)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdatomic.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#include <time.h>
#endif

/*
 * Stand-ins for the C libraries that poll a stop flag: ggml's CPU compute, which polls on the calling thread
 * after each graph node, a statement loop polling as SQLite's progress handler does, a model load reporting its
 * progress as llama's does, and a library's own thread. Threads and the clock come from each operating system's own calls.
 */

typedef bool (*sf_poll_bool)(void *);
typedef int (*sf_poll_int)(void *);

static int64_t sf_now(void) {
#ifdef _WIN32
    LARGE_INTEGER frequency, count;
    QueryPerformanceFrequency(&frequency);
    QueryPerformanceCounter(&count);
    return (count.QuadPart / frequency.QuadPart) * 1000000000LL +
           (count.QuadPart % frequency.QuadPart) * 1000000000LL / frequency.QuadPart;
#else
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (int64_t)t.tv_sec * 1000000000LL + t.tv_nsec;
#endif
}

bool sf_call_bool(sf_poll_bool poll, void *data) { return poll(data); }

int sf_call_int(sf_poll_int poll, void *data) { return poll(data); }

static void sf_work(int64_t work_ns) {
    int64_t end = sf_now() + work_ns;
    while (sf_now() < end) {
    }
}

/* Nodes of `work_ns` busy work, a poll after each; returns the nodes run, stopping after the one whose poll
 * answered stop, and keeps that count for sf_last_ran. */
static _Atomic int64_t sf_ran;

int64_t sf_compute(sf_poll_bool poll, void *data, int64_t nodes, int64_t work_ns) {
    sf_poll_bool volatile p = poll;
    for (int64_t n = 0; n < nodes; n++) {
        sf_work(work_ns);
        if (p(data)) {
            atomic_store(&sf_ran, n + 1);
            return n + 1;
        }
    }
    atomic_store(&sf_ran, nodes);
    return nodes;
}

int64_t sf_compute_int(sf_poll_int poll, void *data, int64_t steps, int64_t work_ns) {
    sf_poll_int volatile p = poll;
    for (int64_t n = 0; n < steps; n++) {
        sf_work(work_ns);
        if (p(data) != 0) {
            atomic_store(&sf_ran, n + 1);
            return n + 1;
        }
    }
    atomic_store(&sf_ran, steps);
    return steps;
}

int64_t sf_last_ran(void) { return atomic_load(&sf_ran); }

typedef bool (*sf_progress)(float, void *);

/* A model load, as llama's loader reports it: the callback before each tensor with the fraction loaded, the load
 * stopped at the first `false`, and the callback with 1.0 at the end. Keeps the tensor it stopped at, or -1, for
 * sf_stopped_at. */
static _Atomic int64_t sf_stopped;

bool sf_load(sf_progress progress, void *data, int64_t tensors, int64_t work_ns) {
    sf_progress volatile p = progress;
    atomic_store(&sf_stopped, -1);
    for (int64_t i = 0; i < tensors; i++) {
        if (!p((float)i / (float)tensors, data)) {
            atomic_store(&sf_stopped, i);
            return false;
        }
        sf_work(work_ns);
    }
    return p(1.0f, data);
}

int64_t sf_stopped_at(void) { return atomic_load(&sf_stopped); }

/* A library's own thread, never admitted to the Scala runtime: polls until the flag answers stop. */
typedef struct {
    sf_poll_bool poll;
    void *data;
    int64_t seen_at;
#ifdef _WIN32
    HANDLE thread;
#else
    pthread_t thread;
#endif
} sf_watch;

static void sf_watch_run(sf_watch *w) {
    sf_poll_bool volatile p = w->poll;
    int64_t n = 0, start = sf_now();
    /* Bounded at two seconds, so a poll that never answers stop fails its row instead of hanging the suite. */
    while (!p(w->data)) {
        n++;
        if ((n & 0xFFFFF) == 0 && sf_now() - start > 2000000000LL) {
            w->seen_at = -1;
            return;
        }
    }
    w->seen_at = sf_now();
}

#ifdef _WIN32
static DWORD WINAPI sf_watch_entry(LPVOID arg) {
    sf_watch_run((sf_watch *)arg);
    return 0;
}
#else
static void *sf_watch_entry(void *arg) {
    sf_watch_run((sf_watch *)arg);
    return NULL;
}
#endif

sf_watch *sf_watch_start(sf_poll_bool poll, void *data) {
    sf_watch *w = calloc(1, sizeof(sf_watch));
    w->poll = poll;
    w->data = data;
#ifdef _WIN32
    w->thread = CreateThread(NULL, 0, sf_watch_entry, w, 0, NULL);
#else
    pthread_create(&w->thread, NULL, sf_watch_entry, w);
#endif
    return w;
}

/* Joins the watcher; returns when it saw stop, or -1 when it gave up. */
int64_t sf_watch_join(sf_watch *w) {
#ifdef _WIN32
    WaitForSingleObject(w->thread, INFINITE);
    CloseHandle(w->thread);
#else
    pthread_join(w->thread, NULL);
#endif
    int64_t at = w->seen_at;
    free(w);
    return at;
}

int64_t sf_now_ns(void) { return sf_now(); }
