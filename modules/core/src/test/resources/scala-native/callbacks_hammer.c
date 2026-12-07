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

#include <stdint.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#endif

/* Foreign threads - a C library's own, unknown to Scala - calling back into Scala with tokens. The callback
 * returns 1 when the token named the object stored for it, 0 when the registry reported it absent, and -1
 * when it named another object. */
typedef int32_t (*hammer_callback)(void *token);

typedef struct {
    hammer_callback callback;
    void *const *tokens;
    int32_t n_tokens;
    int32_t iterations;
    int64_t found, absent, wrong;
} hammer_arg;

#ifdef _WIN32
static DWORD WINAPI hammer_thread(LPVOID a)
#else
static void *hammer_thread(void *a)
#endif
{
    hammer_arg *h = (hammer_arg *)a;
    for (int32_t k = 0; k < h->iterations; k++) {
        int32_t r = h->callback(h->tokens[k % h->n_tokens]);
        if (r == 1) h->found++; else if (r == 0) h->absent++; else h->wrong++;
    }
    return 0;
}

/* Runs up to 64 foreign threads over the token table; writes found, absent and wrong into out[0..2]. */
void boilerplate_test_hammer(hammer_callback callback, void *const *tokens, int32_t n_tokens, int32_t n_threads,
                             int32_t iterations, int64_t *out) {
    hammer_arg args[64];
#ifdef _WIN32
    HANDLE threads[64];
#else
    pthread_t threads[64];
#endif
    if (n_threads > 64) n_threads = 64;
    for (int32_t t = 0; t < n_threads; t++) {
        args[t] = (hammer_arg){callback, tokens, n_tokens, iterations, 0, 0, 0};
#ifdef _WIN32
        threads[t] = CreateThread(0, 0, hammer_thread, &args[t], 0, 0);
#else
        pthread_create(&threads[t], 0, hammer_thread, &args[t]);
#endif
    }
    out[0] = out[1] = out[2] = 0;
    for (int32_t t = 0; t < n_threads; t++) {
#ifdef _WIN32
        WaitForSingleObject(threads[t], INFINITE);
        CloseHandle(threads[t]);
#else
        pthread_join(threads[t], 0);
#endif
        out[0] += args[t].found;
        out[1] += args[t].absent;
        out[2] += args[t].wrong;
    }
}
