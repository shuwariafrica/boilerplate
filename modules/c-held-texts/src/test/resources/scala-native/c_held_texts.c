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

/* Scala Native compiles C as ISO C, under which glibc declares nanosleep only on request. */
#if defined(__linux__)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
static void pause_ms(int ms) { Sleep((DWORD)ms); }
#else
#include <time.h>
static void pause_ms(int ms) {
    struct timespec t = {ms / 1000, (ms % 1000) * 1000000L};
    nanosleep(&t, NULL);
}
#endif

/* Reads `text` only after `ms` milliseconds, copying at most `max - 1` bytes of it into `out`; returns the bytes copied. */
int boilerplate_test_copy_after(const char *text, char *out, int max, int ms) {
    pause_ms(ms);
    size_t n = strlen(text);
    if (n >= (size_t)max) n = (size_t)max - 1;
    memcpy(out, text, n);
    out[n] = 0;
    return (int)n;
}

/* A table of addresses C keeps past the call that handed each over. */
static const char **table;

void boilerplate_test_table_init(int n) { table = calloc((size_t)n, sizeof(char *)); }

void boilerplate_test_table_put(int i, const char *p) { table[i] = p; }

/* Whether the bytes at entry `i` still start with `expected`. */
int boilerplate_test_table_matches(int i, const char *expected, int n) { return memcmp(table[i], expected, (size_t)n) == 0; }
