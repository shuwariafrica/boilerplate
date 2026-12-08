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

/* Boehm's count of the bytes allocated since the start, or -1 where Boehm is not the collector linked. */
#ifdef _WIN32
long long boilerplate_test_gc_total_bytes(void) { return -1; }
#else
#define _GNU_SOURCE
#include <dlfcn.h>
#include <stddef.h>

long long boilerplate_test_gc_total_bytes(void) {
    static size_t (*total)(void) = 0;
    static int looked = 0;
    if (!looked) {
        total = (size_t (*)(void))dlsym(RTLD_DEFAULT, "GC_get_total_bytes");
        looked = 1;
    }
    return total ? (long long)total() : -1;
}
#endif
