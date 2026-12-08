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

#include <stdatomic.h>
#include <stdbool.h>
#include <string.h>

/*
 * The polls a C library calls through the function pointer and user data `StopFlag` gives it: one relaxed
 * load of the flag's cell, entering nothing of the Scala runtime.
 */
static bool scalanative_boilerplate_stop_poll_bool(void *cell) {
    return atomic_load_explicit((_Atomic int *)cell, memory_order_relaxed) != 0;
}

static int scalanative_boilerplate_stop_poll_int(void *cell) {
    return atomic_load_explicit((_Atomic int *)cell, memory_order_relaxed) != 0;
}

// A progress callback: records the fraction in the int after the flag, and answers to go on while the flag is clear.
static bool scalanative_boilerplate_stop_progress(float progress, void *cell) {
    int bits;
    memcpy(&bits, &progress, sizeof bits);
    atomic_store_explicit((_Atomic int *)cell + 1, bits, memory_order_relaxed);
    return atomic_load_explicit((_Atomic int *)cell, memory_order_relaxed) == 0;
}

bool (*scalanative_boilerplate_stop_poll_bool_address(void))(void *) { return &scalanative_boilerplate_stop_poll_bool; }

bool (*scalanative_boilerplate_stop_progress_address(void))(float, void *) { return &scalanative_boilerplate_stop_progress; }

int (*scalanative_boilerplate_stop_poll_int_address(void))(void *) { return &scalanative_boilerplate_stop_poll_int; }
