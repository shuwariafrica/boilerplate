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

#include <stdbool.h>
#include <stdint.h>

/* A model load's loop: the progress callback before each of `tensors` tensors of `work` units of busy work, its
 * false stopping the load, and with 1.0 at the end. */
typedef bool (*boilerplate_test_progress)(float, void *);

static volatile int64_t stopped_at = -1;
static volatile uint64_t work_sink;

bool boilerplate_test_load(boilerplate_test_progress progress, void *data, int64_t tensors, int64_t work) {
    boilerplate_test_progress volatile p = progress;
    stopped_at = -1;
    for (int64_t i = 0; i < tensors; i++) {
        if (!p((float)i / (float)tensors, data)) {
            stopped_at = i;
            return false;
        }
        for (int64_t w = 0; w < work; w++) work_sink += (uint64_t)w;
    }
    return p(1.0f, data);
}

/* The tensor the last load stopped at, or -1 where it ran whole. */
int64_t boilerplate_test_stopped_at(void) { return stopped_at; }
