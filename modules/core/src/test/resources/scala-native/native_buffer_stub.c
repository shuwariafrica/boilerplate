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
#include <stdio.h>
#include <string.h>

/* Calls shaped as an inference library's that report the room they need, each by one of its conventions. */

/* The piece of `token`, "<token>|" written token % 7 + 1 times; -size when `length` is short. */
int32_t boilerplate_test_piece(int32_t token, char *buf, int32_t length) {
    char one[16];
    int k = snprintf(one, sizeof one, "%d|", token);
    int32_t size = k * (token % 7 + 1);
    if (length < size) return -size;
    for (int i = 0; i < token % 7 + 1; i++) memcpy(buf + i * k, one, (size_t)k);
    return size;
}

/* `n` ten-byte messages: the total, writing what fits. */
int32_t boilerplate_test_template(int32_t n, char *buf, int32_t length) {
    int32_t total = n * 10;
    for (int32_t i = 0; i < total && i < length; i++) buf[i] = (char)('a' + (i / 10) % 26);
    return total;
}

/* snprintf of a value, one byte short of its terminator; -1 for an unknown key. */
int32_t boilerplate_test_meta(const char *key, char *buf, size_t size) {
    if (strcmp(key, "general.name") != 0) {
        if (size > 0) buf[0] = 0;
        return -1;
    }
    return snprintf(buf, size, "%s", "a-model-name-of-forty-bytes-0123456789AB");
}

/* One token a byte, valued as the byte; -count when `max` is short. */
int32_t boilerplate_test_tokens(const char *text, int32_t length, int32_t *tokens, int32_t max) {
    if (max < length) return -length;
    for (int32_t i = 0; i < length; i++) tokens[i] = (unsigned char)text[i];
    return length;
}
