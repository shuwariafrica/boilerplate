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
#include <stdlib.h>

/* Stands in for an inference library's seams: a logits row it owns, NULL for an invalid output id, and a
 * tokeniser that writes into the caller's buffer and returns the count it needs, negated, when too short. */
static float *logits_buffer = 0;

float *boilerplate_test_logits(int32_t n_vocab) {
    if (logits_buffer == 0) logits_buffer = (float *)malloc(sizeof(float) * (size_t)n_vocab);
    for (int32_t i = 0; i < n_vocab; i++) logits_buffer[i] = (float)((i * 7919) % 100003) / 1000.0f;
    logits_buffer[n_vocab / 3] = 1000.0f;
    return logits_buffer;
}

float *boilerplate_test_logits_ith(int32_t i) { return i < 0 ? 0 : logits_buffer; }

int32_t boilerplate_test_tokenize(const char *text, int32_t text_len, int32_t *tokens, int32_t n_tokens_max) {
    if (text_len > n_tokens_max) return -text_len;
    for (int32_t i = 0; i < text_len; i++) tokens[i] = (int32_t)(unsigned char)text[i] + 1000;
    return text_len;
}

/* Holds a blob by address, as a database binds one it is told stays valid, and hands that address back. */
static const void *blob_held = 0;
static int32_t blob_held_bytes = 0;

void boilerplate_test_blob_bind(const void *data, int32_t bytes) {
    blob_held = data;
    blob_held_bytes = bytes;
}

const void *boilerplate_test_blob(void) { return blob_held; }

int32_t boilerplate_test_blob_bytes(void) { return blob_held_bytes; }
