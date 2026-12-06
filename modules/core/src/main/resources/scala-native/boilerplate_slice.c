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

#include <stddef.h>
#include <stdint.h>

/*
 * Backs `Slice.constantTimeEquals`: OR-accumulates a ^ b over every byte, zero when equal. The empty asm
 * takes the accumulator as an in/out operand, which no optimiser can see through, so none can reason from
 * its value to an early exit - whatever clang the consumer's link uses.
 */
uint32_t scalanative_boilerplate_ct_diff(const uint8_t *a, const uint8_t *b, size_t n) {
    uint32_t acc = 0;
    for (size_t i = 0; i < n; i++) {
        acc |= (uint32_t)(a[i] ^ b[i]);
        __asm__ volatile("" : "+r"(acc));
    }
    return acc;
}

/*
 * Backs `Slice.wipe`. An erase must survive where the region is provably never read again (erase, then
 * free), which is where a plain memset is elided, so the destination is `volatile`. Hand-rolled because
 * `explicit_bzero` and `memset_s` are not present on every target toolchain.
 */
void scalanative_boilerplate_wipe(void *buffer, size_t length) {
    volatile unsigned char *p = (volatile unsigned char *)buffer;
    for (size_t i = 0; i < length; i++) {
        p[i] = (unsigned char)0;
    }
}
