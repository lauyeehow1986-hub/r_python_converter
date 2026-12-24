#ifndef PYRT_SHA512_H
#define PYRT_SHA512_H

#include <stddef.h>
#include <stdint.h>

/* `size` is 64 for SHA-512 and 48 for SHA-384, which starts from other values. */
void pyrt_sha512(const uint8_t* msg, size_t len, uint8_t out[64], int size);

#endif
