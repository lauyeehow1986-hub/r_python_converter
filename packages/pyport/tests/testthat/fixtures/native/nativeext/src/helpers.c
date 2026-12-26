#include "helpers.h"

long long helper_gcd(long long a, long long b) {
  while (b) {
    long long rest = a % b;
    a = b;
    b = rest;
  }
  return a < 0 ? -a : a;
}
