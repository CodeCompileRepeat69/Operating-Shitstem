#pragma once
#include <stdlib.h>

#define arr_append(xs, x)					   \
do {								   \
  if (xs.count >= xs.capacity) {				   \
    if (xs.capacity == 0) xs.capacity = 1;			   \
    else xs.capacity *= 2;					   \
    xs.items = realloc(xs.items, xs.capacity * sizeof(*xs.items)); \
  }								   \
  xs.items[xs.count++] = x;					   								   \
} while (0);
