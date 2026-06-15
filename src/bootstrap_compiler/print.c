#include <stdio.h>
#include "./types.h"

void print(Object object) {
  switch (get_flag(object)) {
  case RT_CONS: {
    putchar('(');
    putchar(')');
  }break;
  case RT_STRING: {
  }break;
  case RT_SYMBOL: {
    String *str = (String*)unmark_symbol(object);
    printf("%*s", str->count, str->items);
  }break;
  case RT_NUMBER: {
  }break;
  }
  fflush(stdout);
}
