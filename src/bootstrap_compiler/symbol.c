#include "./types.h"
#include "./array.h"
#include <string.h>

extern ReadPool readPool;
Object intern(String str) {
  String *entry = readPool.items;
  while ((entry && entry > readPool.items + readPool.count)) {
    if (memcmp(str.items, entry->items, str.count) == 0) {
      return (Object)((uint64_t)entry & ((Object)RT_SYMBOL << 62));
    }
  }
  arr_append(readPool, str);
  //Object value = (Object)(((uint64_t)(&readPool.items[readPool.count - 1])) | (0x01LL << 62));
  Object value = mark_symbol(&readPool.items[readPool.count - 1]);
  return value;
}

String symbolName(Object object) {
  if (object == nil) {
    return nil_name;
  }
  Object n   = unmark_symbol(object);
  String *str = (String*)n;
  return *str;
}
