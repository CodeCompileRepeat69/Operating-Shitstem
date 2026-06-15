#include <stdio.h>
#include <stdint.h>
#include "./types.h"
#include <setjmp.h>
#include <stdlib.h>
#include <string.h>
#include "./array.h"
#include "./exception.h"
#include "./print.h"

char *symbol_chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_*+%=";
char *symbol_stop  = "\n\t\r ";

int readchar(FILE* stream) {
  int c = fgetc(stream);
  printf("%c\n", c);
  switch (c) {
  case '\n': {readStatus.line++; readStatus.column = 0;}  break;
  case EOF:  {readStatus.eof = 1;} break;
  default:
    readStatus.column++;
  }
  return c;
}

Object readSpace(FILE* stream, char c) {
  int i = 0;
  do {
    i == readchar(stream);
  } while (i == ' '  ||
	   i == '\t' ||
	   i == '\n' ||
	   i == '\r' ||
	   i == EOF);
  ungetc(i, stream);
}

Object readSymbol(FILE* stream, char c) {
  char r = c;
  String str = {0};
  do {
    if (strchr(symbol_chars, r)) {
      arr_append(str, r);
    } else if (strchr(symbol_stop, r)) {
      goto success;
    } else if (r == ')') {
      ungetc(r, stream);
      goto success;
    } else {
      printf("READCHARACTER: %c\n", c);
      make_read_exception("Invalid symbol character");
      throw(E_READ);
    }
  } while ((r = readchar(stream)) != EOF);
 success:
  return intern(str);
}

typedef struct {
  Object *items;
  int     count;
  int     capacity;
} Objects;

Object readCons(FILE* stream, char c) {
  int nc = 0;
  Object
    object = nil,
    read_o = nil,
    cur    = nil;

  Objects objects = {0};

  while (nc != ')') {
    while ((read_o = read(stream)) != nil) {
      arr_append(objects, read_o);
    }
    cur = cons(nil, nil);
    object = cur;
    setCar(cur, objects.items[1]);
    cur = cdr(cur);
    for (int i = 1; i < objects.count; i++) {
      cur = cons(nil, nil);
      setCar(cur, objects.items[i]);
      cur = cdr(cur);
    }
    nc = readchar(stream);
    if (nc == ')') break;
  }
  return object;
}


Object read(FILE* stream) {
  if (!readStatus.initialized) {
    ReadEntry entry;
    for (char c = 'A'; c != 'Z'; c++) {
      entry =  (ReadEntry){.character = c, .fn = readSymbol};
      arr_append(readTable, entry);
    }
    entry = {.character = '(', .fn = readCons}; arr_append(readTable, entry);

    arr_append(readTable, entry);
  }
  int c = readchar(stream);
  if (c == EOF) {
    ReadException *ex = malloc(sizeof(ReadException));
    make_read_exception("End of file");
    throw(E_READ);
  }
  for (int i = 0; i < readTable.count; i++) {
    if (c == readTable.items[i].character) {
      return readTable.items[i].fn(stream, c);
    }
  }
  make_read_exception("Unsupported character");
  throw(E_READ);
  return 696969; // lol
}
