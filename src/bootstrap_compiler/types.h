#pragma once
#include <stdint.h>
#include <stdio.h>

typedef enum {
  RT_CONS,
  RT_SYMBOL,
  RT_NUMBER,
  RT_STRING,
} ReadType;

typedef uint64_t Object;

#define nil 0

typedef struct {
  char *items;
  int   count;
  int   capacity;
} String;

extern String nil_name;

typedef struct {
  String *items;
  int     count;
  int     capacity;
} ReadPool;

Object intern	(String string);
Object cons	(Object car, Object cdr);
Object mkString	(char *string);
Object pushInt	(int64_t number);
Object car      (Object cons);
Object cdr      (Object cons);
void   setCar   (Object cons, Object newCar);
void   setCdr   (Object cons, Object newCdr);
Object read     (FILE *streamò);

#define get_flag(x) x >> 62
#define symbolp(x) (get_flag(x) == RT_SYMBOL)
#define consp(x)     (get_flag(x) == RT_CONS)
#define numberp(x) (get_flag(x) == RT_NUMBER)

#define mark_cons(x)   (Object)x
#define mark_symbol(x) (Object)(((uint64_t)x) | (((uint64_t) RT_SYMBOL) << 62))
#define mark_number(x) (Object)(((uint64_t)x) | (((uint64_t) RT_NUMBER) << 62))
#define mark_string(x) (Object)(((uint64_t)x) | (((uint64_t) RT_STRING) << 62))

#define unmark_cons(x)   (Object)x
#define unmark_symbol(x) (Object)(((uint64_t)x) & ~(((uint64_t) RT_SYMBOL) << 62))
#define unmark_number(x) (Object)(((uint64_t)x) & ~(((uint64_t) RT_NUMBER) << 62))
#define unmark_string(x) (Object)(((uint64_t)x) & ~(((uint64_t) RT_STRING) << 62))

Object readSymbol (FILE* stream, char c);
Object readCons   (FILE* stream, char c);
Object readSpace  (FILE* stream, char c);

String symbolName(Object object);

typedef Object (*readCallback)(FILE*, char c);

typedef struct {
  char character;
  readCallback fn;
} ReadEntry;

typedef struct {
  ReadEntry *items;
  int        count;
  int        capacity;
} ReadTable;

typedef struct {
  char *filename;
  int   line;
  int   column;
  int   eof;
  int   initialized;
} ReadStatus;

extern ReadStatus readStatus;
extern ReadTable  readTable;
