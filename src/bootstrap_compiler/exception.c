#include "./exception.h"
#include "./types.h"
#include <stdlib.h>

ReadException *_make_read_exception(const int   line,
				    const char *file,
				    const char *function,
				    const char *message) {
  ReadException *r = malloc(sizeof(ReadException));
  r->location.line	= line;
  r->location.file	= (char*)file;
  r->location.function	= (char*)function;
  r->column		= readStatus.column;
  r->line		= readStatus.line;
  r->file		= readStatus.filename;
  r->message		= (char*)message;
  return r;
}
