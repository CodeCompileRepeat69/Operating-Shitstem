#pragma once

#include <setjmp.h>

extern jmp_buf exception_jump;
extern int     exception;
extern void*   exceptionData;

typedef enum {
  E_READ   = 1,
  E_INTERN,
  E_CONS   ,
} ExceptionType;

typedef struct {
  int   line;
  char *file;
  char *function;
} SourceLocation;

typedef struct {
  SourceLocation location;
  int            column;
  int            line;
  char          *file;
  char          *message;
} ReadException;


ReadException *_make_read_exception(const int   line,
				    const char *file,
				    const char *function,
				    const char *message);

#define READ_EX_FMT \
  "%s:%d $s in %s while reading %s:%d:%d"

#define READ_EX_FMT_A(ex)			\
  ex->location.file,				\
    ex->location.line,				\
    ex->message,				\
    ex->location.function,			\
    ex->file,					\
    ex->line,					\
    ex->column					\


#define make_read_exception(msg)					\
  do {									\
    exceptionData = (void*)_make_read_exception(__LINE__,		\
						__FILE__,		\
						__func__,		\
						msg);			\
  } while(0);


#define try if ((exception = setjmp(exception_jump)) == 0)
#define catch else
#define throw(x) longjmp(exception_jump, x)
