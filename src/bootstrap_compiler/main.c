#include <stdio.h>
#include <stdint.h>
#include "./types.h"
#include <setjmp.h>
#include <stdlib.h>
#include <string.h>
#include "./array.h"
#include <errno.h>
#include "./exception.h"
#include "./print.h"

ReadPool   readPool = {0};
ReadTable  readTable = {0};
jmp_buf    exception_jump;
int        exception;
String     nil_name = {.items    = "NIL", .count    = 3, .capacity = 3};
ReadStatus readStatus = {0};
void*      exceptionData = NULL;

int main(int argc, char **argv) {
  if (argc < 2) {
    fprintf(stderr, "[ERROR] File not specified\n");
    return 1;
  }
  FILE *input = fopen(argv[1], "r");
  if (!input) {
    fprintf(stderr, "[ERROR] I/O error: %s\n", strerror(errno));
    return 1;
  }
  uint64_t value1 = 1;
  uint64_t value2 = value1 | (0x01LL << 62);
  uint64_t value3 = value2 & ~(0b11LL << 62);

  printf("value1=%lu, value2=%lu,value3=%lu\n", value1, value2, value3);
  readStatus.filename = argv[1];
  try {
    print(read(input));
    putchar('\n');
  } catch {
    switch (exception) {
    case E_READ: {
      printf("[ERROR] Read\n");
      ReadException *ex = (ReadException*)exceptionData;
      printf("[ERROR] " "%s:%d %s in %s while reading %s:%d:%d" "\n",
	     ex->location.file,
	     ex->location.line,
	     ex->message,
	     ex->location.function,
	     ex->file,
	     ex->line,
	     ex->column);
    } break;
    case E_INTERN:
    case E_CONS:
    }
    printf("%d\n", exception);
    return 1;
  };
}
