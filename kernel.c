#include "./types.h"

//Check if the compiler thinks you are targeting the wrong operating system.
//#if defined(__linux__)
//#error "You are not using a cross-compiler, you will most certainly run into trouble"
//#endif
//
///* This tutorial will only work for the 32-bit ix86 targets. */
//#if !defined(__i386__)
//#error "This tutorial needs to be compiled with a ix86-elf compiler"
//#endif

/* Hardware text mode color constants. */
enum vga_color {
	VGA_COLOR_BLACK		= 0,
	VGA_COLOR_BLUE		= 1,
	VGA_COLOR_GREEN		= 2,
	VGA_COLOR_CYAN		= 3,
	VGA_COLOR_RED		= 4,
	VGA_COLOR_MAGENTA	= 5,
	VGA_COLOR_BROWN		= 6,
	VGA_COLOR_LIGHT_GREY	= 7,
	VGA_COLOR_DARK_GREY	= 8,
	VGA_COLOR_LIGHT_BLUE	= 9,
	VGA_COLOR_LIGHT_GREEN	= 10,
	VGA_COLOR_LIGHT_CYAN	= 11,
	VGA_COLOR_LIGHT_RED	= 12,
	VGA_COLOR_LIGHT_MAGENTA = 13,
	VGA_COLOR_LIGHT_BROWN	= 14,
	VGA_COLOR_WHITE		= 15,
};


static inline uint8_t vga_entry_color(enum vga_color fg, enum vga_color bg) {
	return fg | bg << 4;
}

static inline uint16_t vga_entry(unsigned char uc, uint8_t color) {
	return (uint16_t) uc | (uint16_t) color << 8;
}

size_t strlen(const char* str) {
	size_t len = 0;
	while (str[len])
		len++;
	return len;
}

#define VGA_WIDTH   80
#define VGA_HEIGHT  25
#define VGA_MEMORY  0xB8000

size_t terminal_row;
size_t terminal_column;
uint8_t terminal_color;
uint16_t* terminal_buffer = (uint16_t*)VGA_MEMORY;

void terminal_initialize(void) {
	terminal_row = 0;
	terminal_column = 0;
	terminal_color = vga_entry_color(VGA_COLOR_LIGHT_GREY, VGA_COLOR_BLACK);

	for (size_t y = 0; y < VGA_HEIGHT; y++) {
		for (size_t x = 0; x < VGA_WIDTH; x++) {
			const size_t index = y * VGA_WIDTH + x;
			terminal_buffer[index] = vga_entry(' ', terminal_color);
		}
	}
}

void terminal_setcolor(uint8_t color) {
	terminal_color = color;
}


void terminal_putentryat(unsigned char c, uint8_t color, size_t x, size_t y) {
	const size_t index = y * VGA_WIDTH + x;
	terminal_buffer[index] = vga_entry(c, color);
}

void terminal_putchar(unsigned char c) {
  if (c != '\n') {
    terminal_putentryat(c, terminal_color, terminal_column, terminal_row);
  } else {
    terminal_row++;
    terminal_column = 0;
    return;
  }  
  if (++terminal_column == VGA_WIDTH) {
    terminal_column = 0;
    if (++terminal_row == VGA_HEIGHT)
      terminal_row = 0;
  }
}

void terminal_write(const char* data, size_t size) {
  for (size_t i = 0; i < size; i++) {   
      terminal_putchar(data[i]);
  }
}

void terminal_writestring(const char* data) {
	terminal_write(data, strlen(data));
}

#define LSHADE				   0xB0
#define MSHADE				   0xB1
#define DSHADE				   0xB2
#define VERTICAL_SINGLE			   0xB3
#define VERTICAL_SINGLE_LEFT_SINGLE	   0xB4
#define VERTICAL_SINGLE_LEFT_DOUBLE	   0xB5
#define VERTICAL_DOUBLE_LEFT_SINGLE	   0xB6
#define DOWN_DOUBLE_LEFT_SINGLE		   0xB7
#define DOWN_SINGLE_LEFT_DOUBLE		   0xB8
#define VERTICAL_DOUBLE_LEFT_DOUBLE	   0xB9
#define VERTICAL_DOUBLE			   0xBA
#define DOWN_DOUBLE_LEFT_DOUBLE		   0xBB
#define UP_DOUBLE_LEFT_DOUBLE		   0xBC
#define UP_DOUBLE_LEFT_SINGLE		   0xBD
#define UP_SINGLE_LEFT_DOUBLE		   0xBE
#define DOWN_SINGLE_LEFT_SINGLE		   0xBF
#define UP_SINGLE_RIGHT_SINGLE		   0xC0
#define UP_SINGLE_HORIZONTAL_SINGLE	   0xC1
#define DOWN_SINGLE_HORIZONTAL_SINGLE	   0xC2
#define VERTICAL_SINGLE_RIGTH_SINGLE	   0xC3
#define HORIZONTAL_SINGLE		   0xC4
#define VERTICAL_SINGLE_HORIZONTAL_SINGLE  0xC5
#define VERTICAL_SINGLE_RIGHT_DOUBLE	   0xC6
#define VERTICAL_DOUBLE_RIGHT_SINGLE	   0xC7
#define UP_DOUBLE_RIGHT_DOUBLE		   0xC8
#define DOWN_DOUBLE_RIGHT_DOUBLE	   0xC9
#define D_DOUBLE_HORIZONTAL_DOUBLE	   0xCA
#define DOUBLE_DOWN_DOUBLE_HORIZONTAL	   0xCB
#define VERTICAL_DOUBLE_RIGHT_DOUBLE	   0xCC
#define HORIZONTAL_DOUBLE		   0xCD
#define VERTICAL_DOUBLE_HORIZONTAL_DOUBLE  0xCE
#define UP_SINGLE_DOUBLE_HORIZONTAL_DOUBLE 0xCF
#define UP_DOUBLE_HORIZONTAL_SINGLE	   0xD0
#define DOWN_SINGLE_HORIZONTAL_DOUBLE	   0xD1
#define DOWN_DOUBLE_HORIZONTAL_SINGLE	   0xD2
#define UP_DOUBLE_RIGHT_SINGLE		   0xD3
#define UP_SINGLE_RIGHT_DOUBLE		   0xD4
#define DOWN_SINGLE_RIGHT_SINGLE	   0xD5
#define DOWN_DOUBLE_RIGHT_SINGLE	   0xD6
#define VERTICAL_DOUBLE_HORIZONTAL_SINGLE  0xD7
#define VERTICAL_SINGLE_HORIZONTAL_DOUBLE  0xD8
#define UP_SINGLE_LEFT_SINGLE		   0xD9
#define DONW_SINGLE_RIGHT_SINGLE	   0xDA
#define FULL_BLOCK			   0xDB
#define LOWER_BLOCK			   0xDC
#define LEFT_BLOCK			   0xDD
#define RIGHT_BLOCK			   0xDE
#define UP_BLOCK			   0xDF
#define BLACK_SQUARE			   0xFE

typedef struct {
  uint8_t up_right;
  uint8_t down_right;
  uint8_t up_left;
  uint8_t down_left;
  uint8_t vertical;
  uint8_t horizontal;
  uint8_t vertical_separator;
  uint8_t up_vertical_separator;
  uint8_t down_vertical_separator;
  uint8_t horizontal_separator;
  uint8_t down_horizontal_separator;
  uint8_t up_horizontal_separator;
} BoxSet;

typedef struct {
  int x;
  int y;
} Point2;



void draw_box(BoxSet set, Point2 start, Point2 end) {
  (void)set;
  for (int y = start.y; y <= end.y || y < VGA_HEIGHT; y++) {
    for (int x = start.x; x <= end.x || x < VGA_WIDTH; x++) {
      if (y == start.y && x == start.x) {terminal_putentryat(set.up_left,    terminal_color, x, y); }
      if (y == start.y && x == end.x  ) {terminal_putentryat(set.up_right,   terminal_color, x, y); }
      if (y == end.y   && x == start.x) {terminal_putentryat(set.down_left,  terminal_color, x, y); }
      if (y == end.y   && x == end.x  ) {terminal_putentryat(set.down_right, terminal_color, x, y); }
      if ((y == start.y || y == end.y) && (x > start.x && x < end.x)) {
	terminal_putentryat(set.horizontal, terminal_color, x, y); continue;
      }
      if ((x == start.x || x == end.x) && (y > start.y && y < end.y)) {
	terminal_putentryat(set.vertical, terminal_color, x, y); continue;
      }
    }
  }
}

enum cpuid_requests {
  CPUID_GETVENDORSTRING,
  CPUID_GETFEATURES,
  CPUID_GETTLB,
  CPUID_GETSERIAL,

  CPUID_INTELEXTENDED=0x80000000,
  CPUID_INTELFEATURES,
  CPUID_INTELBRANDSTRING,
  CPUID_INTELBRANDSTRINGMORE,
  CPUID_INTELBRANDSTRINGEND,
};


static inline int cpuid_string(int code, uint32_t where[4]) {
  asm volatile("cpuid":"=a"(*where),"=b"(*(where+1)),
	       "=c"(*(where+3)),"=d"(*(where+2)):"a"(code));
  return (int)where[0];
}

const char* hextable = "0123456789ABCDEF";

void terminal_write_byte_hex(unsigned char byte) {
  uint8_t hi = hextable[(byte >> 4)];
  uint8_t lo = hextable[(byte & 0x0F)];
  terminal_putchar(hi);
  terminal_putchar(lo);
}

void terminal_write_bytes_hex(int n, unsigned char bytes[n]) {
  terminal_putchar('0');
  terminal_putchar('x');
  for (int i = 0; i < n; i++) {    
    terminal_write_byte_hex(bytes[i]);
  }
}

void memswap(uint8_t *a, uint8_t *b, int size) {
  for (int i = 0; i < size; i++) {
    uint8_t c = a[i];
    a[i] = b[i];
    b[i] = c;
  }  
}


void kernel_main(void) {
	terminal_initialize();
	terminal_writestring("[INFO] Boot success!\n");
	uint32_t cpuid_load[4] = {0};
	char *cpuid_str = (char*)cpuid_load;
	cpuid_string(CPUID_GETVENDORSTRING, cpuid_load);
	terminal_writestring("[INFO] ");
	terminal_write(cpuid_str + 4,12);
	terminal_putchar('\n');	
	cpuid_string(CPUID_INTELBRANDSTRING, cpuid_load);
	terminal_writestring("[INFO] ");

	uint32_t c = cpuid_load[2];
	cpuid_load[2] = cpuid_load[3];
	cpuid_load[3] = c;
	
	//memswap((uint8_t*)cpuid_load[2],
	//	(uint8_t*)cpuid_load[3],
	//	sizeof(uint32_t));
	
	terminal_write(cpuid_str, 16);
	terminal_putchar('\n');	
	//terminal_write(cpuid_str + 4, 4);
	//terminal_write(cpuid_str + 12, 4);
	//terminal_write(cpuid_str + 8, 4);       	
}
