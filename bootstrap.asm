BITS 32

global loader
extern kernel_main

MAGIC_NUMBER equ 0x1BADB002
FLAGS        equ 0x0
CHECKSUM     equ -(MAGIC_NUMBER + FLAGS)

section .multiboot
align 4
header_start:
      dd MAGIC_NUMBER
      dd FLAGS
      dd CHECKSUM

section .text
loader:
	mov esp, stack_top
	push ebx	
	call kernel_main
.hang:
	jmp .hang

section .bss
align 16
stack_bottom:
	resb 16384
stack_top:	




	
