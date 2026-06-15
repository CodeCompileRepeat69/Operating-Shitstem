OBJECTS = bootstrap.o kernel.o
CC = i386-elf-gcc
CFLAGS = -m32 -nostdlib -nostdinc -fno-builtin -fno-stack-protector -nostartfiles -nodefaultlibs -ffreestanding -Wall -Wextra -Werror -c
LDFLAGS = -T linker.ld -melf_i386
AS = nasm
ASFLAGS = -f elf32

all: kernel.img
	mkdir -p iso/boot/grub
	cp grub.cfg iso/boot/grub/grub.cfg
	cp kernel.img iso/boot/kernel.img
	grub-mkrescue -o shitos.iso iso -d /usr/lib/grub/i386-pc

kernel.img: $(OBJECTS)
	ld $(LDFLAGS) $(OBJECTS) -o kernel.img

%.o: %.c
	$(CC) $(CFLAGS) $< -o $@

%.o: %.asm
	$(AS) $(ASFLAGS) $< -o $@

clean:
	rm -rf *.o kernel.img shitos.iso iso/

qemu:
	qemu-system-i386 -cdrom shitos.iso 


# nasm -f elf32 bootstrap.asm -o bootstrap.o
# ld -T linker.ld -melf_i386 bootstrap.o -o kernel.img
# mv kernel.img iso/boot/
# grub-mkrescue -o shitos.iso iso -d /usr/lib/grub/i386-pc
