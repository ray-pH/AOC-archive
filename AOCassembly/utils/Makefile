NASMFLAGS = -f elf64 -g -F dwarf

utils.o: print_int.o print_float.o
	ld -r -o utils.o print_int.o print_float.o

print_float.o:
	nasm $(NASMFLAGS) -o print_float.o print_float.asm

print_int.o:
	nasm $(NASMFLAGS) -o print_int.o print_int.asm

