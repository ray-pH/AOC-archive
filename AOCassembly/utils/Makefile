NASMFLAGS = -f elf64 -g -F dwarf

utils.o: print_int.o print_float.o malloc.o memcpy.o dynamic_array.o
	ld -r -o utils.o print_int.o print_float.o malloc.o memcpy.o dynamic_array.o

dynamic_array.o: dynamic_array.asm
	nasm $(NASMFLAGS) -o dynamic_array.o dynamic_array.asm

print_float.o: print_float.asm
	nasm $(NASMFLAGS) -o print_float.o print_float.asm

print_int.o: print_int.asm
	nasm $(NASMFLAGS) -o print_int.o print_int.asm

malloc.o: malloc.asm
	nasm $(NASMFLAGS) -o malloc.o malloc.asm

memcpy.o: memcpy.asm
	nasm $(NASMFLAGS) -o memcpy.o memcpy.asm
