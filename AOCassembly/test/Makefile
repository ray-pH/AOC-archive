all: test hello_world

NASMFLAGS = -f elf64 -g -F dwarf

test: test.o
	ld -o test test.o ../utils/utils.o

test.o: test.asm
	nasm $(NASMFLAGS) -o test.o test.asm

hello_world: hello_world.o
	ld -o hello_world hello_world.o

hello_world.o: hello_world.asm
	nasm $(NASMFLAGS) -o hello_world.o hello_world.asm 

clean:
	rm -f *.o test hello_world
