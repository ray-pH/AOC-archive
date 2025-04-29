
%define SYS_WRITE 1
%define SYS_EXIT  60

%define STDOUT    1

section .text
    global _start

_start:
    mov rax, SYS_WRITE
    mov rdi, STDOUT
    mov rsi, msg
    mov rdx, msg_len
    syscall

    mov rax, SYS_EXIT
    xor rdi, rdi
    syscall

section .rodata
    msg db "Hello, World!", 10
    msg_len equ $ - msg

