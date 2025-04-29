
%define SYS_WRITE 1
%define SYS_EXIT  60
%define STDOUT    1

extern print_int, print_float

section .data
    my_float: dd 123.456

section .text
    global _start

_start:
    call test_print_int
    call test_print_float
    mov rax, SYS_EXIT
    xor rdi, rdi
    syscall

test_print_int:
    mov rdi, 12345
    call print_int
    call print_nl
    ret

test_print_float:
    movss xmm0, [my_float]
    call print_float
    call print_nl
    ret
    
print_nl:
    mov rax, SYS_WRITE
    mov rdi, STDOUT
    mov rsi, msg_nl
    mov rdx, 1
    syscall
    ret


section .rodata
    msg_nl db 10

