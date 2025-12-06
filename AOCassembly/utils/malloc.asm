%define SYS_MMAP       9
%define PROT_READ      1
%define PROT_WRITE     2
%define MAP_PRIVATE    2
%define MAP_ANONYMOUS  0x20

section .text
    global malloc

; param:
;   rdi : i64 (size of allocated memory)
; ret:
;   rax : void* (pointer to allocated memory)
malloc:
    mov rax, SYS_MMAP
    mov rsi, rdi ; size
    xor rdi, rdi; null (let kernel choose address)

    mov rdx, PROT_READ | PROT_WRITE
    mov r10, MAP_PRIVATE | MAP_ANONYMOUS
    xor r8, r8 ; fd = -1 (0)
    xor r9, r9 ; offset = 0
    syscall
    ret
