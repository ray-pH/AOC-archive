
%define SYS_WRITE 1
%define STDOUT    1
%define BUFFER_SIZE 32

section .text
    global print_int

; param:
;   rdi : i64 (integer to print)
; ret:
;   (void)
print_int:
    ;prologue
    push rbp
    mov rbp, rsp
    push rbx
    sub rsp, BUFFER_SIZE

    ;logic
    ; rax : number
    ; rdx : remainder
    mov rax, rdi
    mov rbx, 10  ; divisor
    mov rcx, rsp ; rcx points to the buffer
    add rcx, BUFFER_SIZE ; rcx points to the end of the buffer

.loop:
    xor rdx, rdx ; clear rdx
    div rbx ; rax = rax / rbx, rdx = rax % rbx
    dec rcx ; move buffer pointer backwards
    add dl, '0' ; convert to ASCII
    mov [rcx], dl ; store the character in the buffer

    test rax, rax ; check if rax == 0
    jnz .loop

    ; write
    mov rax, SYS_WRITE
    mov rdi, STDOUT
    mov rsi, rcx ; pointer to the start of the string
    mov rdx, rsp ; pointer to the end of the string
    add rdx, BUFFER_SIZE ; rdx points to the end of the buffer
    sub rdx, rcx ; rdx = length of the string
    syscall

    ;epilogue
    add rsp, BUFFER_SIZE
    pop rbx
    pop rbp
    ret
