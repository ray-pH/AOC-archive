
%define SYS_WRITE 1
%define STDOUT    1

extern print_int

section .data
    base dd 1000.0 ; 4 digits

section .text
    global print_float

; param:
;   xmm0 : f128 (float to print)
; ret:
;   (void)
print_float:
    ;prologue
    push rbp
    push rbx

    ;print whole part
    cvttss2si rdi, xmm0 ; convert float to integer
    cvtsi2ss xmm1, rdi ; convert integer to float
    call print_int

    ;print decimal point
    mov rax, SYS_WRITE
    mov rdi, STDOUT
    mov rsi, decimal_point
    mov rdx, 1
    syscall

    ;print fractional part
    subss xmm0, xmm1 ; xmm0 = float - integer
    mulss xmm0, [base] ; xmm0 = float * 100000
    cvttss2si rdi, xmm0 
    call print_int

    ;epilogue
    pop rbx
    pop rbp
    ret

section .rodata
    decimal_point db '.'
