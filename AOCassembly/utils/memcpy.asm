section .text
    global memcpy

; param:
;   rdi : void* (destination pointer)
;   rsi : void* (source pointer)
;   rdx : i64 (number of bytes to copy)
; ret:
;   rax : void* (pointer to the destination)
memcpy:
    push rdi

.loop:
    test rdx, rdx
    jz .done ; if rdx == 0

    mov al, [rsi] ; load byte from source
    mov [rdi], al ; store byte to destination
    inc rsi
    inc rdi
    dec rdx
    jmp .loop

.done:
    pop rax
    ret
