
; dynamic array structure field offsets
%define DA_ITEMS        0     ; offset 0: void* items
%define DA_SIZEOF_ITEM  8     ; offset 8: int sizeof_item
%define DA_COUNT       12     ; offset 12: int count
%define DA_CAPACITY    16     ; offset 16: int capacity

extern malloc, memcpy

section .text
    global da_new, da_append

; param:
;   rdi : i64 (size of item)
; ret:
;   rax : void* (pointer to the new dynamic array)
da_new:
    ret

; param:
;   rdi : void* (pointer to the dynamic array)
;   rsi : void* (pointer to the item to append)
; ret:
;   (void)
da_append:
    ; check if the array is full
    mov r10, rdi; (r10: pointer)
    mov rax, [r10 + DA_COUNT]
    mov rcx, [r10 + DA_CAPACITY]
    cmp rax, rcx
    jl .enough_capacity ; if count < capacity, capacity is enough

    ; double the capacity
    shl rcx, 1 ; rcx = capacity * 2
    mov [r10 + DA_CAPACITY], rcx ; update capacity

    mov rdi, rcx ; (temp) rdi = new size
    call malloc ; rax: pointer to new items

    mov rdi, rax ; rdi: pointer to new items
    mov rsi, [r10 + DA_ITEMS] ; rsi: pointer to old items
    mov rax, [r10 + DA_CAPACITY] ; rax: new capacity
    mul qword [r10 + DA_SIZEOF_ITEM] ; rax = new capacity * sizeof_item
    mov rdx, rax ; rdx: size of memory to copy
    call memcpy

    mov [r10 + DA_ITEMS], rax ; update items pointer


.enough_capacity:
    ; append the item
    mov rax, [r10 + DA_COUNT] ; rax: count
    inc rax ; increment count
    mov [r10 + DA_COUNT], rax ; update count

    mov rax, [r10 + DA_COUNT] ; rax: count
    mul qword [r10 + DA_SIZEOF_ITEM] ; rax = count * sizeof_item (offset)

    add rax, [r10 + DA_ITEMS]; pointer to the address for the new item
    mov [rax], rsi ; copy the item to the new address
    xor rax, rax ; clear rax

    ret
