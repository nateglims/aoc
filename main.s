.word stack_top     // Address of the stack_top
.word _start // Address of the _start label
.thumb_func 

.global _start

_start:
    BL main
    B .


