.word stack_top     
.word _start // Address of the _start label

// The thumb_func is used to make sure the function is in thumb mode,
// which is required for the Cortex-M0+.
.thumb_func 
.global _start

_start:
    BL main
    B .

/*
volatile unsigned int *const USART1_PTR = (unsigned int *)0x40011004;

void my_printf(const char *s) {
    while(*s != '\0') { 
        *USART1_PTR= (unsigned int)(*s);
        s++; 
    }
}

int main(void) {
        my_printf("Hello world!\n");
}


*/
