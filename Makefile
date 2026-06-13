main: main.o
	arm-none-eabi-ld -T linker.ld main.o -o main.elf

main.o:
	arm-none-eabi-as -mcpu=cortex-m4 -g main.s -o main.o


