/*
 * Linker script for QEMU olimex-stm32-h405 FOC ISR benchmark harness.
 * Matches real STM32F405 memory map (Flash @ 0x08000000, SRAM @ 0x20000000, CCM @ 0x10000000).
 * Top 4 KB of SRAM (0x2001F000..0x2001FFFF) is reserved for RAM-backed TIM/GPIO peripheral regs.
 */
MEMORY
{
    flash (rx)  : ORIGIN = 0x08000000, LENGTH = 1024K
    ram0  (rwx) : ORIGIN = 0x20000000, LENGTH = 124K
    ram4  (rw)  : ORIGIN = 0x10000000, LENGTH = 64K
}

ENTRY(Reset_Handler)

SECTIONS
{
    .isr_vector : ALIGN(16)
    {
        KEEP(*(.isr_vector))
    } > flash

    .text : ALIGN(16)
    {
        *(.text)
        *(.text.*)
        /* The bench runs this code from flash, so its cycle estimate is for flash */
        *(.icoderam)
        *(.icoderam.*)
        *(.rodata)
        *(.rodata.*)
        *(.glue_7t)
        *(.glue_7)
        *(.eh_frame)
        . = ALIGN(4);
    } > flash

    .ARM.exidx : ALIGN(4)
    {
        __exidx_start = .;
        *(.ARM.exidx* .gnu.linkonce.armexidx.*)
        __exidx_end = .;
    } > flash

    . = ALIGN(4);
    _sidata = LOADADDR(.data);

    .data : ALIGN(4)
    {
        _sdata = .;
        *(.data)
        *(.data.*)
        . = ALIGN(16);
        *(.ramtext)
        *(.ramtext.*)
        . = ALIGN(4);
        _edata = .;
    } > ram0 AT > flash

    .bss (NOLOAD) : ALIGN(4)
    {
        _sbss = .;
        *(.bss)
        *(.bss.*)
        *(.sram2_dma)
        *(.sram2_dma.*)
        *(.ram4_clear)
        *(.ram4_clear.*)
        *(COMMON)
        . = ALIGN(4);
        _ebss = .;
        end = .;
    } > ram0

    .noinit (NOLOAD) : ALIGN(4)
    {
        *(.noinit)
        *(.noinit.*)
    } > ram0

    .ram4 (NOLOAD) : ALIGN(4)
    {
        *(.ram4)
        *(.ram4.*)
    } > ram4

    _estack = ORIGIN(ram0) + LENGTH(ram0);
}
