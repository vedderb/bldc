/*
 * Minimal Cortex-M4F startup + ARM semihosting I/O for QEMU olimex-stm32-h405.
 */
#include <stdint.h>
#include <stddef.h>
#include <string.h>

extern uint32_t _estack;
extern uint32_t _sidata, _sdata, _edata;
extern uint32_t _sbss, _ebss;

extern int main(void);

static inline int semihost_call(int op, const void *arg) {
    register int r0 __asm__("r0") = op;
    register const void *r1 __asm__("r1") = arg;
    __asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1) : "memory");
    return r0;
}

void semihost_write0(const char *s) {
    semihost_call(0x04 /* SYS_WRITE0 */, s);
}

void semihost_exit(int code) {
    /* On ARM 32-bit semihosting, SYS_EXIT_EXTENDED (0x20) takes {reason, subcode};
     * SYS_EXIT (0x18) takes reason directly (0x20026 = ADP_Stopped_ApplicationExit). */
    uint32_t block[2] = { 0x20026U, (uint32_t)code };
    semihost_call(0x20 /* SYS_EXIT_EXTENDED */, block);
    /* Fallback for older semihosting hosts */
    semihost_call(0x18 /* SYS_EXIT */, (const void *)(code == 0 ? 0x20026U : 0x20023U));
    for (;;) {
        __asm__ volatile("wfi");
    }
}

/* Redirect newlib _write to semihosting stdout */
int _write(int fd, const char *ptr, int len) {
    (void)fd;
    char buf[129];
    int rem = len;
    while (rem > 0) {
        int chunk = rem > 128 ? 128 : rem;
        memcpy(buf, ptr, (size_t)chunk);
        buf[chunk] = '\0';
        semihost_write0(buf);
        ptr += chunk;
        rem -= chunk;
    }
    return len;
}

void Default_Handler(void) {
    semihost_write0("\n[FATAL] Unexpected Cortex-M4 exception/fault!\n");
    semihost_exit(1);
}

void Reset_Handler(void) {
    /* Enable FPU: CP10 & CP11 Full Access in SCB->CPACR (0xE000ED88) */
    volatile uint32_t *cpacr = (volatile uint32_t *)0xE000ED88U;
    *cpacr |= (0xFU << 20);
    __asm__ volatile("dsb\nisb\n");

    /* Copy .data and .ramtext from Flash to SRAM */
    uint32_t *src = &_sidata;
    uint32_t *dst = &_sdata;
    while (dst < &_edata) {
        *dst++ = *src++;
    }

    /* Zero .bss */
    dst = &_sbss;
    while (dst < &_ebss) {
        *dst++ = 0;
    }

    /* Zero RAM-backed peripheral area 0x2001F000..0x2001FFFF */
    volatile uint32_t *p = (volatile uint32_t *)0x2001F000U;
    for (int i = 0; i < 1024; i++) {
        p[i] = 0;
    }

    int rc = main();
    semihost_exit(rc);
}

__attribute__((section(".isr_vector"), used))
const void * const isr_vector[16] = {
    &_estack,
    Reset_Handler,
    Default_Handler, /* NMI */
    Default_Handler, /* HardFault */
    Default_Handler, /* MemManage */
    Default_Handler, /* BusFault */
    Default_Handler, /* UsageFault */
    0, 0, 0, 0,
    Default_Handler, /* SVCall */
    Default_Handler, /* DebugMon */
    0,
    Default_Handler, /* PendSV */
    Default_Handler, /* SysTick */
};
