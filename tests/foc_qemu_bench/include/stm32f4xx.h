/*
 * QEMU STM32F405 peripheral register remapping for FOC ISR benchmarking.
 *
 * On qemu-system-arm -M olimex-stm32-h405, TIM1/TIM8 and GPIOA..E are
 * unimplemented stub regions (reads return 0, writes are ignored).
 * Remapping their constant base addresses to upper SRAM (0x2001F000..0x2001F9FF)
 * gives real read/write backing while keeping identical Thumb-2 code generation
 * (constant literal base addresses + volatile register accesses).
 */
#include_next "stm32f4xx.h"

#ifndef QEMU_BENCH_PERIPH_REMAPPED
#define QEMU_BENCH_PERIPH_REMAPPED

#undef TIM1_BASE
#undef TIM8_BASE
#undef TIM2_BASE
#undef TIM3_BASE
#undef TIM4_BASE
#undef TIM5_BASE
#undef GPIOA_BASE
#undef GPIOB_BASE
#undef GPIOC_BASE
#undef GPIOD_BASE
#undef GPIOE_BASE

#define TIM1_BASE   0x2001F000U
#define TIM8_BASE   0x2001F100U
#define TIM2_BASE   0x2001F200U
#define TIM3_BASE   0x2001F300U
#define TIM4_BASE   0x2001FA00U
#define TIM5_BASE   0x2001F400U
#define GPIOA_BASE  0x2001F500U
#define GPIOB_BASE  0x2001F600U
#define GPIOC_BASE  0x2001F700U
#define GPIOD_BASE  0x2001F800U
#define GPIOE_BASE  0x2001F900U

#undef TIM1
#undef TIM8
#undef TIM2
#undef TIM3
#undef TIM4
#undef TIM5
#define TIM1 ((TIM_TypeDef *) TIM1_BASE)
#define TIM8 ((TIM_TypeDef *) TIM8_BASE)
#define TIM2 ((TIM_TypeDef *) TIM2_BASE)
#define TIM3 ((TIM_TypeDef *) TIM3_BASE)
#define TIM4 ((TIM_TypeDef *) TIM4_BASE)
#define TIM5 ((TIM_TypeDef *) TIM5_BASE)

#undef GPIOA
#undef GPIOB
#undef GPIOC
#undef GPIOD
#undef GPIOE
#define GPIOA ((GPIO_TypeDef *) GPIOA_BASE)
#define GPIOB ((GPIO_TypeDef *) GPIOB_BASE)
#define GPIOC ((GPIO_TypeDef *) GPIOC_BASE)
#define GPIOD ((GPIO_TypeDef *) GPIOD_BASE)
#define GPIOE ((GPIO_TypeDef *) GPIOE_BASE)

#endif /* QEMU_BENCH_PERIPH_REMAPPED */
