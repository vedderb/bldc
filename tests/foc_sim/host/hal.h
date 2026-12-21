// The part of the ChibiOS HAL that the motor control code and its headers use.
#ifndef HAL_H_
#define HAL_H_

#include "ch.h"
#include "stm32f4xx.h"

#define STM32_SYSCLK			168000000

typedef GPIO_TypeDef stm32_gpio_t;
typedef GPIO_TypeDef *ioportid_t;
typedef uint32_t ioportmask_t;
typedef uint32_t iomode_t;
typedef struct { int unused; } SPIDriver;
typedef struct { int unused; } SPIConfig;
typedef struct { int unused; } SerialDriver;
typedef struct { int unused; } SerialConfig;
typedef struct { int unused; } I2CDriver;
typedef struct { int unused; } ICUDriver;
typedef struct { uint32_t SID; } CANRxFrame;
typedef void (*stm32_dmaisr_t)(void *p, uint32_t flags);

#define PAL_MODE_ALTERNATE(n)			(n)
#define PAL_MODE_OUTPUT_PUSHPULL		0
#define PAL_MODE_INPUT_PULLUP			0
#define PAL_STM32_OSPEED_HIGHEST		0

#define palReadPort(port)				((port)->IDR)
#define palReadPad(port, pad)			(((port)->IDR >> (pad)) & 1)
#define palSetPad(port, pad)			((void)((port)->ODR |= 1u << (pad)))
#define palClearPad(port, pad)			((void)((port)->ODR &= ~(1u << (pad))))
#define palSetPadMode(port, pad, mode)	((void)(port))

#define STM32_DMA_STREAM_ID(dma, stream)	((((dma) - 1) * 8) + (stream))
#define STM32_DMA_STREAM(id)				(id)
#define dmaStreamAllocate(s, p, f, arg)		((void)(s), (void)(f))
#define dmaStreamRelease(s)					((void)(s))
#define nvicEnableVector(n, p)				((void)(n))
#define nvicDisableVector(n)				((void)(n))

#endif /* HAL_H_ */
