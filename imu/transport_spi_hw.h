/*
	Copyright 2026 Lukas Hrazky

	This file is part of the VESC firmware.

	The VESC firmware is free software: you can redistribute it and/or modify
	it under the terms of the GNU General Public License as published by
	the Free Software Foundation, either version 3 of the License, or
	(at your option) any later version.

	The VESC firmware is distributed in the hope that it will be useful,
	but WITHOUT ANY WARRANTY; without even the implied warranty of
	MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
	GNU General Public License for more details.

	You should have received a copy of the GNU General Public License
	along with this program.  If not, see <http://www.gnu.org/licenses/>.
	*/

#ifndef IMU_TRANSPORT_SPI_HW_H_
#define IMU_TRANSPORT_SPI_HW_H_

#include "transport.h"

// Initialise t as a hardware SPI transport (SPI mode 3): configure the pins for alternate
// function af, start spid at the fastest prescaler not exceeding bus_hz (0 = default), and run
// over spid.
void transport_spi_hw_init(transport_t *t, SPIDriver *spid, uint32_t af,
		stm32_gpio_t *nss_gpio, uint8_t nss_pin, stm32_gpio_t *sck_gpio, uint8_t sck_pin,
		stm32_gpio_t *mosi_gpio, uint8_t mosi_pin, stm32_gpio_t *miso_gpio, uint8_t miso_pin,
		uint32_t bus_hz);

#ifdef IMU_ASYNC_DMA
// Interrupt-started DMA reads of one fixed register burst. While armed, the async reads own the
// bus and the regular register access fails. Only one transport can be armed at a time.
bool transport_spi_hw_async_supported(transport_t *t);

// arm() and disarm() are called from the sampling thread. disarm() aborts a transfer that is
// still in flight, leaving the bus usable for regular register access.
bool transport_spi_hw_async_arm(transport_t *t, uint8_t reg, size_t len, void (*done_i)(void));
void transport_spi_hw_async_disarm(transport_t *t);

// Start a read, called with the system locked (thread or ISR). Returns false if not armed or if
// the previous read is still in flight or not taken yet. done_i is called from the DMA ISR with
// the system locked when the read finishes.
bool transport_spi_hw_async_start_i(transport_t *t);

// Take the finished read, allowing the next one to start. Returns false if there is none or if
// it failed.
bool transport_spi_hw_async_take(transport_t *t, uint8_t *rx);
#endif

#endif /* IMU_TRANSPORT_SPI_HW_H_ */
