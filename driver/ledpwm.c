/*
	Copyright 2016 - 2020 Benjamin Vedder	benjamin@vedder.se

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

#include "ledpwm.h"
#include "ch.h"
#include "hal.h"
#include <string.h>
#include <math.h>

// Private variables
FOC_CCMRAM static volatile uint8_t led_values[LEDPWM_LED_NUM];
static volatile bool led_values_override[LEDPWM_LED_NUM] = {false};

// Precomputed gamma table: round((i / 200)^(1 / 0.45) * 200) for i = 0..200.
_Static_assert(LEDPWM_CNT_TOP == 200, "gamma_table matches LEDPWM_CNT_TOP");
static const uint8_t gamma_table[LEDPWM_CNT_TOP + 1] = {
	  0,   0,   0,   0,   0,   0,   0,   0,   0,   0,   0,   0,   0,   0,   1,   1,
	  1,   1,   1,   1,   1,   1,   1,   2,   2,   2,   2,   2,   3,   3,   3,   3,
	  3,   4,   4,   4,   4,   5,   5,   5,   6,   6,   6,   7,   7,   7,   8,   8,
	  8,   9,   9,  10,  10,  10,  11,  11,  12,  12,  13,  13,  14,  14,  15,  15,
	 16,  16,  17,  18,  18,  19,  19,  20,  21,  21,  22,  23,  23,  24,  25,  25,
	 26,  27,  28,  28,  29,  30,  31,  31,  32,  33,  34,  35,  36,  36,  37,  38,
	 39,  40,  41,  42,  43,  44,  45,  46,  47,  48,  49,  50,  51,  52,  53,  54,
	 55,  56,  57,  58,  60,  61,  62,  63,  64,  65,  67,  68,  69,  70,  72,  73,
	 74,  75,  77,  78,  79,  81,  82,  84,  85,  86,  88,  89,  91,  92,  93,  95,
	 96,  98,  99, 101, 102, 104, 106, 107, 109, 110, 112, 114, 115, 117, 118, 120,
	122, 124, 125, 127, 129, 130, 132, 134, 136, 138, 139, 141, 143, 145, 147, 149,
	151, 152, 154, 156, 158, 160, 162, 164, 166, 168, 170, 172, 174, 176, 178, 181,
	183, 185, 187, 189, 191, 193, 196, 198, 200,
};

void ledpwm_init(void) {
	memset((uint8_t*)led_values, 0, sizeof(led_values));
}

/*
 * Set the intensity for one led. The intensity value is mapped to a PWM value
 * according to human luminance perception.
 *
 * Intensity range is 0.0 to 1.0
 */
void ledpwm_set_intensity(unsigned int led, float intensity) {
	if (led >= LEDPWM_LED_NUM) {
		return;
	}

	if (led_values_override[led]) {
		return;
	}

	if (intensity < 0.0) {
		intensity = 0.0;
	}

	if (intensity > 1.0) {
		intensity = 1.0;
	}

	led_values[led] = gamma_table[(int)(intensity * LEDPWM_CNT_TOP)];
}

/*
 * Override LED intensity. Values less than -0.1 will disable the override and
 * enable the default behavior again. Returns false if an invalid LED was selected,
 * otherwise returns true.
 */
bool ledpwm_set_intensity_override(unsigned int led, float intensity) {
	if (led >= LEDPWM_LED_NUM) {
		return false;
	}

	led_values_override[led] = intensity > -0.1;

	if (!led_values_override[led]) {
		return true;
	}

	if (intensity < 0.0) {
		intensity = 0.0;
	}

	if (intensity > 1.0) {
		intensity = 1.0;
	}

	led_values[led] = gamma_table[(int)(intensity * LEDPWM_CNT_TOP)];

	return true;
}

void ledpwm_led_on(int led) {
	if (led >= LEDPWM_LED_NUM) {
		return;
	}

	led_values[led] = LEDPWM_CNT_TOP;
}

void ledpwm_led_off(int led) {
	if (led >= LEDPWM_LED_NUM) {
		return;
	}

	led_values[led] = 0;
}

/*
 * Call this function as fast as possible, with a deterministic rate.
 */
FOC_ICODERAM void ledpwm_update_pwm(void) {
	FOC_CCMRAM static uint32_t cnt_state;
	uint32_t cnt = cnt_state + 1;
	if (cnt >= LEDPWM_CNT_TOP) {
		cnt = 0;
	}
	cnt_state = cnt;

	// With the switch LEDs, odd counts update those and even counts the status LEDs. That halves
	// the work and the resolution, but not the PWM frequency.
#ifdef LED_PWM1_ON
	if (cnt & 1u) {
#if defined(SWITCH_LED_1_GPIO) && defined(SWITCH_LED_2_GPIO) && defined(SWITCH_LED_3_GPIO) && !defined(LED_PWM4_ON)
		// One write for all three, which are on when low on all boards that have them
		if (SWITCH_LED_1_GPIO == SWITCH_LED_2_GPIO && SWITCH_LED_1_GPIO == SWITCH_LED_3_GPIO) {
			uint32_t off = 0;
			if (cnt >= led_values[LED_HW1]) off |= (1u << SWITCH_LED_1_PIN);
			if (cnt >= led_values[LED_HW2]) off |= (1u << SWITCH_LED_2_PIN);
			if (cnt >= led_values[LED_HW3]) off |= (1u << SWITCH_LED_3_PIN);
			const uint32_t all = (1u << SWITCH_LED_1_PIN) | (1u << SWITCH_LED_2_PIN) | (1u << SWITCH_LED_3_PIN);
			SWITCH_LED_1_GPIO->BSRR.W = off | ((off ^ all) << 16);
			return;
		}
#endif
		if (cnt >= led_values[LED_HW1]) {
			LED_PWM1_OFF();
		} else {
			LED_PWM1_ON();
		}

#ifdef LED_PWM2_ON
		if (cnt >= led_values[LED_HW2]) {
			LED_PWM2_OFF();
		} else {
			LED_PWM2_ON();
		}
#endif

#ifdef LED_PWM3_ON
		if (cnt >= led_values[LED_HW3]) {
			LED_PWM3_OFF();
		} else {
			LED_PWM3_ON();
		}
#endif

#ifdef LED_PWM4_ON
		if (cnt >= led_values[LED_HW4]) {
			LED_PWM4_OFF();
		} else {
			LED_PWM4_ON();
		}
#endif
		return;
	}
#endif

#if defined(LED_GREEN_GPIO) && defined(LED_RED_GPIO) && !defined(HW_LED_INVERTED)
	// One write for both, which are on when high
	if (LED_GREEN_GPIO == LED_RED_GPIO) {
		uint32_t bsrr = (cnt >= led_values[LED_GREEN]) ?
				(1u << (LED_GREEN_PIN + 16)) : (1u << LED_GREEN_PIN);
		bsrr |= (cnt >= led_values[LED_RED]) ?
				(1u << (LED_RED_PIN + 16)) : (1u << LED_RED_PIN);
		LED_GREEN_GPIO->BSRR.W = bsrr;
		return;
	}
#endif

	if (cnt >= led_values[LED_GREEN]) {
		LED_GREEN_OFF();
	} else {
		LED_GREEN_ON();
	}

	if (cnt >= led_values[LED_RED]) {
		LED_RED_OFF();
	} else {
		LED_RED_ON();
	}
}
