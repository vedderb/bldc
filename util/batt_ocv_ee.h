/*
	Copyright 2026 VESC Contributors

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

#ifndef BATT_OCV_EE_H_
#define BATT_OCV_EE_H_

#include "batt_ocv_learn.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#define BATT_OCV_EE_BANK_WORDS		20U
#define BATT_OCV_EE_NUM_BANKS		2U
#define BATT_OCV_EE_TOTAL_SLOTS		(BATT_OCV_EE_BANK_WORDS * BATT_OCV_EE_NUM_BANKS)
#define BATT_OCV_EE_BANK_BYTES		(BATT_OCV_EE_BANK_WORDS * 4U)
#define BATT_OCV_EE_MAX_OPS			(BATT_OCV_EE_BANK_WORDS + 1U)

#define BATT_OCV_EE_MAGIC			0xB0C5U
#define BATT_OCV_EE_SCHEMA_VERSION	1U
#define BATT_OCV_EE_SEQ_MASK		0x000FFFFFU
#define BATT_OCV_EE_MAX_CELLS		4095

typedef enum {
	BATT_OCV_EE_LOAD_EMPTY = 0,
	BATT_OCV_EE_LOAD_OK,
	BATT_OCV_EE_LOAD_MISMATCH,
	BATT_OCV_EE_LOAD_IO_ERR,
} batt_ocv_ee_load_res_t;

typedef enum {
	BATT_OCV_EE_READ_OK = 0,
	BATT_OCV_EE_READ_EMPTY,
	BATT_OCV_EE_READ_PARTIAL,
	BATT_OCV_EE_READ_ERR,
} batt_ocv_ee_read_res_t;

typedef struct {
	uint16_t slot;
	uint32_t val;
} batt_ocv_ee_op_t;

typedef batt_ocv_ee_read_res_t (*batt_ocv_ee_read_fn)(void *ctx, int slot, uint32_t *out);
typedef bool (*batt_ocv_ee_commit_fn)(void *ctx, const batt_ocv_ee_op_t *ops, size_t count);

void batt_ocv_ee_encode_bank(const batt_ocv_learn_state_t *st, bool enabled,
		uint32_t seq, uint32_t out_words[BATT_OCV_EE_BANK_WORDS]);

bool batt_ocv_ee_decode_bank(const uint32_t words[BATT_OCV_EE_BANK_WORDS],
		batt_ocv_learn_state_t *out_st, bool *out_enabled, uint32_t *out_seq);

batt_ocv_ee_load_res_t batt_ocv_ee_ab_load(BATTERY_TYPE expected_type,
		int expected_cells, float expected_ah,
		batt_ocv_learn_state_t *out_st, bool *out_enabled,
		batt_ocv_ee_read_fn read_fn, void *ctx);

bool batt_ocv_ee_ab_save(const batt_ocv_learn_state_t *st, bool enabled,
		batt_ocv_ee_read_fn read_fn, batt_ocv_ee_commit_fn commit_fn, void *ctx);

bool batt_ocv_ee_ab_erase(batt_ocv_ee_read_fn read_fn,
		batt_ocv_ee_commit_fn commit_fn, void *ctx);

bool batt_ocv_ee_significant_delta(const batt_ocv_learn_state_t *saved_st, bool saved_enabled,
		const batt_ocv_learn_state_t *cur_st, bool cur_enabled);

#endif /* BATT_OCV_EE_H_ */
