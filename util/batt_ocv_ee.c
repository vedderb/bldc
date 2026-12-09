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

#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC optimize ("Os")
#endif

#include "batt_ocv_ee.h"
#include "batt_soc.h"
#include "crc.h"
#include <math.h>
#include <string.h>

#define BATT_OCV_EE_CRC_OFF			19U
#define BATT_OCV_EE_CRC_SALT		0x4F435631U

#define BATT_OCV_EE_FLAG_ENABLED	(1U << 0)
#define BATT_OCV_EE_FLAG_MISMATCH	(1U << 1)
#define BATT_OCV_EE_FLAG_UPDATES	(1U << 2)
#define BATT_OCV_EE_FLAG_SIGN_NEG	(1U << 3)

typedef char batt_ocv_ee_word_count_chk[(BATT_OCV_EE_BANK_BYTES == 80U) ? 1 : -1];
typedef char batt_ocv_ee_total_chk[(BATT_OCV_EE_TOTAL_SLOTS == 40U) ? 1 : -1];
typedef char batt_ocv_ee_bins_chk[(BATT_OCV_LEARN_BINS == 20) ? 1 : -1];

static float clamp_range(float x, float hi) {
	if (!isfinite(x) || x <= 0.0f) {
		return 0.0f;
	}
	return (x >= hi) ? hi : x;
}

static void learn_window_mv(BATTERY_TYPE type, uint16_t *v_min_mv, uint16_t *v_max_mv) {
	(void)type;
	*v_min_mv = 3200U;
	*v_max_mv = 4200U;
}

static uint32_t bank_crc32(const uint32_t words[BATT_OCV_EE_BANK_WORDS]) {
	uint32_t crc = BATT_OCV_EE_CRC_SALT;
	for (uint32_t i = 0U; i < BATT_OCV_EE_BANK_WORDS - 1U; i++) {
		const uint32_t w = words[i];
		const uint8_t b[4] = {
			(uint8_t)(w & 0xFFU),
			(uint8_t)((w >> 8) & 0xFFU),
			(uint8_t)((w >> 16) & 0xFFU),
			(uint8_t)((w >> 24) & 0xFFU)
		};
		crc = crc32_with_init(b, 4U, crc);
	}
	// Guarantee neither 16-bit halfword is 0x0000 so single-halfword invalidation
	// immediately breaks CRC and a partial CRC commit cannot verify prematurely.
	if ((crc & 0x0000FFFFU) == 0U) {
		crc |= 0x00000001U;
	}
	if ((crc & 0xFFFF0000U) == 0U) {
		crc |= 0x00010000U;
	}
	return crc;
}

static int32_t seq_diff_20(uint32_t a, uint32_t b) {
	uint32_t d = (a - b) & BATT_OCV_EE_SEQ_MASK;
	if (d & 0x00080000U) {
		d |= 0xFFF00000U;
	}
	return (int32_t)d;
}

void batt_ocv_ee_encode_bank(const batt_ocv_learn_state_t *st, bool enabled,
		uint32_t seq, uint32_t out_words[BATT_OCV_EE_BANK_WORDS]) {
	if (!out_words) {
		return;
	}
	memset(out_words, 0, sizeof(uint32_t) * BATT_OCV_EE_BANK_WORDS);
	if (!st || !st->initialized || !batt_ocv_learn_chemistry_supported(st->type) ||
			st->cells <= 0 || st->cells > BATT_OCV_EE_MAX_CELLS ||
			!isfinite(st->ah_config) || st->ah_config <= 0.0f ||
			!isfinite(st->q_usable) || st->q_usable <= 0.0f) {
		return;
	}

	uint32_t flags = 0U;
	if (enabled) {
		flags |= BATT_OCV_EE_FLAG_ENABLED;
	}
	if (st->pack_mismatch) {
		flags |= BATT_OCV_EE_FLAG_MISMATCH;
		if (st->mismatch_sign < 0) {
			flags |= BATT_OCV_EE_FLAG_SIGN_NEG;
		}
	}
	if (st->update_count > 0U) {
		flags |= BATT_OCV_EE_FLAG_UPDATES;
	}

	uint32_t seq_masked = seq & BATT_OCV_EE_SEQ_MASK;
	if (seq_masked == 0U) {
		seq_masked = 1U;
	}

	uint16_t v_min_mv = 0U;
	uint16_t v_max_mv = 0U;
	learn_window_mv(st->type, &v_min_mv, &v_max_mv);

	out_words[0] = (uint32_t)BATT_OCV_EE_MAGIC |
			((uint32_t)BATT_OCV_EE_SCHEMA_VERSION << 16) |
			((flags & 0x0FU) << 20) |
			(((uint32_t)st->type & 0x0FU) << 24);
	out_words[1] = ((uint32_t)st->cells & 0x0FFFU) | (seq_masked << 12);
	out_words[2] = (uint32_t)v_min_mv | ((uint32_t)v_max_mv << 16);

	float ah_f = st->ah_config;
	memcpy(&out_words[3], &ah_f, sizeof(float));

	const float inv_q_scale = 65535.0f / (2.0f * st->q_usable);
	const float inv_p_span = 255.0f / BATT_OCV_LEARN_P0;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const uint16_t qv = (uint16_t)(clamp_range(st->q[i] * inv_q_scale, 65535.0f) + 0.5f);
		const uint8_t cv = (uint8_t)(clamp_range((BATT_OCV_LEARN_P0 - st->p[i]) * inv_p_span, 255.0f) + 0.5f);
		out_words[4 + (i >> 1)] |= (uint32_t)qv << ((i & 1) * 16);
		out_words[14 + (i >> 2)] |= (uint32_t)cv << ((i & 3) * 8);
	}

	out_words[BATT_OCV_EE_CRC_OFF] = bank_crc32(out_words);
}

bool batt_ocv_ee_decode_bank(const uint32_t words[BATT_OCV_EE_BANK_WORDS],
		batt_ocv_learn_state_t *out_st, bool *out_enabled, uint32_t *out_seq) {
	if (!words) {
		return false;
	}
	const uint32_t crc = words[BATT_OCV_EE_CRC_OFF];
	if (crc == 0U || crc != bank_crc32(words)) {
		return false;
	}

	const uint32_t w0 = words[0];
	const uint32_t w1 = words[1];
	const uint32_t w2 = words[2];
	const uint16_t magic = (uint16_t)(w0 & 0xFFFFU);
	const uint8_t version = (uint8_t)((w0 >> 16) & 0x0FU);
	const uint8_t flags = (uint8_t)((w0 >> 20) & 0x0FU);
	const BATTERY_TYPE type = (BATTERY_TYPE)((w0 >> 24) & 0x0FU);
	const uint8_t reserved = (uint8_t)((w0 >> 28) & 0x0FU);
	const int cells = (int)(w1 & 0x0FFFU);
	const uint32_t seq = (w1 >> 12) & BATT_OCV_EE_SEQ_MASK;
	const uint16_t v_min_mv = (uint16_t)(w2 & 0xFFFFU);
	const uint16_t v_max_mv = (uint16_t)((w2 >> 16) & 0xFFFFU);

	float ah_cfg = 0.0f;
	memcpy(&ah_cfg, &words[3], sizeof(float));

	if (magic != BATT_OCV_EE_MAGIC || version != BATT_OCV_EE_SCHEMA_VERSION ||
			reserved != 0U || seq == 0U ||
			!batt_ocv_learn_chemistry_supported(type) ||
			cells <= 0 || cells > BATT_OCV_EE_MAX_CELLS ||
			!isfinite(ah_cfg) || ah_cfg <= 0.0f) {
		return false;
	}

	uint16_t exp_vmin = 0U;
	uint16_t exp_vmax = 0U;
	learn_window_mv(type, &exp_vmin, &exp_vmax);
	if (v_min_mv != exp_vmin || v_max_mv != exp_vmax) {
		return false;
	}

	const float q_usable = batt_soc_usable_ah(type, ah_cfg);
	if (!isfinite(q_usable) || q_usable <= 0.0f) {
		return false;
	}

	if (out_st) {
		batt_ocv_learn_init(out_st, type, cells, ah_cfg);
		const float q_step = (2.0f * out_st->q_usable) * (1.0f / 65535.0f);
		const float p_step = BATT_OCV_LEARN_P0 * (1.0f / 255.0f);
		for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
			const uint32_t qw = words[4 + (i >> 1)];
			const uint16_t q_raw = (uint16_t)(qw >> ((i & 1) * 16));
			const uint8_t c_raw = (uint8_t)(words[14 + (i >> 2)] >> ((i & 3) * 8));
			out_st->q[i] = (float)q_raw * q_step;
			float p_val = (float)(255U - c_raw) * p_step;
			if (p_val < BATT_OCV_LEARN_PMIN) {
				p_val = BATT_OCV_LEARN_PMIN;
			}
			out_st->p[i] = p_val;
		}
		out_st->pack_mismatch = (flags & BATT_OCV_EE_FLAG_MISMATCH) != 0U;
		if (out_st->pack_mismatch) {
			out_st->mismatch_sign = (flags & BATT_OCV_EE_FLAG_SIGN_NEG) ? -1 : 1;
			out_st->consecutive_mismatch = BATT_OCV_LEARN_MISMATCH_STREAK;
		} else {
			out_st->mismatch_sign = 0;
			out_st->consecutive_mismatch = 0U;
		}
		out_st->update_count = (flags & BATT_OCV_EE_FLAG_UPDATES) ? 1U : 0U;
	}
	if (out_enabled) {
		*out_enabled = (flags & BATT_OCV_EE_FLAG_ENABLED) != 0U;
	}
	if (out_seq) {
		*out_seq = seq;
	}
	return true;
}

static batt_ocv_ee_read_res_t read_bank_words(int bank,
		uint32_t words[BATT_OCV_EE_BANK_WORDS], bool *tag_nonzero_out,
		batt_ocv_ee_read_fn read_fn, void *ctx) {
	const int base = bank * (int)BATT_OCV_EE_BANK_WORDS;
	bool any_empty = false;
	for (int i = 0; i < (int)BATT_OCV_EE_BANK_WORDS; i++) {
		uint32_t val = 0U;
		const batt_ocv_ee_read_res_t r = read_fn(ctx, base + i, &val);
		if (r == BATT_OCV_EE_READ_ERR) {
			return BATT_OCV_EE_READ_ERR;
		}
		if (r != BATT_OCV_EE_READ_OK) {
			any_empty = true;
			words[i] = (r == BATT_OCV_EE_READ_PARTIAL) ? val : 0U;
		} else {
			words[i] = val;
		}
	}
	if (tag_nonzero_out) {
		*tag_nonzero_out = (words[BATT_OCV_EE_CRC_OFF] != 0U);
	}
	return any_empty ? BATT_OCV_EE_READ_EMPTY : BATT_OCV_EE_READ_OK;
}

#if defined(__GNUC__) && !defined(__clang__)
#define BATT_OCV_EE_NOINLINE __attribute__((noinline))
#else
#define BATT_OCV_EE_NOINLINE
#endif

static BATT_OCV_EE_NOINLINE bool find_latest_bank(int *best_bank, uint32_t *best_seq,
		uint32_t best_words_out[BATT_OCV_EE_BANK_WORDS],
		batt_ocv_learn_state_t *best_st, bool *best_enabled,
		bool *io_err_out, bool *tag_nonzero_out,
		batt_ocv_ee_read_fn read_fn, void *ctx) {
	bool found = false;
	bool io_err = false;
	int bank_best = 0;
	uint32_t seq_best = 0U;
	uint32_t words[BATT_OCV_EE_BANK_WORDS];
	uint32_t saved_words[BATT_OCV_EE_BANK_WORDS];

	for (int bank = 0; bank < (int)BATT_OCV_EE_NUM_BANKS; bank++) {
		uint32_t seq = 0U;
		bool bank_tag_nz = false;
		const batt_ocv_ee_read_res_t r = read_bank_words(bank, words, &bank_tag_nz, read_fn, ctx);
		if (tag_nonzero_out) {
			tag_nonzero_out[bank] = bank_tag_nz;
		}
		if (r == BATT_OCV_EE_READ_ERR) {
			io_err = true;
		} else if (r == BATT_OCV_EE_READ_OK &&
				batt_ocv_ee_decode_bank(words, NULL, NULL, &seq)) {
			if (!found || seq_diff_20(seq, seq_best) > 0) {
				found = true;
				bank_best = bank;
				seq_best = seq;
				memcpy(saved_words, words, sizeof(saved_words));
			}
		}
	}

	if (found) {
		if (best_words_out) {
			memcpy(best_words_out, saved_words, sizeof(saved_words));
		}
		if ((best_st || best_enabled) &&
				!batt_ocv_ee_decode_bank(saved_words, best_st, best_enabled, NULL)) {
			found = false;
		}
	}
	if (best_bank) {
		*best_bank = bank_best;
	}
	if (best_seq) {
		*best_seq = seq_best;
	}
	if (io_err_out) {
		*io_err_out = io_err;
	}
	return found;
}

batt_ocv_ee_load_res_t batt_ocv_ee_ab_load(BATTERY_TYPE expected_type,
		int expected_cells, float expected_ah,
		batt_ocv_learn_state_t *out_st, bool *out_enabled,
		batt_ocv_ee_read_fn read_fn, void *ctx) {
	if (out_st) {
		memset(out_st, 0, sizeof(*out_st));
	}
	if (out_enabled) {
		*out_enabled = false;
	}
	if (!read_fn) {
		return BATT_OCV_EE_LOAD_EMPTY;
	}

	batt_ocv_learn_state_t loaded;
	bool en = false;
	bool io_err = false;
	const bool found = find_latest_bank(NULL, NULL, NULL, &loaded, &en, &io_err, NULL, read_fn, ctx);
	if (io_err) {
		return BATT_OCV_EE_LOAD_IO_ERR;
	}
	if (!found) {
		return BATT_OCV_EE_LOAD_EMPTY;
	}

	if (loaded.type != expected_type || loaded.cells != expected_cells ||
			!isfinite(expected_ah) || expected_ah <= 0.0f ||
			fabsf(loaded.ah_config - expected_ah) > 1e-6f) {
		return BATT_OCV_EE_LOAD_MISMATCH;
	}

	if (out_st) {
		*out_st = loaded;
	}
	if (out_enabled) {
		*out_enabled = en;
	}
	return BATT_OCV_EE_LOAD_OK;
}

static BATT_OCV_EE_NOINLINE bool write_target_bank(int target_bank,
		const uint32_t desired[BATT_OCV_EE_BANK_WORDS],
		batt_ocv_ee_read_fn read_fn, batt_ocv_ee_commit_fn commit_fn, void *ctx) {
	const int base = target_bank * (int)BATT_OCV_EE_BANK_WORDS;
	batt_ocv_ee_op_t ops[BATT_OCV_EE_MAX_OPS];
	size_t n_ops = 0U;

	// Invalidate the target bank tag word first if non-zero so any interrupted write leaves
	// the alternate bank intact.
	uint32_t cur = 0U;
	batt_ocv_ee_read_res_t r = read_fn(ctx, base + (int)BATT_OCV_EE_CRC_OFF, &cur);
	if (r == BATT_OCV_EE_READ_ERR) {
		return false;
	}
	if (r != BATT_OCV_EE_READ_EMPTY && cur != 0U) {
		ops[n_ops].slot = (uint16_t)(base + (int)BATT_OCV_EE_CRC_OFF);
		ops[n_ops].val = 0U;
		n_ops++;
	}

	for (int i = 0; i < (int)BATT_OCV_EE_CRC_OFF; i++) {
		r = read_fn(ctx, base + i, &cur);
		if (r == BATT_OCV_EE_READ_ERR) {
			return false;
		}
		if (r != BATT_OCV_EE_READ_OK || cur != desired[i]) {
			ops[n_ops].slot = (uint16_t)(base + i);
			ops[n_ops].val = desired[i];
			n_ops++;
		}
	}

	// Commit CRC32 last after all payload/header/seq words succeed.
	ops[n_ops].slot = (uint16_t)(base + (int)BATT_OCV_EE_CRC_OFF);
	ops[n_ops].val = desired[BATT_OCV_EE_CRC_OFF];
	n_ops++;

	return commit_fn(ctx, ops, n_ops);
}

bool batt_ocv_ee_ab_save(const batt_ocv_learn_state_t *st, bool enabled,
		batt_ocv_ee_read_fn read_fn, batt_ocv_ee_commit_fn commit_fn, void *ctx) {
	if (!st || !st->initialized || !read_fn || !commit_fn) {
		return false;
	}

	int best_bank = 0;
	uint32_t best_seq = 0U;
	uint32_t best_words[BATT_OCV_EE_BANK_WORDS];
	bool io_err = false;
	const bool have_valid = find_latest_bank(&best_bank, &best_seq, best_words,
			NULL, NULL, &io_err, NULL, read_fn, ctx);
	if (io_err) {
		return false;
	}

	uint32_t new_seq = have_valid ? ((best_seq + 1U) & BATT_OCV_EE_SEQ_MASK) : 1U;
	if (new_seq == 0U) {
		new_seq = 1U;
	}

	uint32_t desired[BATT_OCV_EE_BANK_WORDS];
	batt_ocv_ee_encode_bank(st, enabled, new_seq, desired);
	if (desired[BATT_OCV_EE_CRC_OFF] == 0U) {
		return false;
	}

	if (have_valid) {
		bool same = ((best_words[1] & 0x0FFFU) == (desired[1] & 0x0FFFU)) &&
				(best_words[0] == desired[0]);
		for (int i = 2; same && i < (int)BATT_OCV_EE_CRC_OFF; i++) {
			same = (best_words[i] == desired[i]);
		}
		if (same) {
			return true;
		}
	}

	const int target_bank = have_valid ? (1 - best_bank) : 0;
	return write_target_bank(target_bank, desired, read_fn, commit_fn, ctx);
}

bool batt_ocv_ee_ab_erase(batt_ocv_ee_read_fn read_fn,
		batt_ocv_ee_commit_fn commit_fn, void *ctx) {
	if (!read_fn || !commit_fn) {
		return false;
	}

	// Erase any older bank before the latest valid bank so an interrupted erase
	// never resurrects a stale enabled/learned model from the older bank.
	// Abort if a bank with a committed tag fails payload reads (e.g. transient
	// rollover error) rather than guessing which bank is newer.
	int best_bank = 0;
	bool io_err = false;
	bool tag_nonzero[BATT_OCV_EE_NUM_BANKS] = { false, false };
	(void)find_latest_bank(&best_bank, NULL, NULL, NULL, NULL, &io_err, tag_nonzero, read_fn, ctx);
	if (io_err) {
		return false;
	}
	const int order[BATT_OCV_EE_NUM_BANKS] = { 1 - best_bank, best_bank };

	batt_ocv_ee_op_t ops[BATT_OCV_EE_NUM_BANKS];
	size_t n_ops = 0U;
	for (int i = 0; i < (int)BATT_OCV_EE_NUM_BANKS; i++) {
		if (tag_nonzero[order[i]]) {
			ops[n_ops].slot = (uint16_t)(order[i] * (int)BATT_OCV_EE_BANK_WORDS +
					(int)BATT_OCV_EE_CRC_OFF);
			ops[n_ops].val = 0U;
			n_ops++;
		}
	}

	if (n_ops == 0U) {
		return true;
	}
	return commit_fn(ctx, ops, n_ops);
}

bool batt_ocv_ee_significant_delta(const batt_ocv_learn_state_t *saved_st, bool saved_enabled,
		const batt_ocv_learn_state_t *cur_st, bool cur_enabled) {
	if (!cur_st || !cur_st->initialized) {
		return saved_st && saved_st->initialized;
	}
	if (!saved_st || !saved_st->initialized) {
		return cur_enabled || (cur_st->update_count > 0U) || cur_st->pack_mismatch;
	}
	if (saved_enabled != cur_enabled ||
			saved_st->pack_mismatch != cur_st->pack_mismatch ||
			saved_st->type != cur_st->type ||
			saved_st->cells != cur_st->cells ||
			fabsf(saved_st->ah_config - cur_st->ah_config) > 1e-6f) {
		return true;
	}

	const float q_usable = cur_st->q_usable;
	if (!isfinite(q_usable) || q_usable <= 0.0f) {
		return false;
	}

	float sum_diff = 0.0f;
	float max_bin_diff = 0.0f;
	float max_p_diff = 0.0f;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float dq = fabsf(cur_st->q[i] - saved_st->q[i]);
		if (dq > max_bin_diff) {
			max_bin_diff = dq;
		}
		sum_diff += cur_st->q[i] - saved_st->q[i];

		const float dp = fabsf(cur_st->p[i] - saved_st->p[i]);
		if (dp > max_p_diff) {
			max_p_diff = dp;
		}
	}

	return (max_bin_diff >= 0.01f * q_usable) ||
			(fabsf(sum_diff) >= 0.015f * q_usable) ||
			(max_p_diff >= 0.02f);
}
