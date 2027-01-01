/*
    Copyright 2026 Benjamin Vedder

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

#ifndef BC_LITE_EXTENSIONS_H_
#define BC_LITE_EXTENSIONS_H_

/** A small on-device bytecode compiler for a subset of LispBM (requires
 *  LBM_USE_BC_LITE and LBM_USE_BYTECODE). Adds bc-lite-compile and
 *  bc-lite-compile-reason. */
void lbm_bc_lite_extensions_init(void);

#endif
