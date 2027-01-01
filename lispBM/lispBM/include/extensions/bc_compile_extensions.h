/*
    Copyright 2026 Joel Svensson        svenssonjoel@yahoo.se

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

#ifndef BC_COMPILE_EXTENSIONS_H_
#define BC_COMPILE_EXTENSIONS_H_

/** On-device bytecode compilation (requires LBM_USE_BC_COMPILER, which
 *  requires LBM_USE_BYTECODE). Registers:
 *
 *    (bc-compile f)         bytecode version of closure f, or f unchanged
 *                           if it cannot be compiled
 *    (bc-compile-reason f)  string: why f is (not) compiled
 *    (bc-disasm f)          print the disassembly of bytecode f
 */
void lbm_bc_compile_extensions_init(void);

#endif
