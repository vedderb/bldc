/*
    Copyright 2022 - 2026 Joel Svensson  svenssonjoel@yahoo.se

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

/** @file lbm_version.h */

#ifndef LBM_VERSION_H_
#define LBM_VERSION_H_

#ifdef __cplusplus
extern "C" {
#endif

#define STR2(X) #X
#define STR(X)  STR2(X)

/** LBM major version */
#define LBM_MAJOR_VERSION 0u
/** LBM minor version */
#define LBM_MINOR_VERSION 42u
/** LBM patch revision */
#define LBM_PATCH_VERSION 0u

#define LBM_VERSION_STRING STR(LBM_MAJOR_VERSION) "." STR(LBM_MINOR_VERSION) "." STR(LBM_PATCH_VERSION)

/*! \page changelog Changelog

Dec 18 2026: Version 0.42.0
  - Bytecode: an optional bytecode VM (LBM_USE_BYTECODE). Bytecode is an
    opaque immutable type made with (bytecode code consts [offset]), and
    all bytecode is verified when it is created.
  - lbmc: an offline compiler from LispBM to bytecode (utils/lbmc), with
    a command line tool. Output is inline or split (.lisp + .lbc), and
    compiled functions can be placed in the constant heap.
  - bc-compile: on-device compilation of functions to bytecode
    (LBM_USE_BC_COMPILER), and bc-lite-compile, a small on-device compiler
    for a subset of LispBM (LBM_USE_BC_LITE).
  - Fast path for fundamental operations in the evaluator.
  - Reader speedup. Integer literals that do not fit an i are no longer
    truncated.
  - lbm_get_eval_state_requested function.
  - Fixed bufget-i32 returning only 28 bits on 32-bit platforms.
  - Fixed out of bounds access in bufget and bufset with negative indices.
  - Fixed bufset-bits little-endian writing outside the field and
    bufget-bits big-endian above 56 bits.
  - Fixed the reader flags of a @const-start block being lost across a
    dynamic load (first defun of the block ended up in RAM).
  - Fixed crash when moving an empty lisp array to the constant heap, and
    move-to-flash no longer copies already constant lists.
  - Fixed image system silently failing on custom types and defrag mem.
  - Fixed flatten of 0 byte bytearrays and unflatten not checking its
    array allocation.
  - Fixed tokenizer leaking a merror as a symbol when allocating an f64
    failed.
  - Fixes to trap in spawn-trap contexts, spawn-trap exit messages when
    a context kills itself, and spawn reading past its arguments.
  - Fixes to environments in recv (non-matching patterns) and match
    (failing guards).
  - Fixes in strmatch (read past end of string), bufcpy (overlapping
    source and destination), lbm_print_value (string termination),
    lbm_list_append (nil), rs-encode/rs-decode (writable array required)
    and dm-alloc (size 0).

Oct 16 2026: Version 0.41.0
  - Arithmetic now computes the maximum type to promote to before performing the
    operation in native words. Encoding to promoted type at the end.
    This changes overflow behaviour to be more naturally expected (no intermediate
    flows).
  - Fixed bug in comparisons, zero and 1 argument comparisons now return type error.
  - Rewriting dec_as_X to allow compiler to generate jump tables.
  - Fixed bug that could lead to atomic state leaking out through an error.
  - bufset-bits and bufget-bits for extracting values from CAN frames.
  - Flag for semantics choice on member function (return tail on match).
  - Fundamental append improved efficiency.
  - str-from-n accepts %f format on whole integers as well.
  - There are no more critical error paths. A critical error means the
    runtime system is corrupted beyond repair.

Sep 6 2026: Version 0.40.0
  - Fix bug in handover to ptr-rev gc from stack gc. Large nested
    arrays could still exhaust gc stack and crash.
  - Add a recursion counter to struct_eq.
  - Add a quickpath to struct_eq that does not grow call-stack.
  - Add a recursion counter to match.
  - Add a quickpath to match that does not grow call-stack.

Sep 5 2026: Version 0.39.0
  - Garbage collector fix: switches to ptr-rev garbage collection
    when the explicit stack version runs out of stack. Combines
    ptr-rev correctness and stack version efficiency.
  - Fix to generic pointer reversal traversal to correctly follow
    channel dependencies. Also, to correctly error out if someone
    tries to store a channel into an Image.
  - Format safety check in str-from-n to rule out segfault if abused.
  - Send can now deliver messages to named threads by name rather than
    ID.
  - Fix in defrag_mem: It did additional and pointless compactions.
  - Reset atomic state if the RTS resets.
  - Fix in lbm_allocate_const_raw and write_raw to correctly track
    size.
  - Fix off by one error in lbm_memory_shrink.
  - Fix in read-eval-program that could make locals forever
    bound in closures created by the read program.

Jul 11 2026: Version 0.38.0
  - Important bug fix in the image system after update to store symbols names in top half.
  - String pattern matching functions based on lua (extensions).
  - Adding tests of image system.

Jul 2 2026: Version 0.37.0
  - Symbol names are now stored in the top half of the image (the bootable image).
    This fixes an issue where creating new symbols and NOT saving the image can
    lead to a corrupted image state.
  - unzip is part of the dynamic load extensions.
  - Lots of additions in the Linux REPL (qt, mcp).
  - Additions to text rendering in the display extensions from dovpear
  - Code delimination comments unification (work in progress).
  - Documenting LispBM stance in documents: SECURITY.md, CONTRIBUTING.md and TESTING.md.
  - Being very clear of usage of third party code usage in THIRD-PARTY-NOTICES.md.

Feb 8 2026: Version 0.36.0
  - Bugfix in lbm_defrag_mem that could cause unnecessary runs of compaction.
  - Bugfix in reader related to reading of ByteArrays and Arrays.
  - Bugfix in GC related to Arrays (could cause issues with call-cc and usage of high level "lisp" arrays).
  - Bugfix in set-assoc so that it will not try to modify constant values.
  - Big refactor and "tightening up" of the reader code.
  - Code size optimization for code that is not performance critical.
  - Refactor of application_start and closure_application_args for efficiency and correctness.
  - THIRD-PARTY-NOTICES.md gives credit to external code integrated into LBM.

Dec 14 2025: Version 0.35.0
  - Changing const heap indexing so that const and ram heap indices are computed
    in the same way.
  - Optimizations in env.c for using efficient heap access given known RW type.
  - Bugfix in local env lookup (Only triggerable by malformed closures).
  - Bugfix in lbm_define in lbm_c_interop
  - REPL makefile revamping and change to using a FEATURES list.
  - New macros for selecting LBM_MEMORY size (consider the old macros "deprecated").

Oct 28 2025: Version 0.34.1
  - Fix of c_unit tests.
  - Parallelisation of test suites.

Oct 27 2025: Version 0.34.0
  - Optimization of a bunch of typechecking bitmagic-functions in heap.h
  - Platform_thread for linux, windows, chibios, freertos, zephyr (need help testing all variants).
  - Example project for Chibios 21.11.3.
  - Accessor for the const_heap_index can be used to check if a loaded image is likely good or bad.
  - dsp_extensions.c/h (first attempt at these).
  - Inverting num_alloc logic used to check if allocations will succeed (optimization)
  - Libfreetype support in the ttf_extensions.
  - Additional testing of images
  - Bugfix in GC traversal of arrays (arrays with cycles and sharing).
  - Bugfix in Linux REPL that did not print bytearrays properly.
  - Bugfix in lbm_image when it comes to recreation of the next_symbol_id upon image load.
  - Bugfix in math_extensions that can be triggered using constant floats.
  - Bugfix in Linux REPL so that results from -s and -e arguments are shown.
  - Macros now support arbitrary number of arguments using rest-args. (compile with LBM_USE_MACRO_REST_ARGS).

Aug 8 2025: VERSION 0.33.0
  - Fix behavior of apply (laxsjo).
  - Macos-arm platform files (Josef).
  - Tile and clip in display library (Joakim).
  - Consistent escape sequences for strings (laxsjo).
  - Sharing and cycle detection for serialization into image.
  - Increased testing effort.
  - Repl prompt persistence improvements. (laxsjo)

APR 14 2025: VERSION 0.32.0
  - Fix image space calculation for flat value.
  - Fix symbol numbering restoration after image boot.
  - Initialize last_const_heap_ix to 0 in image_init.

APR 9 2025: VERSION 0.31.0
  - Fixes to resuming waiting for timeout.
  - Built in identity operation.
  - Buffers, arrays and structs can be allocated in DM.
  - Time based scheduler added.
  - Bugfix in create_binding_location.
  - TTF library based on libschrift.
  - "Lisp-images" runtime system images. (fastboot).
  - Bugfix in setassoc.
  - Pointer reversal algorithms for serialization and deserialization.

JAN 19 2025: Version 0.30.0
  - Loop macros and defun, defunret are part of LBM now.
  - Added "unsafe" variant of callcc for efficiency in cases where it can be used.
  - lbm_get_global_env_size function added.
  - Error printing when "trapped" can be toggled.
  - Added a defstruct functionality.
  - Custom types are being phased out where not absolutely needed.
  - Added mutex extensions.
  - Bugfixes and refactorings for making static analysis happy.

DEC 26 2024: Version 0.29.0
  - Identity operation added
  - Bugfix in recv-to.
  - bugfix in is_printable_string.

DEC 5 2024: Version 0.28.0
  - Fixes bugs in recv-to (receive with timeout).
  - Fixes crash when trying to read an empty buffer.
  - Error message improvements.
  - Display library character spacing when rendering upwards or downwards text (thanks r3n33).
  - Changes to how memory usage statistics is collected.
  - Pointer reversal GC now compatible with recent language additions.

NOV 5 2024: Version 0.27.0
  - A number of important bugfixes. A write out of bounds among the most important.
  - Addition of integer division operation (By Rasmus S)
  - A lot of refactoring for readability of code and reduce code complexity.
  - A defragmentable memory (compactible memory area).
  - Vesc interfacing in the LBM REPL.
AUG 6 2024: Version 0.26.0
  - Bugfix related to restargs.
  - coverage report in relation to the unit tests.
JUL 23 2024: Version 0.25.0
  - Multiple bugfixes.
  - Trap function on expressions.
  - Reference manual updates.
  - New String operations (Thanks Rasmus S)
  - Order of writes changed when writing to flash.

APR 28 2024: Version 0.24.0
  - Cleaning of lispbm repository. less to maintain.
  - Lots of improvements to documentation.
  - lbm_memory optimization.

MAR 9 2024: Version 0.23.0
  - rest-args functionality added to function application of lambda defined function.
  - Improved x86 REPL.
  - Reference manual is generated from LispBM script.
  - Optional env arguments for eval and eval-program.
  - Backwards indexing in setix using negative numbers.
  - Bug fix: type promotion
  - Bug fix: addition and subtraction of byte values

DEC 26 2023: Version 0.22.0
  - Built-in sort operation on lists.
  - Built-in list-merge operation.
  - Bugfix in map.
  - Literal forms for special characters.


NOV 28 2023: Version 0.21.0
  - Removed partial evaluation.
  - Added a built-in loop.
  - Modification to built-in implementation of map.
  - Addition of pointer-reversal garbage collector. Not on by default.
  - Improved error messages.

NOV 1 2023: Version 0.20.0
  - Added lbm_set_error_suspect function to enable extension authors to point out in more detail what is wrong.
  - Improvement to error messages in some cases.
  - Changed behavior of set family on functions when variable is not already bound (now an error).
  - Fix of bug in flat_value handling.

OCT 8 2023: Version 0.19.0
  - Error message and callback on GC stack overflow.
  - Functions for gc stack size statistics added.
  - GC does not look at constant values.
  - Changes to environment handling during pattern matches.

AUG 26 2023: Version 0.18.0
  - Removed wait-for flags
  - Fix bug in unblock_unboxed when unblocking with error value.

JUL 29 2023: Version 0.17.0
  - Addition of a timeout functionality to blocked contexts.
  - recv-to special form added for receives with a timeout.
  - block_context_from_extension_timeout function added.
  - Unified sleeping and blocked queues.
  - Added a new optional argument to spawn and spawn-trap that can be used to provide a name for the thread.
  - Added profiler functionality.

JUL 16 2023: Version 0.16.0
  - Addition of flat values as a type in the language.
  - Addition of kill function for termination of threads.

JUN 29 2023: version 0.15.0
  - Bug fix in lift_array_flash.
  - Bug fix in map.
  - Bug fix in reader.
  - Bug fix in dynamic load.
  - Bug fix in quasiquotation expansion.

JUN 8 2023: Version 0.14.0
  - wait-for that blocks code unless a flag is set.
  - Bug fix in undefine.
  - Lots of cleaning and refactoring.

MAY 5 2023: Version 0.13.0
  - Changed behavior of closure application to zero args. Used to be equivalent
    to application to nil.
  - Removed make-env and in-env.
  - Refactoring for readability. allocate_closure in eval_cps.

APR 30 2023: Version 0.12.0
  - added make-env and in-env for a kind of namespace management.
  - Deeply nested errors are resolved using longjmp.

Apr 4 2023: Version 0.11.0
  - Incremental read evaluates expressions as soon as possible while reading.
  - move-to-flash for storing constant parts of program in flash.
  - All arrays are now byte-arrays. [type-X 1 2 3]-syntax removed.

Mar 19 2023: Version 0.10.0
  - Added deconstructive let bindings with optional dont-care fields.
  - Added (var x (....)) for local bindings in progn.
  - Added setq
  - Curly brackets { .... } syntax as sugar over progn.

Feb 18 2023: Version 0.9.0
  - Arrays in flat_value are stored verbatim, not as ptr.
  - Mutex locking granularity changed in multiple places.

Feb 10 2023: Version 0.8.1
  - Flat representation of heap values added.
  - Added queue locking to GC
  - As an experiment blocked contexts are unblocked by the evaluator in a safe state.

Jan 28 2023: Version 0.8.0
  - Changed return value of define from being the bound symbol to
    being the value.
  - Many of the more general extensions from Benjamin's BLDC repository
    has moved into the LispBM source code.

Dec 11: Version 0.7.1
  - Changes to heap_allocate_cell for readability and perhaps performance.
  - Added heap_allocate_list for allocation of multiple cells at once.

Nov 9: Version 0.7.1
  - Bugfix: string literal lengths.
  - not-eq and != added.
  - Corrected behaviour for eval when applied to no argument.
  - lbm_memory operations are protected by mutex.
  - Fixes to eval-program.
  - Added multiple condition conditional function called cond.

Oct 31: Version 0.7.1
  - Added optional boolean guards to pattern matches.
  - Built in map and reverse.

Oct 16: Version 0.7.0
  - Refactoring for evaluation speed.
  - Removed possibility to step through code.
  - Oldest message is removed on mailbox full.
  - Added spawn-trap inspired by Erlang (but simplified).

Sep 25: Version 0.7.0
  - Removed namespaces (they were too restricted).
  - Mailboxes are now stored in arrays of default size 10 mails.
    Mailbox size can be changed using set-mailbox-size.

Sep 16 2022: Version 0.6.0
  - Source code can be streamed onto the heap. This means there is no need
    for a large buffer on the MCU (or area of flash) to parse source code
    from

Sep 5 2022: Version 0.6.0
  - Refactoring of array-reader. Array reading is no longer done monolithically
    inside of the tokpar framework, but rather as a cooperation between the
    evaluator and the tokenizer.

Sep 3 2022: Version 0.6.0
  - Round-robin scheduling + Addition of an Atomic construct to use with care.

Aug 1 2022: Version 0.5.4
  - Easing use of the LBM library from C++ code.

Jul 25 2022: Version 0.5.4
  - lbm_define can now create variables (#var) in variable memory from
    the C side of things.
  - Simple namespaces.

Jul 18 2022: Version 0.5.4
  - Added pattern matching support for i64, u64 and double.
  - Fixed issue with pattern matching on i32, u32.

Jul 17 2022: Version 0.5.4
  - Refactoring with readability in focus.
  - Computing encodings of commonly used symbol constants (for eval_cps) at compile time
    rather than repeatedly at runtime.

Jul 13 2022: Version 0.5.4
  - Added function that lookups based on the second field in assoc structures.
    Called it "cossa" as it is like assoc but backwards.

Jul 4 2022: Version 0.5.4
  - Added possibility to partially apply closures. A partially applied closure
    is again a closure.

May 24 2022: Version 0.5.3
  - Fixed bug related to float-array literals not accepting whole numbers unless containing a decimal (0).

May 22 2022: Version 0.5.3
  - Fixed bug that could cause problems with call-cc on 64bit platforms.
  - bind_to_key_rest continuation refactoring to use indexing into stack.
  - Fix evaluator bug in progn that made tail-call not fire properly when there
    is only one expr in the progn sequence.

May 10 2022: Version 0.5.3
 - symbols starting with "ext-" will be allocated into the extensions-list
   and can on the VESC version of lispbm be dynamically bound to newly loaded
   extensions at runtime.

May 8 2022: Version 0.5.2
 - Added new macros for 10, 12 and 14K lbm_memory sizes.

May 5 2022: Version 0.5.2
 - Line and column numbers associated with read errors.
 - More explanatory descriptions in error messages related to read errors.

May 2 2022: Version 0.5.2
 - Performance tweaks to the evaluator. Small but positive effect.

May 1 2022: Version 0.5.2
 - Added lbm_stack_reserve for allocating multiple words on stack
   in one function call (and one check on stack limits).

Apr 19 2022: Version 0.5.2
 - Added a reader_done_callback that is run when a context is done
   with a reading task.
 - Array-literal syntax.
 - Restructure symbol evaluation for efficiency and readability.
 - Rewrite progn to update stack in place when possible.
 - Removed a bunch of conversion back and forth from C and LBM representation
   of continuation identifiers in eval_cps. They are now compared in encoded
   form in the evaluator.
 - Added lbm_cadr and replaced lbm_car(lbm_cdr(x)) with lbm_cadr(x) in
   the evaluator.

Apr 10 2022: Version 0.5.1
 - Removed the prelude.lisp, prelude.xxd step of building LBM.
 - A continuation created by call-cc can be applied to 0 or 1 argument.
   If there are 0 arguments an implicit application to nil takes place.

Mar 26 2022: Version 0.5.0
 - Optimized code-path for closure applications.
 - 64 and 32 bit support from a single source code
 - Added math extensions library from Benjamin Vedder
 - Added String manipulation extensions library from Benjamin Vedder

Mar 10 2022: Version 0.4.2
 - Added the lbm_set_error_reason function.

Mar 02 2022: Version 0.4.2
 - Bug fix in initialization of contexts.

Feb 28 2022: Version 0.4.2
 - First go at human-readable error messages.
 - Finished contexts are immediately and completely removed.
 - Context ids are now set to the index into the lbm_memory
   where the context structure is stored.

Feb 21 2022: Version 0.4.1
 - Bug fixes in gc related to arrays


Feb 20 2022: Version 0.4.0
 - Adds support for macros.
 - Adds call-cc for escaping and abortive continuations.

Feb 17 2022: version 0.3.0
 - Added lbm_undefine to c_interop.
 - Added lbm_share_array to c_interop.
 - Added lbm_create_array to c_interop.
 - #var variables with more efficient storage and lookup.
   variables are set using `setvar`.
 - Spawn optionally takes a number argument before the closure argument
   to specify stack size.
 - Extensions are stored in an array and occupy a range of dedicated symbol values.

Feb 14 2022: version 0.2.0
 - Added GEQ >= and LEQ <= comparisons.

Feb 13 2022: version 0.1.1
 - Bug fix in handling of environments in progn.

Feb 11 2022: version 0.1.0
  - First state to be given a numbered version (0.1.0)
*/


#ifdef __cplusplus
}
#endif
#endif
