/*
    Copyright 2018, 2024, 2025  Joel Svensson        svenssonjoel@yahoo.se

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
/** \file heap.h */

#ifndef HEAP_H_
#define HEAP_H_

#include <string.h>
#include <stdarg.h>

#include "lbm_types.h"
#include "symrepr.h"
#include "stack.h"
#include "lbm_memory.h"
#include "lbm_defines.h"
#include "lbm_channel.h"
#include "lbm_image.h"
#include "lbm_bc_format.h"
#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

/*
Planning for a more space efficient heap representation.
TODO: Need to find a good reference to read up on this.
      - List based heap
      - Easy to implement and somewhat efficient

0000 0000  Size    Free bits
003F FFFF  4MB      10
007F FFFF  8MB       9
00FF FFFF  16MB      8
01FF FFFF  32MB      7
03FF FFFF  64MB      6         * Kind of heap size I am looking for
07FF FFFF  128MB     5
0FFF FFFF  256MB     4
1FFF FFFF  512MB     3


--- May 9 2021 ---
Actually now I am much more interested in way smaller memories ;)

0000 0000  Size    Free bits
0000 0FFF   4KB     20          |
0000 1FFF   8KB     19          |
0000 3FFF  16KB     18          |
0000 7FFF  32KB     17          |
0000 FFFF  64KB     16          |
0001 FFFF  128KB    15          |
0003 FFFF  256KB    14          | - This range is very interesting.
0007 FFFF  512KB    13
000F FFFF  1MB      12
001F FFFF  2MB      11
003F FFFF  4MB      10
007F FFFF  8MB       9
00FF FFFF  16MB      8
01FF FFFF  32MB      7
03FF FFFF  64MB      6
07FF FFFF  128MB     5
0FFF FFFF  256MB     4
1FFF FFFF  512MB     3

Those are the kind of platforms that are fun... so a bunch of
wasted bits in heap pointers if we run on small MCUs.

-----------------

it is also the case that not all addresses will be used if all "cells" are
of the same size, 8 bytes...

value 0: 0000 0000
value 1: 0000 0008
value 3: 0000 0010
value 4: 0000 0018

Means bits 0,1,2 will always be empty in a valid address.

Cons cells also need to be have room for 2 pointers. So each ted cell from
memory should be 8bytes.

Things that needs to be represented within these bits:

 - GC MARK one per cell
 - TYPE: type of CAR and type of cons

Types I would want:
 - Full 32bit integer. Does not leave room for identification of type
 - Float values.  Same problem


Free bits in pointers 64MB heap:
31 30 29 28 27 26                               2 1 0
0  0  0  0  0  0  XX XXXX XXXX XXXX XXXX XXXX X 0 0 0


Information needed for each cell:
 Meaning  |   bits total | bits per car | bits per cdr
 GC mark  |    2         |   1          |   1          - only one of them will be used (the other is wasted)   
 Type     |    2x        |   x          |   x
 Ptr/!ptr |    2         |   1          |   1


Types (unboxed):
 - Symbols
 - 28bit integer   ( will need signed shift right functionality )
 - 28bit unsigned integer
 - Character

If four types is all that should be possible (unboxed). then 2 bits are needed to differentiate.  
2 + 1 + 1 = 4 => 28bits for data.

bit 0: ptr/!ptr
bit 1: gc
bit 2-3: type (if not ptr)
bit 3 - 24 ptr (if ptr)
bit 4 - 31 value (if value)

An unboxed value can occupy a car or cdr field in a cons cell.

types (boxed) extra information in pointer to cell can contain information
 - 32 bit integer
 - 32 bit unsigned integer
 - 32 bit float

boxed representation:
  [ptr| cdr]
    |
  [Value | Aux + GC_MARK]

Kinds of pointers:
 - Pointer to cons cell.
 - Pointer to unboxed value  (fixnums not in a list, I hope this is so rare that it can be removed )  
   - integer
   - unsigned integer
   - symbol
   - float
 - Pointer to boxed value.
   - 32 bit integer
   - 32 bit unsigned integer
   - 32 bit float
 - (Maybe something else ? Vectors/strings allocated in memory not occupied by heap?)
   - vector of int
   - vector of uint
   - vector of float
   - vector of double
   - String

13 pointer"types" -> needs 4 bits
for 64MB heap there are 6 free bits. So with this scheme going to 128MB or 256MB heap 
is also possible

 a pointer to some off heap vector/string could be represented by

 [ptr | cdr]
   |
 [full pointer | Aux + GC_MARK]
   |
 [VECTOR]

Aux bits could be used for storing vector size. Up to 30bits should be available there
>> This is problematic. Now the information that something is a vector is split up 
>> between 2 cons cells. This means GC needs both of these intact to be able to make 
>> proper decision.
>> Will try to resolve this by adding some special symbols. But these must be symbols 
>> that cannot occur normally in programs. Then an array could be:

 [Full pointer | ARRAY_SYM + GC_MARK]
     |
 [VECTOR]

>> Boxed values same treatment as above.
>> TODO: Could this be simpler?

[ VALUE | TYPE_SYM + GC_MARK]


0000 00XX XXXX XXXX XXXX XXXX XXXX X000   : 0x03FF FFF8
1111 AA00 0000 0000 0000 0000 0000 0000   : 0xFC00 0000 (AA bits left unused for now, future heap growth?)
 */

typedef enum {
  LBM_FLASH_WRITE_OK,
  LBM_FLASH_FULL,
  LBM_FLASH_WRITE_ERROR
} lbm_flash_status;

/** Struct representing a heap cons-cell.
 *
 */
typedef struct {
  lbm_value car;
  lbm_value cdr;
} lbm_cons_t;

/**
 *  Heap state
 */
typedef struct {
  lbm_cons_t *heap;
  lbm_value freelist;          // list of free cons cells.
  lbm_stack_t gc_stack;

  lbm_uint heap_size;          // In number of cells.
  lbm_uint heap_bytes;         // In bytes.

  lbm_uint num_free;           // Number of free cells.
  lbm_uint num_alloc_arrays;   // Number of arrays allocated.

  lbm_uint gc_num;             // Number of times gc has been performed.
  lbm_uint gc_marked;          // Number of cells marked by mark phase.
  lbm_uint gc_recovered;       // Number of cells recovered by sweep phase.
  lbm_uint gc_recovered_arrays;// Number of arrays recovered by sweep.
  lbm_uint gc_least_free;      // The smallest length of the freelist.
  lbm_uint gc_last_free;       // Number of elements on the freelist
                               // after most recent GC.
} lbm_heap_state_t;

extern lbm_heap_state_t lbm_heap_state;

typedef bool (*const_heap_write_fun)(lbm_uint w, lbm_uint ix);

typedef struct {
  lbm_uint *heap;
  lbm_uint  next;  // next free index.
  lbm_uint  size;  // in lbm_uint words. (cons-cells = words / 2)
} lbm_const_heap_t;

/**
 *  The header portion of an array stored in array and symbol memory.
 *  An array is always a byte array. use the array-extensions for
 *  storing and reading larger values from arrays.
 */
typedef struct {
  lbm_uint size;            /// Number of elements
  lbm_uint *data;           /// pointer to lbm_memory array or C array.
} lbm_array_header_t;

typedef struct {
  lbm_uint size;
  lbm_uint *data;
  uint32_t index;         // Limits arrays to max 2^32-1 elements.
} lbm_array_header_extended_t;

/* Flags of a bytecode object, besides LBM_BC_FLAG_REST_ARGS from the
   chunk header. */
#define LBM_BC_FLAG_VERIFIED   0x02u  // Proven by the verifier, runs in the fast VM
#define LBM_BC_FLAG_OWNS_CODE  0x80u  // The code bytes follow the constants in the block

/** A bytecode object (LBM_TYPE_BYTECODE), immutable once created. The
 *  heap cell points to one lbm_malloc block (or, in the constant heap,
 *  to a header written to flash) holding this header, the constants and,
 *  when LBM_BC_FLAG_OWNS_CODE is set, the code. Otherwise the code is
 *  borrowed from the constant heap. The first three fields are those of
 *  lbm_array_header_extended_t, so the GC marks the constants as it
 *  marks a lisp array.
 */
typedef struct {
  lbm_uint        size;       // nconsts * sizeof(lbm_value)
  lbm_value      *consts;     // NULL when size == 0
  uint32_t        index;      // GC bookkeeping, 0 in the constant heap
  uint8_t         nparams;
  uint8_t         nlocals;
  uint8_t         frame_need; // FRAME_HDR_SIZE + verified max stack, or FRAME_HDR_SIZE
  uint8_t         flags;      // LBM_BC_FLAG_*
  const uint8_t  *code;       // First instruction, the chunk header is at code - LBM_BC_HDR_SIZE
} lbm_bc_t;

#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L
_Static_assert(offsetof(lbm_bc_t, size) == offsetof(lbm_array_header_extended_t, size),
               "lbm_bc_t size must match lbm_array_header_extended_t");
_Static_assert(offsetof(lbm_bc_t, consts) == offsetof(lbm_array_header_extended_t, data),
               "lbm_bc_t consts must match lbm_array_header_extended_t data");
_Static_assert(offsetof(lbm_bc_t, index) == offsetof(lbm_array_header_extended_t, index),
               "lbm_bc_t index must match lbm_array_header_extended_t");
_Static_assert(sizeof(lbm_bc_t) % sizeof(lbm_uint) == 0,
               "lbm_bc_t must be a whole number of words");
#endif

/** Lock GC mutex
 *  Locks a mutex during GC marking when using the pointer reversal algorithm.
 *  Does nothing when using stack based GC mark.
 */
void lbm_gc_lock(void);
/* Unlock GC mutex
 */
void lbm_gc_unlock(void);

/** Initialize heap storage.
 * \param addr Pointer to an array of lbm_cons_t elements. This array must at least be aligned 4.
 * \param num_cells Number of lbm_cons_t elements in the array.
 * \param gc_stack_size Size of the gc_stack in number of words.
 * \return true on success or false for failure.
 */
bool lbm_heap_init(lbm_cons_t *addr, lbm_uint num_cells,
                   lbm_uint gc_stack_size);

/** Add GC time statistics to heap_stats
 *
 * \internalonly
 *
 * \param dur Duration as reported by the timestamp callback.
 */
void lbm_heap_new_gc_time(lbm_uint dur);
/** Add a new free_list length to the heap_stats.
 *  Calculates a new freelist length and updates
 *  the GC statistics.
 *
 * \internalonly
 *
 */
void lbm_heap_new_freelist_length(void);
/** Check how many lbm_cons_t cells are on the free-list
 *
 * \return Number of free lbm_cons_t cells.
 */
static inline lbm_uint lbm_heap_num_free(void) {
  return lbm_heap_state.num_free;
}

/** Check how many lbm_cons_t cells are allocated.
 *
 * \return  Number of lbm_cons_t cells that are currently allocated.
 */
lbm_uint lbm_heap_num_allocated(void);
/** Size of the heap in number of lbm_cons_t cells.
 *
 * \return Size of the heap in number of lbm_cons_t cells.
 */
lbm_uint lbm_heap_size(void);
/** Size of the heap in bytes.
 *
 * \return Size of heap in bytes.
 */
lbm_uint lbm_heap_size_bytes(void);
/** Allocate an lbm_cons_t cell from the heap.
 *
 * \evalpaused
 *
 * \param type A type that can be encoded onto the cell (most often LBM_PTR_TYPE_CONS).
 * \param car Value to write into car position of allocated cell.
 * \param cdr Value to write into cdr position of allocated cell.
 * \return a heap cell on success and Memory_error on failure.
 */
lbm_value lbm_heap_allocate_cell(lbm_type ptr_type, lbm_value car, lbm_value cdr);

/** Allocate a list of n heap-cells.
 *
 * \evalpaused
 *
 * \param n The number of heap-cells to allocate.
 * \return A list of heap-cells or Memory error if unable to allocate.
 */
lbm_value lbm_heap_allocate_list(lbm_uint n);

/** Allocate a list of n heap-cells and initialize the values.
 *
 * \evalpaused
 *
 * \param ls The result list is passed through this ptr.
 * \param n The length of list to allocate.
 * \param valist The values in a va_list to initialize the list with.
 * \return An initialized list of heap-cells or Memory error if unable to allocate.
 */
lbm_value lbm_heap_allocate_list_init_va(unsigned int n, va_list valist);

/** Allocate a list of n heap-cells and initialize the values.
 *
 * \evalpaused
 *
 * \param n The length of list to allocate.
 * \param ... The values to initialize the list with.
 * \return allocated list or error symbol.
 */
lbm_value lbm_heap_allocate_list_init(unsigned int n, ...);
/** Decode an lbm_value representing a string into a C string
 *
 * \param val Value
 * \return allocated list or error symbol
 */
char *lbm_dec_str(lbm_value val);
/** Decode a readable array into both a data pointer and its size in one
 * call.
 *
 * \param val Value to decode.
 * \param data Output: pointer to the array's raw data.
 * \param size Output: the array's size in bytes.
 * \return true on success, false if val is not a readable array.
 */
bool lbm_dec_str_size(lbm_value val, char **data, size_t *size);
/** Decode a readable array, if the argument is not an array the result is NULL
  * \param val value to decode.
  * \return array pointer or NULL.
  */
lbm_array_header_t *lbm_dec_array_r(lbm_value val);
/** Decode an a read/write array, if the argument is not an array the result is NULL
 * \param val value to decode.
 * \return array pointer or NULL.
 */
lbm_array_header_t *lbm_dec_array_rw(lbm_value val);
/** Decode an lbm_value representing a char channel into an lbm_char_channel_t pointer.
 *
 * \param val Value
 * \return A pointer to an lbm_char_channel_t or NULL if the value does not encode a channel.
 */
lbm_char_channel_t *lbm_dec_channel(lbm_value val);
/** Decode an lbm_value representing a custom type into a lbm_uint value.
 *
 * \param val Value.
 * \return The custom type payload.
 */
lbm_uint lbm_dec_custom(lbm_value val);
/** Decode a numerical value as if it is char
 *
 * \param val Value to decode
 * \return The value encoded in val casted to a char. Returns 0 if val does not encode a number.
 */
uint8_t lbm_dec_as_char(lbm_value a);
/** Decode a numerical value as if it is unsigned
 *
 * \param val Value to decode
 * \return The value encoded in val casted to an unsigned int. Returns 0 if val does not encode a number.
 */
uint32_t lbm_dec_as_u32(lbm_value val);
/** Decode a numerical value as a signed integer.
 *
 * \param val Value to decode
 * \return The value encoded in val casted to a signed int. Returns 0 if val does not encode a number.
 */
int32_t lbm_dec_as_i32(lbm_value val);
/** Decode a numerical value as a float.
 *
 * \param val Value to decode.
 * \return The value encoded in val casted to a float. Returns 0 if val does not encode a number.
 */
float lbm_dec_as_float(lbm_value val);
/** Decode a numerical value as if it is a 64bit unsigned
 *
 * \param val Value to decode
 * \return The value encoded in val casted to an unsigned int. Returns 0 if val does not encode a number.
 */
uint64_t lbm_dec_as_u64(lbm_value val);
/** Decode a numerical value as a 64bit signed integer.
 *
 * \param val Value to decode
 * \return The value encoded in val casted to a signed int. Returns 0 if val does not encode a number.
 */
int64_t lbm_dec_as_i64(lbm_value val);
/** Decode a numerical value as a float.
 *
 * \param val Value to decode.
 * \return The value encoded in val casted to a float. Returns 0 if val does not encode a number.
 */
double lbm_dec_as_double(lbm_value val);

/** Decode a numerical value into the architecture defined unsigned integer type.
 *
 * \param val Value to decode
 * \return The value encoded in val casted to an unsigned int. Returns 0 if val does not encode a number.
 */
lbm_uint lbm_dec_as_uint(lbm_value val);

/** Decode a numerical value into the architecture defined signed integer type.
 *
 * \param val Value to decode
 * \return The value encoded in val casted to a signed int. Returns 0 if val does not encode a number.
 */
lbm_int lbm_dec_as_int(lbm_value val);

lbm_uint lbm_dec_raw(lbm_value v);
/** Allocates an lbm_cons_t cell from the heap and populates it.
 *
 * \param car The value to put in the car field of the allocated lbm_cons_t.
 * \param cdr The value to put in the cdr field of the allocated lbm_cons_t.
 * \return A value referencing the lbm_cons_t or enc_sym(SYM_MERROR) if heap is full.
 */

lbm_value lbm_cons(lbm_value car, lbm_value cdr);

/** Accesses the car field of an lbm_cons_t.
 *
 * \param cons Value
 * \return The car field of the lbm_cons_t if cons is a reference to a heap cell.
 * If cons is nil, the return value is nil. If the value
 * is not cons or nil, the return value is enc_sym(SYM_TERROR) for type error.
 */
lbm_value lbm_car(lbm_value cons);
/** Accesses the car field the car field of an lbm_cons_t.
 *
 * \param cons Value
 * \return The car of car field or nil.
 */
lbm_value lbm_caar(lbm_value c);
/** Accesses the car of the cdr of an cons cell
 *
 * \param c Value
 * \return the cdr field or type error.
 */
lbm_value lbm_cadr(lbm_value c);
/** Accesses the cdr field of an lbm_cons_t.
 *
 * \param cons Value
 * \return The cdr field of the lbm_cons_t if cons is a reference to a heap cell.
 * If cons is nil, the return value is nil. If the value
 * if not cons or nil, the return value is enc_sym(SYM_TERROR) for type error.
 */
lbm_value lbm_cdr(lbm_value cons);
/** Accesses the cdr of an cdr field of an lbm_cons_t.
 *
 * \param cons Value
 * \return The cdr of the cdr field of the lbm_cons_t if cons is a reference to a heap cell.
 * If cons is nil, the return value is nil. If the value
 * if not cons or nil, the return value is enc_sym(SYM_TERROR) for type error.
 */
lbm_value lbm_cddr(lbm_value c);

// List functions
/** Calculate the length of a proper list
 *
 * \cycledanger
 * \evalpaused
 *
 * \param c A list
 * \return The length of the list. Unless the value is a cyclic structure on the heap, this function will terminate.
 */
lbm_uint lbm_list_length(lbm_value c);
/** Reverse a proper list destroying the original.
 *
 * \cycledanger
 * \evalpaused
 *
 * \param list A list
 * \return The list reversed
 */
lbm_value lbm_list_destructive_reverse(lbm_value list);
/** Copy a list, terminating the copy with tail instead of nil.
 *
 * \cycledanger
 * \evalpaused
 *
 * \param m Number of elements to copy or -1 for all. If -1, m will be updated with the length of the list
 * \param list A list.
 * \param tail Value to use as the cdr of the last copied cell (enc_sym(SYM_NIL) for a normal copy).
 * \return Copied list (ending in tail) or enc_sym(SYM_MERROR) if heap is full.
 */
lbm_value lbm_list_copy(int *m, lbm_value list, lbm_value tail);

/** A destructive append of two lists
 *
 * \cycledanger
 * \evalpaused
 *
 * \param list1 A list
 * \param list2 A list
 * \return list1 with list2 appended at the end.
 */
lbm_value lbm_list_append(lbm_value list1, lbm_value list2);

/** Drop values from the head of a list.
 * \param n Number of values to drop.
 * \param ls List to drop values from.
 * \return The list with the n first elements removed.
 */
lbm_value lbm_list_drop(unsigned int n, lbm_value ls);
/** Index into a list.
 * \param l List to index into.
 * \param n Position to read out of the list.
 * \return Value at position n of l or nil if out of bounds.
 */
lbm_value lbm_index_list(lbm_value l, int32_t n);

// State and statistics
/** Get a copy of the heap statistics structure.
 *
 * \param A pointer to an lbm_heap_state_t to populate
 * with the current statistics.
 */
void lbm_get_heap_state(lbm_heap_state_t *);
/** Get the maximum stack level of the GC stack
 * \return maximum value the gc stack sp reached so far.
 */
lbm_uint lbm_get_gc_stack_max(void);
/** Get the size of the GC stack.
 * \return the size of the gc stack.
 */
lbm_uint lbm_get_gc_stack_size(void);
// Garbage collection
/** Increment the counter that is counting the number of times GC ran
 *
 * \internalonly
 */
void lbm_gc_state_inc(void);
/** Set the freelist to NIL. Means that no memory will be available
 *  until after a garbage collection.
 *
 *  \internalonly
 */
void lbm_nil_freelist(void);
/** Mark all heap cells reachable from an environment.
 *
 * \internalonly
 *
 * \param environment.
 */
void lbm_gc_mark_env(lbm_value);
/** Mark heap cells reachable from the lbm_value v.
 *
 * \internalonly
 *
 * \param  root
 */
void lbm_gc_mark_phase(lbm_value root);
/** Performs lbm_gc_mark_phase on all the values on the continuation stack.
 *  Unlike lbm_gc_mark_roots, the continuation stack also contains raw
 *  continuation markers that have the pointer bit set but are not real
 *  heap pointers, so each entry is range/type checked before being
 *  treated as a value to mark.
 *
 * \internalonly
 *
 * \param data Continuation stack data.
 * \param n Number of elements on the continuation stack.
 */
void lbm_gc_mark_continuation_stack(lbm_uint *data, lbm_uint n);
/** Performs lbm_gc_mark_phase on all the values in the roots array.
 *
 * \internalonly
 *
 * \param roots pointer to array of roots.
 * \param num_roots size of array of roots.
 */
void lbm_gc_mark_roots(lbm_uint *roots, lbm_uint num_roots);
/** Sweep up all non marked heap cells and place them on the free list.
 *
 * \internalonly
 *
 * \return 1
 */
int lbm_gc_sweep_phase(void);

// Array functionality
/** Allocate an bytearray in symbols and arrays memory (lispbm_memory.h)
 * and create a heap cell that refers to this bytearray.
 * \param res The resulting lbm_value is returned through this argument.
 * \param size Array size in number of 32 bit words.
 * \return 1 for success of 0 for failure.
 */
int lbm_heap_allocate_array(lbm_value *res, lbm_uint size);
/** Allocate an array in symbols and arrays memory (lispbm_memory.h)
 * and create a heap cell that refers to this array.
 * \param res The resulting lbm_value is returned through this argument.
 * \param size Array size in number of 32 bit words.
 * \return 1 for success of 0 for failure.
 */
int lbm_heap_allocate_lisp_array(lbm_value *res, lbm_uint size);
/** Convert a C array into an lbm array. If the C array is allocated in LBM MEMORY
 *  the lifetime of the array will be managed by GC.
 * \param res lbm_value result pointer for storage of the result array.
 * \param data C array.
 * \param type The type tag to assign to the resulting LBM array.
 * \param num_elt Number of elements in the array.
 * \return 1 for success and 0 for failure.
 */
int lbm_lift_array(lbm_value *value, char *data, lbm_uint num_elt);
/** Get the size of an array value.
 * \param arr lbm_value array to get size of.
 * \return -1 for failure or length of array.
 */
lbm_int lbm_heap_array_get_size(lbm_value arr);
/** Get a pointer to the data of an array for read only purposes.
 * \param arr lbm_value array to get pointer from.
 * \return NULL or valid pointer.
 */
const uint8_t *lbm_heap_array_get_data_ro(lbm_value arr);

/** Explicitly free an array.
 *  This function needs to be used with care and knowledge.
 * \param arr Array value.
 */
int lbm_heap_explicit_free_array(lbm_value arr);

int lbm_const_heap_init(const_heap_write_fun w_fun,
                        lbm_const_heap_t *heap,
                        lbm_uint *addr);

lbm_flash_status lbm_allocate_const_cell(lbm_value *res);
lbm_flash_status lbm_write_const_raw(lbm_uint *data, lbm_uint n, lbm_uint *res);
lbm_flash_status lbm_allocate_const_raw(lbm_uint nwords, lbm_uint *res);
lbm_flash_status write_const_cdr(lbm_value cell, lbm_value val);
lbm_flash_status write_const_car(lbm_value cell, lbm_value val);
lbm_flash_status lbm_const_write(lbm_uint *tgt, lbm_uint val);
lbm_uint lbm_flash_memory_usage(void);

/** Query the type information of a value.
 *
 * \param x Value to check the type of.
 * \return The type information.
 */
static inline lbm_type lbm_type_of(lbm_value x) {
  return (x & LBM_PTR_BIT) ? (x & LBM_PTR_TYPE_MASK) : (x & LBM_VAL_TYPE_MASK);
}

/** Query the type information of a value.
 *  Discards information about constness of value.
 *
 * \param x Value to check the type of.
 * \return The type information.
 */
static inline lbm_type lbm_type_of_functional(lbm_value x) {
  return (x & LBM_PTR_BIT) ?
    (x & (LBM_PTR_TO_CONSTANT_MASK & LBM_PTR_TYPE_MASK)) :
     (x & LBM_VAL_TYPE_MASK);
}

static inline lbm_value lbm_enc_cons_ptr(lbm_uint x) {
  return ((x << LBM_ADDRESS_SHIFT) | LBM_TYPE_CONS | LBM_PTR_BIT);
}

static inline lbm_uint lbm_dec_ptr(lbm_value p) {
  return ((LBM_PTR_VAL_MASK & p) >> LBM_ADDRESS_SHIFT);
}

#define LBM_RAM_HEAP 0
#define LBM_CONST_HEAP 1

extern lbm_cons_t *lbm_heaps[2];

static inline lbm_cons_t *lbm_dec_heap(lbm_value p) {
  lbm_uint h = (p & LBM_PTR_TO_CONSTANT_BIT) >> LBM_PTR_TO_CONSTANT_SHIFT;
  return lbm_heaps[h];
}

static inline lbm_value lbm_set_ptr_type(lbm_value p, lbm_type t) {
  return ((LBM_PTR_VAL_MASK & p) | t | LBM_PTR_BIT);
}

static inline lbm_value lbm_enc_sym(lbm_uint s) {
  return (s << LBM_VAL_SHIFT) | LBM_TYPE_SYMBOL;
}

static inline lbm_value lbm_enc_i(lbm_int x) {
  return ((lbm_uint)x << LBM_VAL_SHIFT) | LBM_TYPE_I;
}

static inline lbm_value lbm_enc_u(lbm_uint x) {
  return (x << LBM_VAL_SHIFT) | LBM_TYPE_U;
}

/** Set a known u32 value to a different u32 payload
 * \param v Value to update.
 * \param x new uint32_t payload.
 * \return updated value.
 */
extern lbm_value lbm_set_u32(lbm_value v, uint32_t x);

/** Set a known i32 value to a different u32 payload
 * \param v Value to update.
 * \param x new int32_t payload.
 * \return updated value.
 */
extern lbm_value lbm_set_i32(lbm_value v, int32_t x);

/** Set a known float value to a different u32 payload
 * \param v Value to update.
 * \param x new float payload.
 * \return updated value.
 */
extern lbm_value lbm_set_float(lbm_value v, float x);


/** Encode 32 bit integer into an lbm_value.
 * \param x Value to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_i32(int32_t x);

/** Encode 32 bit unsigned integer into an lbm_value.
 * \param x Value to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_u32(uint32_t x);

/** Encode a float into an lbm_value.
 * \param x float value to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_float(float x);

/** Encode a 64 bit integer into an lbm_value.
 * \param x 64 bit integer to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_i64(int64_t x);

/** Encode a 64 bit unsigned integer into an lbm_value.
 * \param x 64 bit unsigned integer to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_u64(uint64_t x);

/** Encode a double into an lbm_value.
 * \param x double to encode.
 * \return result encoded value.
 */
extern lbm_value lbm_enc_double(double x);

static inline lbm_value lbm_enc_char(uint8_t x) {
  return ((lbm_uint)x << LBM_VAL_SHIFT) | LBM_TYPE_CHAR;
}

static inline lbm_int lbm_dec_i(lbm_value x) {
  return (lbm_int)x >> LBM_VAL_SHIFT;
}

static inline lbm_uint lbm_dec_u(lbm_value x) {
  return x >> LBM_VAL_SHIFT;
}

static inline uint8_t lbm_dec_char(lbm_value x) {
  return (uint8_t)(x >> LBM_VAL_SHIFT);
}

static inline lbm_uint lbm_dec_sym(lbm_value x) {
  return x >> LBM_VAL_SHIFT;
}

/** Decode an lbm_value representing a float.
 * \param x Value to decode.
 * \return decoded float.
 */
extern float lbm_dec_float(lbm_value x);

/** Decode an lbm_value representing a double.
 * \param x Value to decode.
 * \return decoded float.
 */
extern double lbm_dec_double(lbm_value x);


static inline uint32_t lbm_dec_u32(lbm_value x) {
#ifndef LBM64
  return (uint32_t)lbm_car(x);
#else
   return (uint32_t)(x >> LBM_VAL_SHIFT);
#endif
}

/** Decode an lbm_value representing a 64 bit unsigned integer.
 * \param x Value to decode.
 * \return decoded uint64_t.
 */
extern uint64_t lbm_dec_u64(lbm_value x);

static inline int32_t lbm_dec_i32(lbm_value x) {
#ifndef LBM64
  return (int32_t)lbm_car(x);
#else
  return (int32_t)(x >> LBM_VAL_SHIFT);
#endif
}

/** Decode an lbm_value representing a 64 bit integer.
 * \param x Value to decode.
 * \return decoded int64_t.
 */
extern int64_t lbm_dec_i64(lbm_value x);

/**
 * Check if a value is a heap pointer
 * \param x Value to check
 * \return true if x is a pointer to a heap cell, false otherwise.
 */
static inline bool lbm_is_ptr(lbm_value x) {
  return (x & LBM_PTR_BIT);
}

static inline bool lbm_is_constant(lbm_value x) {
  return ((x & LBM_PTR_BIT && x & LBM_PTR_TO_CONSTANT_BIT) ||
          (!(x & LBM_PTR_BIT)));
}

/** Check if a ptr points to a constant.
 *  Must first check that x is a ptr type such as cons.
 *
 * \param x ptr value to check
 * \return true if x points to a constant, false otherwise.
 */
static inline bool lbm_ptr_is_constant(lbm_value x) {
  return (x & LBM_PTR_TO_CONSTANT_BIT);
}

/**
 * Check if a value is a Read/Writeable cons cell
 * \param x Value to check
 * \return true if x is a Read/Writeable cons cell, false otherwise.
 */
static inline bool lbm_is_cons_rw(lbm_value x) {
  return (x & (LBM_CONS_CONST_TYPE_MASK | LBM_PTR_BIT)) == LBM_EXACT_CONS_MASK;
  //return !((x & (LBM_CONS_CONST_TYPE_MASK | LBM_PTR_BIT)) ^ LBM_EXACT_CONS_MASK);
  //return (lbm_type_of(x) == LBM_TYPE_CONS);
}

/**
 * Check if a value is a Readable cons cell
 * \param x Value to check
 * \return true if x is a readable cons cell, false otherwise.
 */
static inline bool lbm_is_cons(lbm_value x) {
  return (x & (LBM_CONS_TYPE_MASK | LBM_PTR_BIT)) == LBM_EXACT_CONS_MASK;
  //return !((x & (LBM_CONS_TYPE_MASK | LBM_PTR_BIT)) ^ LBM_EXACT_CONS_MASK);
  //return lbm_is_ptr(x) && ((x & LBM_CONS_TYPE_MASK) == LBM_TYPE_CONS);
}

/**
 * Check if a value is a symbol
 *
 *  \param x Value to check
 *  \return true if x is a symbol, false otherwise.
 */
static inline bool lbm_is_symbol(lbm_value exp) {
  return !(exp & LBM_LOW_RESERVED_BITS);
}

/**
 * Check if a value is a the nil symbol
 *
 *  \param x Value to check
 *  \return true if x is a the nil symbol, false otherwise.
 */
static inline bool lbm_is_symbol_nil(lbm_value exp) {
  return !exp;
}

/**
 * Check if a value represents a number
 *
 * \param x Value to check.
 * \return true is x represents a number and false otherwise.
 */
static inline bool lbm_is_number(lbm_value x) {
  return
    (x & LBM_PTR_BIT) ?
    ((x & LBM_NUMBER_MASK) == LBM_NUMBER_MASK) :
    (x & LBM_VAL_TYPE_MASK);
}

// Check if an array is valid (an invalid array has been freed by someone explicitly)
/**
 * Check if a value represents a valid array.
 * An invalid array has been freed by someone explicitly.
 *
 * \param arr Value to check
 * \return true is arr represents a valid array, false otherwise.
 */
static inline bool lbm_heap_array_valid(lbm_value arr) {
  return !(lbm_is_symbol_nil(lbm_car(arr))); // this is an is_zero check similar to (a == NULL)
}

/** Check if value is an array that can be READ
 * \param x Value to check.
 * \return true if x represents a readable array and false otherwise.
 */
static inline bool lbm_is_array_r(lbm_value x) {
  lbm_type t = lbm_type_of(x);
  bool t_ok = ((t & LBM_PTR_TO_CONSTANT_MASK) == LBM_TYPE_ARRAY);
  bool t_valid = lbm_heap_array_valid(x);
  return ( t_ok && t_valid ) ;
}

static inline bool lbm_is_array_rw(lbm_value x) {
  return ((lbm_type_of(x) == LBM_TYPE_ARRAY) &&
          !(x & LBM_PTR_TO_CONSTANT_BIT) &&
          lbm_heap_array_valid(x));
}

static inline bool lbm_is_lisp_array_r(lbm_value x) {
  lbm_type t = lbm_type_of(x);
  return ((t & LBM_PTR_TO_CONSTANT_MASK) == LBM_TYPE_LISPARRAY);
}

static inline bool lbm_is_lisp_array_rw(lbm_value x) {
  return( (lbm_type_of(x) == LBM_TYPE_LISPARRAY) && !(x & LBM_PTR_TO_CONSTANT_BIT));
}

/** Check if value is a bytecode object, in RAM or in the constant heap. */
static inline bool lbm_is_bytecode(lbm_value x) {
  return (lbm_type_of(x) & LBM_PTR_TO_CONSTANT_MASK) == LBM_TYPE_BYTECODE;
}

/** Check if value is a RAM object whose data is an array of values that
 *  the GC marks: a lisp array, a bytecode object or a continuation stack. */
static inline bool lbm_is_ptr_array_rw(lbm_value x) {
  lbm_type t = lbm_type_of(x);
  return (t == LBM_TYPE_LISPARRAY ||
          t == LBM_TYPE_BYTECODE ||
          t == LBM_TYPE_CONT_STACK);
}


static inline bool lbm_is_channel(lbm_value x) {
  return (lbm_type_of(x) == LBM_TYPE_CHANNEL &&
          lbm_cdr(x) == ENC_SYM_CHANNEL_TYPE);
}
static inline bool lbm_is_char(lbm_value x) {
  return (lbm_type_of(x) == LBM_TYPE_CHAR);
}

static inline bool lbm_is_special(lbm_value symrep) {
  return (lbm_is_symbol(symrep) &&
          (lbm_dec_sym(symrep) < SPECIAL_SYMBOLS_END));
}

static inline bool lbm_is_closure(lbm_value exp) {
  return ((lbm_is_cons(exp)) && (lbm_car(exp) == ENC_SYM_CLOSURE));
}

static inline bool lbm_is_continuation(lbm_value exp) {
  return ((lbm_type_of(exp) == LBM_TYPE_CONS) && (lbm_car(exp) == ENC_SYM_CONT));
}

static inline bool lbm_is_macro(lbm_value exp) {
  return (lbm_is_cons(exp) && (lbm_car(exp) == ENC_SYM_MACRO));
}

static inline bool lbm_is_match_binder(lbm_value exp) {
  return (lbm_is_cons(exp) && (lbm_car(exp) == ENC_SYM_MATCH_ANY));
}

static inline bool lbm_is_comma_qualified_symbol(lbm_value exp) {
  return (lbm_is_cons(exp) &&
          (lbm_car(exp) == ENC_SYM_COMMA) &&
          (lbm_is_symbol(lbm_cadr(exp))));
}

static inline bool lbm_is_symbol_true(lbm_value exp) {
  return (exp == ENC_SYM_TRUE);
}

static inline bool lbm_is_symbol_eval(lbm_value exp) {
  return (exp == ENC_SYM_EVAL);
}

static inline bool lbm_is_symbol_merror(lbm_value exp) {
  return (exp == ENC_SYM_MERROR);
}

static inline bool lbm_is_list(lbm_value x) {
  return (lbm_is_cons(x) || lbm_is_symbol_nil(x));
}

static inline bool lbm_is_list_rw(lbm_value x) {
  return (lbm_is_cons_rw(x) || lbm_is_symbol_nil(x));
}

static inline bool lbm_is_quoted_list(lbm_value x) {
  return (lbm_is_cons(x) &&
          (lbm_car(x) == ENC_SYM_QUOTE) &&
          lbm_is_cons(lbm_cdr(x)) &&
          lbm_is_cons(lbm_cadr(x)));
}

#ifndef LBM64
#define ERROR_SYMBOL_MASK 0xFFFFFF0F
#else
#define ERROR_SYMBOL_MASK 0xFFFFFFFFFFFFF0FF
#endif

// all error signaling symbols are in the range 0x20 - 0x2F
// encoded that is 0x200 - 0x2F0 on 32bit and
//                 0x2000 - 0x2F00 on 64bit
static inline bool lbm_is_error(lbm_value v){
#ifndef LBM64
  return (v & ERROR_SYMBOL_MASK) == 0x200;
#else
  return (v & ERROR_SYMBOL_MASK) == 0x2000;
#endif
}

// ref_cell: returns a reference to the cell addressed by bits 3 - 26
//           Assumes user has checked that is_ptr was set
static inline lbm_cons_t* lbm_ref_cell(lbm_value addr) {
  return &lbm_dec_heap(addr)[lbm_dec_ptr(addr)];
  //return &lbm_heap_state.heap[lbm_dec_ptr(addr)];
}

/** The bytecode object x refers to. x must be a bytecode object. */
static inline lbm_bc_t *lbm_dec_bytecode(lbm_value x) {
  return (lbm_bc_t*)lbm_ref_cell(x)->car;
}

/** Number of instruction bytes of a bytecode object, from the chunk header. */
static inline lbm_uint lbm_bc_code_len(const lbm_bc_t *bc) {
  const uint8_t *h = bc->code - LBM_BC_HDR_SIZE;
  return (lbm_uint)h[LBM_BC_HDR_CODE_LEN] | ((lbm_uint)h[LBM_BC_HDR_CODE_LEN + 1] << 8);
}

/** Update the value stored in the car field of a heap cell.
 *
 * \param c Value referring to a heap cell.
 * \param v Value to replace the car field with.
 * \return 1 on success and 0 if the c value does not refer to a heap cell.
 */
static inline int lbm_set_car(lbm_value c, lbm_value v) {
  int r = 0;

  if (lbm_is_cons_rw(c)) {
    lbm_cons_t *cell = lbm_ref_cell(c);
    cell->car = v;
    r = 1;
  }
  return r;
}

/** Update the value stored in the cdr field of a heap cell.
 *
 * \param c Value referring to a heap cell.
 * \param v Value to replace the cdr field with.
 * \return 1 on success and 0 if the c value does not refer to a heap cell.
 */
static inline int lbm_set_cdr(lbm_value c, lbm_value v) {
  int r = 0;
  if (lbm_is_cons_rw(c)){
    lbm_cons_t *cell = lbm_ref_cell(c);
    cell->cdr = v;
    r = 1;
  }
  return r;
}

/** Update the value stored in the car and cdr fields of a heap cell.
 *
 * \param c Value referring to a heap cell.
 * \param car_val Value to replace the car field with.
 * \param cdr_val Value to replace the cdr field with.
 * \return 1 on success and 0 if the c value does not refer to a heap cell.
 */
static inline int lbm_set_car_and_cdr(lbm_value c, lbm_value car_val, lbm_value cdr_val) {
  int r = 0;
  if (lbm_is_cons_rw(c)) {
    lbm_cons_t *cell = lbm_ref_cell(c);
    cell->car = car_val;
    cell->cdr = cdr_val;
    r = 1;
  }
  return r;
}

#define TRAV_FUN_SUBTREE_DONE 0
#define TRAV_FUN_SUBTREE_CONTINUE 1
#define TRAV_FUN_SUBTREE_PROCEED 2

typedef int (*trav_fun)(lbm_value, bool, void*);

/**
 * \param f pointer to function to execute at each node in tree.
 * \param v Tree to traverses.
 * \param arg Extra argument to pass to f when applied.
 */
void lbm_ptr_rev_trav(trav_fun f, lbm_value v, void* arg);

// lbm_uint a = lbm_heaps[0];
// lbm_uint b = lbm_heaps[1];
// lbm_uint i = (addr & LBM_PTR_TO_CONSTANT_BIT) >> LBM_PTR_TO_CONSTANT_SHIFT) - 1;
// lbm_uint h = (a & i) | (b & ~i);

#ifdef LBM64
#define lbm_dec_as_int lbm_dec_as_i64
#define lbm_dec_as_uint lbm_dec_as_u64
#else
#define lbm_dec_as_int lbm_dec_as_i32
#define lbm_dec_as_uint lbm_dec_as_u32
#endif

#ifdef __cplusplus
}
#endif
#endif
