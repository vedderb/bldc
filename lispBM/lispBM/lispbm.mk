first_rule: all

LISPBM_UTILS_SRC = $(LISPBM)/utils/buffer.c \
                   $(LISPBM)/utils/crypto.c \
                   $(LISPBM)/utils/ecc.c \
                   $(LISPBM)/utils/luamatch.c \
                   $(LISPBM)/utils/tinygfx.c \
                   $(LISPBM)/utils/tjpgd.c \
                   $(LISPBM)/utils/tiny3d.c

LISPBM_UTILS_H = $(LISPBM)/utils/buffer.h \
                 $(LISPBM)/utils/crypto.h \
                 $(LISPBM)/utils/ecc.h \
                 $(LISPBM)/utils/luamatch.h \
                 $(LISPBM)/utils/tinygfx.h \
                 $(LISPBM)/utils/tinygfx_fonts.h \
                 $(LISPBM)/utils/tjpgd.h \
                 $(LISPBM)/utils/tjpgdcnf.h \
                 $(LISPBM)/utils/cos_table.h \
                 $(LISPBM)/utils/tiny3d.h

LISPBM_SRC = $(LISPBM)/src/env.c \
             $(LISPBM)/src/fundamental.c \
             $(LISPBM)/src/heap.c \
             $(LISPBM)/src/lbm_memory.c \
             $(LISPBM)/src/print.c \
             $(LISPBM)/src/stack.c \
             $(LISPBM)/src/symrepr.c \
             $(LISPBM)/src/tokpar.c \
             $(LISPBM)/src/extensions.c \
             $(LISPBM)/src/lispbm.c \
             $(LISPBM)/src/eval_cps.c \
             $(LISPBM)/src/eval_bc.c \
             $(LISPBM)/src/lbm_c_interop.c \
             $(LISPBM)/src/lbm_custom_type.c \
             $(LISPBM)/src/lbm_channel.c \
             $(LISPBM)/src/lbm_flat_value.c\
             $(LISPBM)/src/lbm_prof.c\
             $(LISPBM)/src/lbm_defrag_mem.c\
             $(LISPBM)/src/lbm_image.c\
             $(LISPBM)/src/extensions/array_extensions.c \
             $(LISPBM)/src/extensions/string_extensions.c \
             $(LISPBM)/src/extensions/math_extensions.c \
             $(LISPBM)/src/extensions/runtime_extensions.c \
             $(LISPBM)/src/extensions/random_extensions.c \
             $(LISPBM)/src/extensions/set_extensions.c \
             $(LISPBM)/src/extensions/display_extensions.c \
             $(LISPBM)/src/extensions/tiny3d_extensions.c \
             $(LISPBM)/src/extensions/mutex_extensions.c \
             $(LISPBM)/src/extensions/lbm_dyn_lib.c \
             $(LISPBM)/src/extensions/ttf_extensions.c \
             $(LISPBM)/src/extensions/ttf_backend.c \
             $(LISPBM)/src/extensions/schrift.c \
             $(LISPBM)/src/extensions/dsp_extensions.c \
             $(LISPBM)/src/extensions/crypto_extensions.c \
             $(LISPBM)/src/extensions/ecc_extensions.c \
             $(LISPBM)/src/extensions/pattern_extensions.c \
             $(LISPBM)/src/extensions/tinyml_extensions.c \
	     $(LISPBM_UTILS_SRC)

LISPBM_H = $(LISPBM)/include/env.h \
           $(LISPBM)/include/eval_cps.h \
           $(LISPBM)/include/eval_cps_internal.h \
           $(LISPBM)/include/eval_bc.h \
           $(LISPBM)/include/lbm_bc_format.h \
           $(LISPBM)/include/extensions.h \
           $(LISPBM)/include/fundamental.h \
           $(LISPBM)/include/heap.h \
           $(LISPBM)/include/lbm_channel.h \
           $(LISPBM)/include/lbm_c_interop.h \
           $(LISPBM)/include/lbm_constants.h \
           $(LISPBM)/include/lbm_custom_type.h \
           $(LISPBM)/include/lbm_defines.h \
           $(LISPBM)/include/lbm_defrag_mem.h \
           $(LISPBM)/include/lbm_flat_value.h \
           $(LISPBM)/include/lbm_llama_ascii.h \
           $(LISPBM)/include/lbm_memory.h \
           $(LISPBM)/include/lbm_prof.h \
           $(LISPBM)/include/lbm_types.h \
           $(LISPBM)/include/lbm_utils.h \
           $(LISPBM)/include/lbm_version.h \
           $(LISPBM)/include/lbm_image.h \
           $(LISPBM)/include/lispbm.h \
           $(LISPBM)/include/print.h \
           $(LISPBM)/include/stack.h \
           $(LISPBM)/include/symrepr.h \
           $(LISPBM)/include/tokpar.h \
           $(LISPBM)/utils/buffer.h \
           $(LISPBM)/include/extensions/array_extensions.h \
           $(LISPBM)/include/extensions/display_extensions.h \
           $(LISPBM)/include/extensions/tiny3d_extensions.h \
           $(LISPBM)/include/extensions/lbm_dyn_lib.h \
           $(LISPBM)/include/extensions/math_extensions.h \
           $(LISPBM)/include/extensions/random_extensions.h \
           $(LISPBM)/include/extensions/runtime_extensions.h \
           $(LISPBM)/include/extensions/set_extensions.h \
           $(LISPBM)/include/extensions/string_extensions.h \
           $(LISPBM)/include/extensions/ttf_extensions.h \
           $(LISPBM)/include/extensions/crypto_extensions.h \
           $(LISPBM)/include/extensions/ecc_extensions.h \
           $(LISPBM)/include/extensions/pattern_extensions.h \
           $(LISPBM)/include/extensions/tinyml_extensions.h \
	   $(LISPBM_UTILS_H)

## On-device bytecode compiler (LBM_USE_BC_COMPILER, needs LBM_USE_BYTECODE).
## Add these to the build only when the feature is used.
LISPBM_BC_COMPILER_SRC = $(LISPBM)/utils/lbmc/lbmc.c \
                         $(LISPBM)/utils/lbmc/lbmc_builtins.c \
                         $(LISPBM)/utils/lbmc/lbmc_number.c \
                         $(LISPBM)/utils/lbmc/lbmc_peephole.c \
                         $(LISPBM)/utils/lbmc/lbmc_rules.c \
                         $(LISPBM)/utils/lbmc/lbmc_disasm.c \
                         $(LISPBM)/src/extensions/bc_compile_extensions.c

## Small on-device compiler for a subset (LBM_USE_BC_LITE, needs LBM_USE_BYTECODE).
LISPBM_BC_LITE_SRC = $(LISPBM)/src/extensions/bc_lite_extensions.c

LISPBM_INC = -I$(LISPBM)/utils/lbmc \
             -I$(LISPBM)/include \
             -I$(LISPBM)/include/extensions \
             -I$(LISPBM)/src \
             -I$(LISPBM)/utils

LISPBM_FLAGS = -lm
LISPBM_DEPS  =
