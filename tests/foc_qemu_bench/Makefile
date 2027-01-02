# QEMU Cortex-M4F FOC ISR Benchmark & Profiler Makefile
ROOT_DIR := $(realpath ../..)
OUT_DIR  := $(ROOT_DIR)/build/foc_qemu_bench

# Linux and macOS. The toolchain is the one from make arm_sdk_install.
include $(ROOT_DIR)/make/system-id.mk

ifdef MACOS
  ARM_SDK_HOST   := darwin-arm64
  PLUGIN_EXT     := dylib
  PLUGIN_LDFLAGS := -dynamiclib -undefined dynamic_lookup
else ifdef LINUX
  ARM_SDK_HOST   := x86_64
  PLUGIN_EXT     := so
  PLUGIN_LDFLAGS := -shared
else
  $(error Only Linux and macOS are supported)
endif

ARM_SDK_DIR ?= $(ROOT_DIR)/tools/arm-gnu-toolchain-14.3.rel1-$(ARM_SDK_HOST)-arm-none-eabi
PREFIX      := $(ARM_SDK_DIR)/bin/arm-none-eabi-
CC          := $(PREFIX)gcc
NM          := $(PREFIX)nm
OBJDUMP     := $(PREFIX)objdump
SIZE        := $(PREFIX)size

# QEMU 9.0 or newer with plugin support. qemu-plugin.h is expected next to
# it (bin/ and include/), set QEMU_INC if it is somewhere else. Distribution
# packages are often older, so a local build in ../qemu next to this
# repository is preferred when it exists.
QEMU        ?= $(firstword $(wildcard $(ROOT_DIR)/../qemu/install/bin/qemu-system-arm) qemu-system-arm)
QEMU_INC    ?= $(abspath $(dir $(shell command -v $(QEMU)))../include)
HOST_CC     ?= cc
GLIB_CFLAGS := $(shell pkg-config --cflags glib-2.0)
GLIB_LIBS   := $(shell pkg-config --libs glib-2.0)

# Board variants:
#   pronto    -> Single motor, 3 phase shunts, phase filters (VESC Pronto)
#   duet_xs60 -> Dual motor, 3 low-side shunts, phase filters (VESC Duet XS60)
BOARD ?= pronto

ifeq ($(BOARD),pronto)
  HW_HEADER := $(ROOT_DIR)/hwconf/vesc/pronto/hw_pronto.h
  HW_SOURCE := $(ROOT_DIR)/hwconf/vesc/pronto/hw_pronto_core.c
  HW_INC    := $(ROOT_DIR)/hwconf/vesc/pronto
else ifeq ($(BOARD),duet_xs60)
  HW_HEADER := $(ROOT_DIR)/hwconf/vesc/duet_xs/hw_duet_xs60.h
  HW_SOURCE := $(ROOT_DIR)/hwconf/vesc/duet_xs/hw_duet_xs_core.c
  HW_INC    := $(ROOT_DIR)/hwconf/vesc/duet_xs
else
  $(error Unsupported BOARD=$(BOARD))
endif

BOARD_OUT := $(OUT_DIR)/$(BOARD)

# Exact compiler flags matching make/fw.mk + ChibiOS rules.mk
CFLAGS := -mcpu=cortex-m4 -mthumb -mno-thumb-interwork -DTHUMB -DTHUMB_PRESENT -DTHUMB_NO_INTERWORKING
CFLAGS += -mfloat-abi=hard -mfpu=fpv4-sp-d16 -fsingle-precision-constant -DCORTEX_USE_FPU=TRUE
CFLAGS += -O2 -fno-math-errno -ggdb -fomit-frame-pointer -falign-functions=16 -std=gnu99 -D_GNU_SOURCE
CFLAGS += -freorder-blocks-algorithm=simple -ffunction-sections -fdata-sections -fno-common
CFLAGS += -DUSE_STDPERIPH_DRIVER -DBOARD_OTG_NOVBUSSENS -specs=nosys.specs
CFLAGS += -DHW_HEADER=\"$(HW_HEADER)\" -DHW_SOURCE=\"$(HW_SOURCE)\" -DGIT_BRANCH_NAME=\"bench\" -DGIT_COMMIT_HASH=\"bench\" -DARM_GCC_VERSION=\"14.3.1\"
CFLAGS += -Wall -Wextra -Wno-unused-parameter -Wno-shadow -Wno-sign-compare -Wno-missing-field-initializers -MMD -MP

# Our include/ comes FIRST so stm32f4xx.h remaps TIM1/8/2/3/5 & GPIOA..E to SRAM
INCS := -I$(CURDIR)/include
INCS += -I$(ROOT_DIR)
INCS += -I$(ROOT_DIR)/hwconf -I$(HW_INC)
INCS += -I$(ROOT_DIR)/motor -I$(ROOT_DIR)/util -I$(ROOT_DIR)/driver -I$(ROOT_DIR)/encoder
INCS += -I$(ROOT_DIR)/comm -I$(ROOT_DIR)/applications -I$(ROOT_DIR)/imu
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/rt/include
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/rt/ports/ARMCMx
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/rt/ports/ARMCMx/compilers/GCC
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/common/ports/ARMCMx/devices/STM32F4xx
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/ext/CMSIS/include
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/ext/CMSIS/ST
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/include
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/osal/rt
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/STM32F4xx
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/GPIOv2
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/ADCv2
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/CANv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/DMAv2
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/EXTIv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/I2Cv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/OTGv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/SPIv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/TIMv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/USARTv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/RTCv2
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/SDIOv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/STM32/LLD/DACv1
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/ports/common/ARMCMx
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/os/hal/lib/streams
INCS += -I$(ROOT_DIR)/ChibiOS_3.0.5/ext/stdperiph_stm32f4/inc

LDFLAGS := -mcpu=cortex-m4 -mthumb -mno-thumb-interwork -mfloat-abi=hard -mfpu=fpv4-sp-d16
LDFLAGS += -nostartfiles -Wl,--gc-sections -T$(CURDIR)/bench.ld
LDFLAGS += -specs=nosys.specs --specs=nano.specs -u _printf_float -lm

SRCS := \
	$(CURDIR)/startup.c \
	$(CURDIR)/stubs.c \
	$(CURDIR)/bench_main.c \
	$(ROOT_DIR)/motor/mcpwm_foc.c \
	$(ROOT_DIR)/motor/foc_math.c \
	$(ROOT_DIR)/motor/foc_1dof.c \
	$(ROOT_DIR)/motor/foc_flux.c \
	$(ROOT_DIR)/motor/battery.c \
	$(ROOT_DIR)/motor/foc_temp.c \
	$(ROOT_DIR)/motor/foc_raw.c \
	$(ROOT_DIR)/motor/hfi_foc.c \
	$(ROOT_DIR)/motor/hfi_saturation.c \
	$(ROOT_DIR)/motor/mc_interface.c \
	$(ROOT_DIR)/util/utils_math.c \
	$(ROOT_DIR)/util/utils_sys.c \
	$(ROOT_DIR)/driver/ledpwm.c \
	$(ROOT_DIR)/driver/timer.c \
	$(ROOT_DIR)/timeout.c \
	$(ROOT_DIR)/encoder/encoder.c \
	$(ROOT_DIR)/encoder/enc_abi.c \
	$(ROOT_DIR)/encoder/enc_sincos.c \
	$(ROOT_DIR)/confgenerator.c

OBJS := $(addprefix $(BOARD_OUT)/obj/, $(notdir $(SRCS:.c=.o)))

VPATH := $(sort $(dir $(SRCS)))

PLUGIN := $(OUT_DIR)/prof_plugin.$(PLUGIN_EXT)
ELF    := $(BOARD_OUT)/bench_$(BOARD).elf
SYMS   := $(BOARD_OUT)/bench_$(BOARD).syms
JSON   := $(BOARD_OUT)/profile_$(BOARD).json
VERIFY := $(BOARD_OUT)/verify_$(BOARD).txt

.PHONY: all plugin run clean

all: $(PLUGIN) $(ELF) $(SYMS)

$(OUT_DIR) $(BOARD_OUT) $(BOARD_OUT)/obj:
	@mkdir -p $@

$(PLUGIN): prof_plugin.c | $(OUT_DIR)
	$(HOST_CC) -O2 -Wall -Wextra -fPIC $(PLUGIN_LDFLAGS) \
		-I$(QEMU_INC) $(GLIB_CFLAGS) prof_plugin.c $(GLIB_LIBS) -o $@

# The same files and options as in make/fw.mk
FOC_FAST_OBJS := mcpwm_foc.o foc_math.o foc_1dof.o mc_interface.o foc_flux.o hfi_foc.o hfi_saturation.o \
	ledpwm.o timer.o enc_abi.o enc_sincos.o
FOC_SIZE_OBJS := $(filter-out $(FOC_FAST_OBJS) startup.o stubs.o bench_main.o,$(notdir $(OBJS)))
$(addprefix $(BOARD_OUT)/obj/,$(FOC_FAST_OBJS)): CFLAGS += -fno-data-sections
$(addprefix $(BOARD_OUT)/obj/,$(FOC_SIZE_OBJS)): CFLAGS += -Os -fno-align-functions -freorder-blocks-algorithm=stc -fno-data-sections \
	-fno-if-conversion -fno-move-loop-invariants -fno-tree-dominator-opts -fno-schedule-insns2
$(BOARD_OUT)/obj/utils_math.o: CFLAGS += -fdata-sections
$(addprefix $(BOARD_OUT)/obj/,mcpwm_foc.o foc_math.o foc_1dof.o mc_interface.o enc_sincos.o foc_flux.o hfi_saturation.o \
	hfi_foc.o foc_temp.o): CFLAGS += -ffp-contract=off

$(BOARD_OUT)/obj/%.o: %.c | $(BOARD_OUT)/obj
	@$(CC) -c $(CFLAGS) $(INCS) $< -o $@

$(ELF): $(OBJS) bench.ld
	@$(CC) $(OBJS) $(LDFLAGS) -Wl,--wrap=hfi_sat_init -o $@
	@$(SIZE) $@

$(SYMS): $(ELF)
	@$(NM) -n --print-size $< > $@

run: all
	@$(QEMU) -M olimex-stm32-h405 -nographic -monitor none -serial none \
		-semihosting-config enable=on,target=native \
		-kernel $(ELF) \
		-plugin $(PLUGIN),syms=$(SYMS),out=$(JSON) > $(VERIFY) 2>&1
	@cat $(VERIFY)

DEPS := $(OBJS:.o=.d)
-include $(DEPS)

clean:
	rm -rf $(OUT_DIR)
