##############################################################################
# Build global options
# NOTE: Can be overridden externally.
#

USE_LISPBM ?= 1

# Compiler options here.
ifeq ($(USE_OPT),)
  USE_OPT = -O2 -fno-math-errno -ggdb -fomit-frame-pointer -falign-functions=16 -std=gnu99 -D_GNU_SOURCE
  USE_OPT += -DBOARD_OTG_NOVBUSSENS $(build_args)
  USE_OPT += -DLBM_USE_DYN_FUNS -DLBM_USE_DYN_MACROS -DLBM_USE_DYN_LOOPS -DLBM_USE_TIME_QUOTA
  USE_OPT += -DLBM_USE_ERROR_LINENO -DLBM_USE_MACRO_REST_ARGS -DLBM_USE_BYTECODE
#  USE_OPT += -DUSE_GC_PTR_REV
  USE_OPT += -fsingle-precision-constant -Wdouble-promotion -specs=nosys.specs
  # The default "stc" block reordering scatters hot code paths, causing costly
  # flash fetches, measurably slowing down the FOC interrupt.
  USE_OPT += -freorder-blocks-algorithm=simple
endif

# C specific options here (added to USE_OPT).
ifeq ($(USE_COPT),)
  USE_COPT =
endif

# C++ specific options here (added to USE_OPT).
ifeq ($(USE_CPPOPT),)
  USE_CPPOPT = -fno-rtti
endif

# Enable this if you want the linker to remove unused code and data
ifeq ($(USE_LINK_GC),)
  USE_LINK_GC = yes
endif

# Linker extra options here.
ifeq ($(USE_LDOPT),)
  USE_LDOPT = --print-memory-usage
endif

# Enable this if you want link time optimizations (LTO)
ifeq ($(USE_LTO),)
  USE_LTO = no
endif

# If enabled, this option allows to compile the application in THUMB mode.
ifeq ($(USE_THUMB),)
  USE_THUMB = yes
endif

# Enable this if you want to see the full log while compiling.
ifeq ($(USE_VERBOSE_COMPILE),)
  USE_VERBOSE_COMPILE = no
endif

# If enabled, this option makes the build process faster by not compiling
# modules not used in the current configuration.
ifeq ($(USE_SMART_BUILD),)
  USE_SMART_BUILD = yes
endif

#
# Build global options
##############################################################################

##############################################################################
# Architecture or project specific options
#

# Stack size to be allocated to the Cortex-M process stack. This stack is
# the stack used by the main() thread.
ifeq ($(USE_PROCESS_STACKSIZE),)
  USE_PROCESS_STACKSIZE = 0x800
endif

# Stack size to the allocated to the Cortex-M main/exceptions stack. This
# stack is used for processing interrupts and exceptions.
ifeq ($(USE_EXCEPTIONS_STACKSIZE),)
  USE_EXCEPTIONS_STACKSIZE = 0x800
endif

# Enables the use of FPU on Cortex-M4 (no, softfp, hard).
ifeq ($(USE_FPU),)
  USE_FPU = hard
endif

# Enable this if you really want to use the STM FWLib.
ifeq ($(USE_FWLIB),)
  USE_FWLIB = yes
endif

#
# Architecture or project specific options
##############################################################################

##############################################################################
# Project, sources and paths
#

# Imported source files and paths
CHIBIOS = ChibiOS_3.0.5
# Startup files
include $(CHIBIOS)/os/common/ports/ARMCMx/compilers/GCC/mk/startup_stm32f4xx.mk
# HAL-OSAL files
include $(CHIBIOS)/os/hal/hal.mk
include $(CHIBIOS)/os/hal/ports/STM32/STM32F4xx/platform.mk
include $(CHIBIOS)/os/hal/osal/rt/osal.mk
# RTOS files
include $(CHIBIOS)/os/rt/rt.mk
include $(CHIBIOS)/os/rt/ports/ARMCMx/compilers/GCC/mk/port_v7m.mk
# Other files
include hwconf/hwconf.mk
include applications/applications.mk
include libcanard/canard.mk
include imu/imu.mk
include encoder/encoder.mk

ifeq ($(USE_LISPBM),1)
  include lispBM/lispbm.mk
  USE_OPT += -DUSE_LISPBM
endif

# Define linker script file here
LDSCRIPT= ld_eeprom_emu.ld

# C sources that can be compiled in ARM or THUMB mode depending on the global
# setting.
CSRC = $(STARTUPSRC) \
       $(KERNSRC) \
       $(PORTSRC) \
       $(OSALSRC) \
       $(HALSRC) \
       $(PLATFORMSRC) \
       $(CHIBIOS)/os/hal/lib/streams/chprintf.c \
       $(CHIBIOS)/os/various/syscalls.c \
       main.c \
       irq_handlers.c \
       terminal.c \
       conf_general.c \
       timeout.c \
       flash_helper.c \
       confgenerator.c \
       bms.c \
       events.c \
       $(HWSRC) \
       $(APPSRC) \
       $(CANARDSRC) \
       $(IMUSRC) \
       qmlui/qmlui.c \
       $(ENCSRC) \
       conf_custom.c

ifeq ($(USE_LISPBM),1)
  CSRC += $(LISPBMSRC)
endif

# C++ sources that can be compiled in ARM or THUMB mode depending on the global
# setting.
CPPSRC =

# C sources to be compiled in ARM mode regardless of the global setting.
# NOTE: Mixing ARM and THUMB mode enables the -mthumb-interwork compiler
#       option that results in lower performance and larger code size.
ACSRC =

# C++ sources to be compiled in ARM mode regardless of the global setting.
# NOTE: Mixing ARM and THUMB mode enables the -mthumb-interwork compiler
#       option that results in lower performance and larger code size.
ACPPSRC =

# C sources to be compiled in THUMB mode regardless of the global setting.
# NOTE: Mixing ARM and THUMB mode enables the -mthumb-interwork compiler
#       option that results in lower performance and larger code size.
TCSRC =

# C sources to be compiled in THUMB mode regardless of the global setting.
# NOTE: Mixing ARM and THUMB mode enables the -mthumb-interwork compiler
#       option that results in lower performance and larger code size.
TCPPSRC =

# List ASM source files here
ASMSRC = $(STARTUPASM) $(PORTASM) $(OSALASM)

INCDIR = $(STARTUPINC) $(KERNINC) $(PORTINC) $(OSALINC) \
         $(HALINC) $(PLATFORMINC) \
         $(CHIBIOS)/os/various \
         $(CHIBIOS)/os/hal/lib/streams \
         $(HWINC) \
         $(APPINC) \
         $(CANARDINC) \
         $(IMUINC) \
         qmlui \
         qmlui/hw \
         qmlui/app \
         $(ENCINC)

include comm/comm.mk
include motor/motor.mk
include util/util.mk
include driver/driver.mk

ifeq ($(USE_LISPBM),1)
  INCDIR += $(LISPBMINC)
endif

# Build flags of the motor control. The objects of the FOC interrupt use section anchors to
# share address loads. Everything else outside LispBM is built for size, which LC-HFI needs to
# fit in flash. Sources added after this point keep the global flags.
FOC_LISP_OBJS = $(notdir $(LISPBMSRC:.c=.o))
FOC_FAST_OBJS = mcpwm_foc.o foc_math.o foc_1dof.o mc_interface.o foc_flux.o hfi_foc.o hfi_saturation.o \
	irq_handlers.o stm32_dma.o ledpwm.o timer.o enc_abi.o enc_sincos.o
FOC_SIZE_OBJS = $(filter-out $(FOC_FAST_OBJS) $(FOC_LISP_OBJS),$(notdir $(CSRC:.c=.o)))
$(addprefix $(BUILDDIR)/obj/,$(FOC_FAST_OBJS)): COPT += -fno-data-sections
$(addprefix $(BUILDDIR)/obj/,$(FOC_SIZE_OBJS)): COPT += -Os -fno-align-functions -freorder-blocks-algorithm=stc -fno-data-sections \
	-fno-if-conversion -fno-move-loop-invariants -fno-tree-dominator-opts -fno-schedule-insns2
# Legacy HFI needs only the fundamental sine and cosine tables.
$(BUILDDIR)/obj/utils_math.o: COPT += -fdata-sections
# A controller without USB drops the buffers and the thread of its serial port.
$(addprefix $(BUILDDIR)/obj/,comm_usb.o comm_usb_serial.o): COPT += -fdata-sections
ifneq ($(USE_LDOPT),)
USE_LDOPT := $(USE_LDOPT),--sort-section=alignment
else
USE_LDOPT := --sort-section=alignment
endif

ifdef app_custom_mkfile
include $(app_custom_mkfile)
endif

#
# Project, sources and paths
##############################################################################

##############################################################################
# Compiler settings
#

MCU  = cortex-m4

TRGT = $(TCHAIN_PREFIX)
#TRGT = /home/benjamin/Dokument/arm-gnu-toolchain-14.3.rel1-x86_64-arm-none-eabi/bin/arm-none-eabi-
CC   = $(TRGT)gcc
CPPC = $(TRGT)g++
# Enable loading with g++ only if you need C++ runtime support.
# NOTE: You can use C++ even without C++ support if you are careful. C++
#       runtime support makes code size explode.
LD   = $(TRGT)gcc
#LD   = $(TRGT)g++
CP   = $(TRGT)objcopy
AS   = $(TRGT)gcc -x assembler-with-cpp
AR   = $(TRGT)ar
OD   = $(TRGT)objdump
SZ   = $(TRGT)size
HEX  = $(CP) -O ihex
BIN  = $(CP) -O binary

# ARM-specific options here
AOPT =

# THUMB-specific options here
TOPT = -mthumb -DTHUMB

# Define C warning options here
CWARN = -Wall -Wextra -Wundef -Wstrict-prototypes -Wshadow

# Define C++ warning options here
CPPWARN = -Wall -Wextra -Wundef

#
# Compiler settings
##############################################################################

##############################################################################
# Start of user section
#

# List all user C define here, like -D_DEBUG=1
UDEFS =

# Define ASM defines here
UADEFS =

# List all user directories here
UINCDIR =

# List the user directory to look for the libraries here
ULIBDIR =

# List all user libraries here
ULIBS = -lm

#
# End of user defines
##############################################################################

ifeq ($(USE_FWLIB),yes)
  include $(CHIBIOS)/ext/stdperiph_stm32f4/stm32lib.mk
  CSRC += $(STM32SRC)
  INCDIR += $(STM32INC)
  USE_OPT += -DUSE_STDPERIPH_DRIVER
endif

RULESPATH = $(CHIBIOS)/os/common/ports/ARMCMx/compilers/GCC
include $(RULESPATH)/rules.mk

# No contraction to fused multiply-add in the motor control code. It is slower than a
# separate multiply and add on the Cortex-M4F, and a product that is used twice can not be
# shared.
# The LC-HFI estimator is tuned and tested without it.
$(addprefix $(OBJDIR)/,mcpwm_foc.o foc_math.o foc_1dof.o mc_interface.o enc_sincos.o foc_flux.o hfi_saturation.o \
	hfi_foc.o hfi_calibration.o foc_calibration.o foc_flux_calibration.o): COPT += -ffp-contract=off

build/$(PROJECT)/$(PROJECT).bin: build/$(PROJECT)/$(PROJECT).elf
	$(BIN) build/$(PROJECT)/$(PROJECT).elf build/$(PROJECT)/$(PROJECT).bin --gap-fill 0xFF
