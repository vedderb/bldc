# make              builds the simulator for the boards of the tests in ../../build/foc_sim
# make maxim_150    builds it for this board of boards.csv, and make boards for all of them
# make test         runs all tests on all motors, and stops when one fails that is not in failures/
# make failures     writes these files again
# make calibration  measures the motors again with the Saturation Detection package, see README.md
BOARDS := pronto duet_xs60

# Boards of boards.csv as <name>=<header>
HEADERS := $(shell awk -F "[ ,]+" '!/^\#/ && $$1 != "board" {print $$1 "=" $$2}' boards.csv)
ALL_BOARDS := $(foreach header,$(HEADERS),$(firstword $(subst =, ,$(header))))
header = $(patsubst $(1)=%,%,$(filter $(1)=%,$(HEADERS)))

ROOT := ../..
OUT := $(ROOT)/build/foc_sim
PKG := $(ROOT)/../vesc_pkg

CHIBIOS := $(ROOT)/ChibiOS_3.0.5
STDPERIPH := $(CHIBIOS)/ext/stdperiph_stm32f4
FIRMWARE := $(addprefix $(ROOT)/, motor/mcpwm_foc.c motor/foc_math.c motor/foc_1dof.c motor/foc_flux.c motor/foc_temp.c motor/battery.c \
	motor/hfi_foc.c motor/hfi_saturation.c motor/foc_raw.c motor/mc_interface.c motor/mcpwm_dc.c \
	util/utils_math.c util/utils_sys.c util/crc.c util/digital_filter.c util/worker.c comm/buffer.c \
	confgenerator.c conf_general.c) \
	$(addprefix $(STDPERIPH)/src/stm32f4xx_, tim.c adc.c dma.c rcc.c flash.c)
SIM := main.c tests.c calibrate.c config.c table.c sim.c board.c motor.c bridge.c rtos.c firmware.c
OBJ := $(notdir $(FIRMWARE:.c=.o)) $(SIM:.c=.o)
VPATH := $(sort $(dir $(FIRMWARE)))

CFLAGS := -O2 -g -std=gnu99 -ffp-contract=off -fno-math-errno -ffunction-sections -fdata-sections -MMD -MP
CFLAGS += -D_GNU_SOURCE -DSTM32F407xx -DUSE_STDPERIPH_DRIVER -DSIM_DIR='"$(CURDIR)"'
CFLAGS += -DGIT_BRANCH_NAME='""' -DGIT_COMMIT_HASH='""' -DARM_GCC_VERSION='""'
CFLAGS += -include host/target.h $(addprefix -I, host . $(OUT) $(ROOT) $(addprefix $(ROOT)/, hwconf motor util driver \
	encoder comm applications imu) $(CHIBIOS)/os/ext/CMSIS/ST $(STDPERIPH)/inc)

# The firmware has its constants in single precision, and casts of addresses to 32 bits
FW_CFLAGS := -w -fsingle-precision-constant
ifneq ($(findstring clang,$(shell $(CC) --version)),)
FW_CFLAGS := -w -cl-single-precision-constant
endif

LDFLAGS := -Wl,--gc-sections
ifeq ($(shell uname),Darwin)
LDFLAGS := -Wl,-dead_strip
endif

.PHONY: all boards test failures calibration $(ALL_BOARDS)

all: $(BOARDS)
boards: $(ALL_BOARDS)
$(ALL_BOARDS): %: $(OUT)/foc_sim_%

test: all
	@for board in $(BOARDS); do \
		$(OUT)/foc_sim_$$board all > $(OUT)/$$board.txt; result=$$?; \
		grep -vE '(ok|, known)$$' $(OUT)/$$board.txt; [ $$result = 0 ] || exit 1; \
	done

failures: all
	@mkdir -p failures
	@for board in $(BOARDS); do \
		$(OUT)/foc_sim_$$board all | sed -e '/ok$$/d; /ok, failed before$$/d; s/, known$$//; /^$$/,$$d' > $(OUT)/$$board.txt; \
		mv $(OUT)/$$board.txt failures/$$board.txt; \
	done

define board_rules
$(OUT)/$(1)/%.o: CFLAGS += -DBOARD='"$(1)"' -DHW_HEADER='"$(call header,$(1)).h"' -DHW_SOURCE='"$(call header,$(1)).c"'
$(addprefix $(OUT)/$(1)/, $(notdir $(FIRMWARE:.c=.o))): CFLAGS += $(FW_CFLAGS)
$(addprefix $(OUT)/$(1)/, $(SIM:.c=.o)): CFLAGS += -Wall -Wextra -Wno-missing-field-initializers
$(OUT)/$(1)/board.o: CFLAGS += -DBOARD_VALUES
# Replaced in sim.c
$(OUT)/$(1)/stm32f4xx_tim.o: CFLAGS += -DTIM_SelectOCxM=unused
$(OUT)/$(1)/config.o: $(OUT)/fields.h

$(OUT)/$(1)/%.o: %.c Makefile
	@mkdir -p $$(@D)
	$$(CC) $$(CFLAGS) -c $$< -o $$@

$(OUT)/foc_sim_$(1): $(addprefix $(OUT)/$(1)/, $(OBJ))
	$$(CC) $$^ -lm $$(LDFLAGS) -o $$@

-include $(addprefix $(OUT)/$(1)/, $(OBJ:.o=.d))
endef
$(foreach board,$(ALL_BOARDS),$(eval $(call board_rules,$(board))))

$(OUT)/fields.h: fields.awk $(ROOT)/datatypes.h
	@mkdir -p $(@D)
	awk -f $^ > $@

CAL_LIB := $(PKG)/sat_detect/cal_lib
MD := $(PKG)/c_libs/motor_detect
PACKAGE := package.c $(addprefix $(MD)/, hfi_calibration.c hfi_saturation.c foc_flux_calibration.c \
	sat_model.c lib_math.c) $(PKG)/c_libs/utils/utils.c

$(OUT)/package.so: $(PACKAGE) $(CAL_LIB)/code.c $(MD)/raw_drive.c
	@mkdir -p $(@D)
	$(CC) -shared -fPIC -O2 -std=gnu99 -ffp-contract=off -fno-math-errno $(FW_CFLAGS) -fvisibility=hidden \
		-I. -I$(CAL_LIB) -I$(MD) -I$(PKG)/c_libs $(PACKAGE) -o $@

calibration: all $(OUT)/package.so
	@mkdir -p calibration
	@for board in $(BOARDS); do \
		$(OUT)/foc_sim_$$board calibrate --package $(OUT)/package.so > $(OUT)/$$board.csv && \
		mv $(OUT)/$$board.csv calibration/$$board.csv || exit 1; \
	done
