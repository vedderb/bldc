# When encoders stop the motor with a fault. Runs the encoder drivers of the firmware on the
# computer with simulated replies from the encoder: make run
ROOT := ../..
SIM := ../foc_sim
CHIBIOS := $(ROOT)/ChibiOS_3.0.5
FIRMWARE := $(addprefix $(ROOT)/encoder/, encoder.c enc_as504x.c enc_mt6816.c)

CFLAGS := -O1 -g -std=gnu99 -D_GNU_SOURCE -DSTM32F407xx -DUSE_STDPERIPH_DRIVER
CFLAGS += -DHW_HEADER='"hw_pronto.h"' -DHW_SOURCE='"hw_pronto.c"' -include $(SIM)/host/target.h
CFLAGS += $(addprefix -I, $(SIM)/host $(SIM) $(ROOT) $(addprefix $(ROOT)/, hwconf hwconf/vesc/pronto motor util driver \
	encoder comm applications imu) $(CHIBIOS)/os/ext/CMSIS/ST $(CHIBIOS)/ext/stdperiph_stm32f4/inc)
CFLAGS += -fsingle-precision-constant -ffunction-sections -fdata-sections -fno-pie -w

# The test never gets to the parts of the firmware that are missing here
LDFLAGS := -no-pie -Wl,--gc-sections -Wl,--unresolved-symbols=ignore-all

.PHONY: run clean

run: test
	./test

test: main.c $(FIRMWARE) Makefile
	$(CC) $(CFLAGS) main.c $(FIRMWARE) -lm $(LDFLAGS) -o $@

clean:
	rm -f test
