# The estimate of the battery charge. Runs motor/battery.c on the computer with a simulated
# battery: make run
ROOT := ../..
SIM := ../foc_sim
CHIBIOS := $(ROOT)/ChibiOS_3.0.5

CFLAGS := -O2 -g -std=gnu99 -D_GNU_SOURCE -DSTM32F407xx -DUSE_STDPERIPH_DRIVER
CFLAGS += -include $(SIM)/host/target.h
CFLAGS += $(addprefix -I, $(SIM)/host $(SIM) $(ROOT) $(addprefix $(ROOT)/, motor util driver encoder comm) \
	$(CHIBIOS)/os/ext/CMSIS/ST $(CHIBIOS)/ext/stdperiph_stm32f4/inc)
CFLAGS += -fsingle-precision-constant -w

.PHONY: run clean

run: test_battery
	@./test_battery

test_battery: main.c $(ROOT)/motor/battery.c $(ROOT)/motor/battery.h Makefile
	$(CC) $(CFLAGS) main.c $(ROOT)/motor/battery.c $(ROOT)/util/crc.c -lm -o $@

clean:
	rm -rf test_battery test_battery.dSYM
