# When the hardware switches itself off. Runs hwconf/shutdown.c on the computer with a
# simulated button and time: make run
ROOT := ../..
SIM := ../foc_sim
CHIBIOS := $(ROOT)/ChibiOS_3.0.5

CFLAGS := -O1 -g -std=gnu99 -D_GNU_SOURCE -DSTM32F407xx -DUSE_STDPERIPH_DRIVER
CFLAGS += -include $(SIM)/host/target.h
CFLAGS += $(addprefix -I, $(SIM)/host $(SIM) $(ROOT) $(addprefix $(ROOT)/, hwconf hwconf/vesc/pronto hwconf/vesc/classic \
	hwconf/trampa/60_75 hwconf/other motor util driver encoder comm applications imu) \
	$(CHIBIOS)/os/ext/CMSIS/ST $(CHIBIOS)/ext/stdperiph_stm32f4/inc)
CFLAGS += -fsingle-precision-constant -w

# A normally open button, one that has its own thread, other hardware with a button, and
# other hardware that always reads the button as pressed
BOARDS := pronto classic 60_75 unity

.PHONY: run clean

run: $(addprefix test_, $(BOARDS))
	@for board in $(BOARDS); do ./test_$$board || exit 1; done

test_%: main.c $(ROOT)/hwconf/shutdown.c Makefile
	$(CC) $(CFLAGS) -DHW_HEADER='"hw_$*.h"' -DHW_SOURCE='"hw_$*.c"' main.c -lm -o $@

clean:
	rm -f $(addprefix test_, $(BOARDS))
