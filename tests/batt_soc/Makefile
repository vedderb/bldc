BUILD_DIR ?= build/default
TARGET = $(BUILD_DIR)/test
LIBS = -lm -lpthread -std=gnu99
CC = gcc
CFLAGS = -O2 -g -pthread -Wall -Wextra -Wundef -Werror -std=gnu99 -I. -I../.. -I../../util -DNO_STM32
SOURCES = main.c ../../util/batt_esr.c ../../util/batt_ocv_collect.c ../../util/batt_ocv_learn.c ../../util/batt_soc.c ../../util/utils_math.c
HEADERS = ch.h ../../datatypes.h ../../util/batt_esr.h ../../util/batt_ocv_collect.h ../../util/batt_ocv_learn.h ../../util/batt_soc.h ../../util/utils_math.h
OBJECTS = $(addprefix $(BUILD_DIR)/,$(notdir $(SOURCES:.c=.o)))

.PHONY: default all clean run check

default: $(TARGET)
all: default

%.o: %.c $(HEADERS)
	$(CC) $(CFLAGS) -c $< -o $@

%.o: ../../util/%.c $(HEADERS)
	$(CC) $(CFLAGS) -c $< -o $@

.PRECIOUS: $(TARGET) $(OBJECTS)

$(TARGET): $(OBJECTS)
	$(CC) $(OBJECTS) -Wall $(LIBS) -o $@

clean:
	rm -f $(OBJECTS) $(TARGET)

run: $(TARGET)
	./$(TARGET)

check: run
