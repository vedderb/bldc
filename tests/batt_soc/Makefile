BUILD_DIR ?= build/default
TARGET = $(BUILD_DIR)/test
LIBS = -lm -lpthread -std=gnu99
CC = gcc
CFLAGS = -O2 -g -pthread -Wall -Wextra -Wundef -Werror -std=gnu99 -I. -I../.. -I../../util -DNO_STM32
SOURCES = main.c ../../util/batt_esr.c ../../util/batt_ocv_collect.c ../../util/batt_ocv_ee.c ../../util/batt_ocv_learn.c ../../util/batt_soc.c ../../util/crc.c ../../util/utils_math.c
HEADERS = ch.h ../../datatypes.h ../../util/batt_esr.h ../../util/batt_ocv_collect.h ../../util/batt_ocv_ee.h ../../util/batt_ocv_learn.h ../../util/batt_soc.h ../../util/crc.h ../../util/utils_math.h
OBJECTS = $(addprefix $(BUILD_DIR)/,$(notdir $(SOURCES:.c=.o)))

.PHONY: default all clean run check sanitize tsan

default: $(TARGET)
all: default

$(BUILD_DIR):
	mkdir -p $@

$(BUILD_DIR)/%.o: %.c $(HEADERS) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -c $< -o $@

$(BUILD_DIR)/%.o: ../../util/%.c $(HEADERS) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -c $< -o $@

.PRECIOUS: $(TARGET) $(OBJECTS)

$(TARGET): $(OBJECTS) | $(BUILD_DIR)
	$(CC) $(OBJECTS) -Wall $(LIBS) -o $@

clean:
	rm -rf build $(BUILD_DIR) $(notdir $(SOURCES:.c=.o)) test

run: $(TARGET)
	./$(TARGET)

check: run

sanitize:
	$(MAKE) BUILD_DIR=build/sanitize CFLAGS="$(CFLAGS) -fsanitize=address,undefined -fno-omit-frame-pointer" LIBS="$(LIBS) -fsanitize=address,undefined" check

tsan:
	$(MAKE) BUILD_DIR=build/tsan CFLAGS="$(CFLAGS) -fsanitize=thread -fno-omit-frame-pointer" LIBS="$(LIBS) -fsanitize=thread" check
