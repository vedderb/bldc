CC ?= gcc
BUILD_DIR ?= build/default
CFLAGS = -O2 -g -Wall -Wextra -Wundef -Werror -std=gnu99 -I. -I../.. -I../../util -I../batt_soc -DNO_STM32
LIBS = -lm -std=gnu99

SOURCES = \
	main.c \
	../../util/batt_esr.c \
	../../util/batt_ocv_learn.c \
	../../util/batt_soc.c \
	../../util/utils_math.c

HEADERS = \
	../batt_soc/ch.h \
	../../datatypes.h \
	../../util/batt_esr.h \
	../../util/batt_ocv_learn.h \
	../../util/batt_soc.h \
	../../util/utils_math.h

OBJECTS = $(addprefix $(BUILD_DIR)/,$(notdir $(SOURCES:.c=.o)))
TARGET = $(BUILD_DIR)/replay

.PHONY: default all run check sanitize clean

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

run: $(TARGET)
	./$(TARGET)

check: run

sanitize:
	$(MAKE) BUILD_DIR=build/sanitize \
		CFLAGS="$(CFLAGS) -fsanitize=address,undefined -fno-omit-frame-pointer" \
		LIBS="$(LIBS) -fsanitize=address,undefined" \
		check

clean:
	rm -rf build $(notdir $(SOURCES:.c=.o)) replay
