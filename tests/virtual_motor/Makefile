TARGET = test
LIBS = -lm
CC = gcc

TOP = ../..
CFLAGS = -O2 -g -Wall -Wextra -std=gnu99 -fsingle-precision-constant -DNO_STM32 -I.
# The firmware headers are only needed to exist, main.c defines their include guards
CFLAGS += -I$(TOP) -I$(TOP)/comm -I$(TOP)/motor -I$(TOP)/util -I$(TOP)/encoder

# virtual_motor.c is included by main.c
SOURCES = main.c $(TOP)/util/utils_math.c

.PHONY: default all clean run

default: $(TARGET)
all: default

$(TARGET): $(SOURCES) $(TOP)/motor/virtual_motor.c ch.h
	$(CC) $(CFLAGS) $(SOURCES) $(LIBS) -o $@

clean:
	rm -f $(TARGET)

run: $(TARGET)
	./$(TARGET)
