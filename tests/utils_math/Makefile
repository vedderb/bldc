# Angles and vectors at and outside their limits, with util/utils_math on the computer: make run
ROOT := ../..

CFLAGS := -O2 -g -std=gnu99 -Wall -Wextra -fsingle-precision-constant -DNO_STM32 -I$(ROOT)/util

.PHONY: run clean

run: test
	./test

test: main.c $(ROOT)/util/utils_math.c $(ROOT)/util/utils_math.h Makefile
	$(CC) $(CFLAGS) main.c $(ROOT)/util/utils_math.c -lm -o $@

clean:
	rm -f test
