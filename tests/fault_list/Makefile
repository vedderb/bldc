# The fault list of the terminal. Builds the code in terminal.c for it on the computer: make run
ROOT := ../..
TERMINAL := $(ROOT)/terminal.c
CFLAGS := -O2 -g -std=gnu99 -Wall -Wextra

.PHONY: run clean

run: test
	./test

test: main.c list.inc command.inc Makefile
	$(CC) $(CFLAGS) $< -o $@

# The list and the functions that write and read it
list.inc: $(TERMINAL) Makefile
	sed -n -e '/^#ifndef FAULT_VEC_LEN/,/^#endif/p' -e '/^static volatile.* fault_/p' \
		-e '/^void terminal_add_fault_data/,/^}/p' -e '/^mc_fault_code terminal_get_first_fault/,/^}/p' $< > $@

# The faults command, up to the next one
command.inc: $(TERMINAL) Makefile
	sed -n '/strcmp(argv\[0\], "faults") == 0/,/^	} else if/{//d;p}' $< > $@

clean:
	rm -f test list.inc command.inc
