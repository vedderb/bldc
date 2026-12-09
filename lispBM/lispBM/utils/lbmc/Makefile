# lbmc: LispBM bytecode compiler library and command line tool.
#
# The library is pure C99 and includes only lbm_bc_format.h from the
# LispBM tree. Building it without any other LispBM sources checks that
# it stays independent of the runtime.

LISPBM ?= ../..

CC      ?= gcc
CFLAGS  += -std=c99 -pedantic -Wall -Wextra -Wshadow -Wconversion -O2 \
           -I$(LISPBM)/include -I.

LIB_SRC = lbmc.c lbmc_builtins.c lbmc_number.c lbmc_disasm.c lbmc_peephole.c lbmc_rules.c
LIB_OBJ = $(LIB_SRC:.c=.o)

all: liblbmc.a lbmc

liblbmc.a: $(LIB_OBJ)
	$(AR) rcs $@ $^

lbmc: tools/lbmc_cli.c liblbmc.a lbmc.h
	$(CC) $(CFLAGS) -o $@ tools/lbmc_cli.c liblbmc.a -lm

%.o: %.c lbmc.h lbmc_internal.h $(LISPBM)/include/lbm_bc_format.h
	$(CC) $(CFLAGS) -c -o $@ $<

# Regenerate the built-in name table from the LispBM sources.
builtins:
	python3 gen_builtins.py $(LISPBM) > lbmc_builtins.c

clean:
	rm -f $(LIB_OBJ) liblbmc.a lbmc

# Install the lbmc tool for the current user (override with
# make install PREFIX=/some/dir).
PREFIX ?= $(HOME)/.local
BINDIR ?= $(PREFIX)/bin

install: lbmc
	install -d $(BINDIR)
	install -m 755 lbmc $(BINDIR)/lbmc

uninstall:
	rm -f $(BINDIR)/lbmc

.PHONY: all clean builtins install uninstall
