CC      ?= cc
STD     := c2x
CFLAGS  ?=
CFLAGS  += -std=$(STD) -Wall -Wextra -O2

SRCS := $(wildcard *.c)
BINS := $(SRCS:.c=)

.PHONY: all clean
all: $(BINS)

%: %.c
	$(CC) $(CFLAGS) $(shell pkg-config --cflags --libs glib-2.0) $< -o $@

clean:
	rm -f $(BINS)
