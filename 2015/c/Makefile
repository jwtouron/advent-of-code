CFLAGS=-std=c18 -O2 -Wall -Werror
SRCS=day1.c day2.c
BINS=$(SRCS:.c=)

all: $(BINS)
.PHONY: all

$(BINS): %: %.o util.h util.o
	$(CC) -o $@ $^

%.o: %.c
	$(CC) $(CFLAGS) -c -o $@ $<

clean:
	rm -rf *.o $(BINS)
.PHONY: clean
