SRCS=day1.nim day2.nim day3.nim
BINS=$(SRCS:.nim=)

all: $(BINS)
.PHONY: all

$(BINS): %: %.nim
	nim c -d:release $<

clean:
	rm $(BINS)
.PHONY: clean
