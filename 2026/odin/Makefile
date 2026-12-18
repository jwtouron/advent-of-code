SRCS := $(wildcard day*.odin)
TARGETS := $(SRCS:.odin=)

.PHONY: all
all: $(TARGETS)

$(TARGETS): %: %.odin $(wildcard aoc/*.odin)
	odin build $< -file -o:speed -out:$@

.PHONY: clean
clean:
	rm -f $(TARGETS)
