UTIL=util.go
BINS=example1

all: $(BINS)
.PHONY: all

example1: example1.go $(UTIL)
	go build -o $@ $?

clean:
	rm -f $(BINS)
.PHONY: clean
