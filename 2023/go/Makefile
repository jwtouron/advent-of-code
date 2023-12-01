BINS=example1 day1

all: $(BINS)
.PHONY: all

example1: example1.go util.go
	go build -o $@ $^

day1: day1.go util.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
