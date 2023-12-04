BINS=example1 day1 day2 day3 day4

all: $(BINS)
.PHONY: all

%: %.go util.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
