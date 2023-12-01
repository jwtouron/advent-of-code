BINS=example1 day1

all: $(BINS)
.PHONY: all

%: %.go util.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
