BINS=$(foreach item,example1 day1 day2 day3 day4 day5 day8 day9 day19,$(item)/$(item))

all: $(BINS)
.PHONY: all

%: %.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
