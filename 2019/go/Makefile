BINS=$(foreach item,day1 day2,$(item)/$(item))

all: $(BINS)
.PHONY: all

%: %.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
