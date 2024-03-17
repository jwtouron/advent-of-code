BINS=$(foreach item,day1,$(item)/$(item))

all: $(BINS)
.PHONY: all

%: %.go
	go build -o $@ $^

clean:
	rm -f $(BINS)
.PHONY: clean
