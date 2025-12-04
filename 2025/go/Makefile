# Number of days to build.
DAYS := $(shell seq 1 $(shell find -maxdepth 1 -name 'day*' -type d | wc -l))

# day directories: day1, day2, ...
DAYDIRS := $(addprefix day,$(DAYS))

# binaries: day1/day1, day2/day2, ...
DAYBINS := $(foreach d,$(DAYS),day$(d)/day$(d))

.PHONY: all
all: $(DAYBINS)

# Template to generate: dayN/dayN: dayN/main.go
define DAY_RULE
$(1)/$(notdir $(1)): $(1)/main.go internal/aoc/aoc.go
	go build -o $$@ ./$(1)
endef

# Instantiate a rule for each day directory
$(foreach d,$(DAYDIRS),$(eval $(call DAY_RULE,$(d))))

# Convenience: `make day1` builds ./day1/day1
day%: day%/day%

test: all
	set -e; for x in $(DAYS); do ./day"$$x"/day"$$x" < ../input/day"$$x".txt | grep -q 'Correct: true'; done

.PHONY: clean
clean:
	rm -f $(DAYBINS)
