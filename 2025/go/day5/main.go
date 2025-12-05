package main

import (
	"slices"
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type idRange struct {
	low, high int
}

func main() {
	freshIDRanges := make([]idRange, 0, 250)
	availableIDs := []int{}

	parsingRanges := true
	aoc.Must0(aoc.ReadStdinLines(func(_ int, line string) {
		if line == "" {
			parsingRanges = false
			return
		}

		if parsingRanges {
			parts := strings.Split(line, "-")
			idRange := idRange{
				aoc.Must1(strconv.Atoi(parts[0])),
				aoc.Must1(strconv.Atoi(parts[1])),
			}
			freshIDRanges = append(freshIDRanges, idRange)
		} else {
			availableIDs = append(availableIDs, aoc.Must1(strconv.Atoi(line)))
		}
	}))

	part1(freshIDRanges, availableIDs)
	part2(freshIDRanges)
}

func part1(freshIDRanges []idRange, availableIDs []int) {
	freshIDs := make(map[int]struct{}, 250)
	for _, id := range availableIDs {
		for _, freshIDRange := range freshIDRanges {
			if id >= freshIDRange.low && id <= freshIDRange.high {
				freshIDs[id] = struct{}{}
			}
		}
	}
	aoc.PrintAnswer("Part 1", 563, len(freshIDs))
}

func part2(freshIDRanges []idRange) {
	slices.SortFunc(freshIDRanges, func(r1, r2 idRange) int {
		return r1.low - r2.low
	})

	sum := 0
	last := 0

	for _, rnge := range freshIDRanges {
		if rnge.low <= last {
			if last >= rnge.high {
				continue
			}
			sum += rnge.high - last
		} else {
			sum += rnge.high - rnge.low + 1
		}
		last = rnge.high
	}

	aoc.PrintAnswer("Part 2", 338693411431456, sum)
}
