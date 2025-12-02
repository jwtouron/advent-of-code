package main

import (
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

func main() {
	var ranges [][2]int

	aoc.Must0(aoc.ReadFileLines(aoc.InputPath(2), func(l string) {
		ranges = parseInput(l)
	}))

	part1(ranges)
	part2(ranges)
}

func part1(ranges [][2]int) {
	sum := 0

	for _, r := range ranges {
		for i := r[0]; i < r[1] + 1; i++ {
			s := strconv.Itoa(i)
			if s[0:len(s)/2] == s[len(s)/2:] {
				sum += i
			}
		}
	}

	aoc.PrintAnswer("Part 1", 19219508902, sum)
}

func part2(ranges [][2]int) {
	sum := 0

	for _, r := range ranges {
		for i := r[0]; i < r[1] + 1; i++ {
			s := strconv.Itoa(i)
			for j := 1; j < len(s)/2+1; j++ {
				if len(s)%j != 0 {
					continue
				}
				if allRepeats(s[:j], s[j:]) {
					sum += i
					break
				}
			}
		}
	}

	aoc.PrintAnswer("Part 2", 27180728081, sum)
}

func allRepeats(sub, rest string) bool {
	if rest == "" {
		return true
	}
	if !strings.HasPrefix(rest, sub) {
		return false
	}
	return allRepeats(sub, rest[len(sub):])
}

func parseInput(s string) [][2]int {
	ranges := make([][2]int, 0)
	for r := range strings.SplitSeq(s, ",") {
		ns := strings.Split(r, "-")
		n1 := aoc.Must1(strconv.Atoi(ns[0]))
		n2 := aoc.Must1(strconv.Atoi(ns[1]))
		ranges = append(ranges, [2]int{n1, n2})
	}
	return ranges
}
