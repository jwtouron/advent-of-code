package main

import (
	"iter"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type coord struct {
	r, c int
}

func main() {
	rollLocations := map[coord]struct{}{}

	aoc.Must0(aoc.ReadStdinLines(func(row int, line string) {
		for col, r := range line {
			if r == '@' {
				rollLocations[coord{row, col}] = struct{}{}
			}
		}
	}))

	part1(rollLocations)
	part2(rollLocations)
}

func accessibleLocations[T any](rollLocations map[coord]T) iter.Seq[coord] {
	return func(yield func(coord) bool) {
		for loc := range rollLocations {
			neighbors := 0
			for r := -1; r < 2; r++ {
				for c := -1; c < 2; c++ {
					if r == 0 && c == 0 {
						continue
					}
					if _, ok := rollLocations[coord{loc.r + r, loc.c + c}]; ok {
						neighbors++
					}
				}
			}
			if neighbors < 4 {
				if !yield(loc) {
					return
				}
			}
		}
	}
}

func part1(rollLocations map[coord]struct{}) {
	sum := 0
	for range accessibleLocations(rollLocations) {
		sum++
	}
	aoc.PrintAnswer("Part 1", 1480, sum)
}

func part2(rollLocations map[coord]struct{}) {
	sum := 0
	toRemove := map[coord]struct{}{}
	removed := true
	for removed {
		removed = false
		for loc := range accessibleLocations(rollLocations) {
			sum++
			toRemove[loc] = struct{}{}
			removed = true
		}
		for loc := range toRemove {
			delete(rollLocations, loc)
		}
		clear(toRemove)
	}
	aoc.PrintAnswer("Part 2", 8899, sum)
}
