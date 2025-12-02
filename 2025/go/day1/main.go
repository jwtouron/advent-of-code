package main

import (
	"strconv"
	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

const (
	Left = iota
	Right
)

type rotation struct {
	direction, distance int
}

func parseRotation(s string) rotation {
	dir, dist0 := s[0:1], s[1:]
	dist1 := aoc.Must1(strconv.Atoi(dist0))
	if dir == "L" {
		return rotation{Left, dist1}
	} else {
		return rotation{Right, dist1}
	}
}

func part1(rotations []rotation) {
	count := 0
	pos := 50
	for _, rot := range rotations {
		distance := rot.distance
		if rot.direction == Left  {
			distance *= -1
		}
		pos = (pos + distance) % 100
		if pos == 0 {
			count++
		}
	}

	aoc.PrintAnswer("Part 1", 1191, count)
}

func part2(rotations []rotation) {
	count := 0
	pos := 50
	for _, rot := range rotations {
		quot, rem := rot.distance / 100, rot.distance % 100
		distance := rem
		count += quot
		if rot.direction == Left  {
			distance *= -1
		}
		newPos := (((pos + distance) % 100) + 100) % 100
		if rot.direction == Left && (newPos > pos || newPos == 0) && pos != 0 {
			count++
		} else if rot.direction == Right && newPos < pos {
			count++
		}
		pos = newPos
	}

	aoc.PrintAnswer("Part 2", 6858, count)
}

func main() {
	rotations := make([]rotation, 0, 1000)
	aoc.Must0(aoc.ReadFileLines(aoc.InputPath(1), func(line string) {
		rotations = append(rotations, parseRotation(line))
	}))

	part1(rotations)
	part2(rotations)
}
