package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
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
	dist1 := Must1(strconv.Atoi(dist0))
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

	PrintAnswer(1191, count)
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

	PrintAnswer(6858, count)
}

func main() {
	rotations := make([]rotation, 0, 1000)
	Must0(ReadFileLines(InputPath(1), func(line string) {
		rotations = append(rotations, parseRotation(line))
	}))

	part1(rotations)
	part2(rotations)
}

func PrintAnswer[T comparable](expected T, actual T) {
	fmt.Printf("Expected: %v, Actual: %v, Correct: %v\n", expected, actual, expected == actual)
}

func Must0(err error) {
	if err != nil {
		panic(err)
	}
}

func Must1[T any](x T, err error) T {
	if err != nil {
		panic(err)
	}
	return x
}

func InputPath(day int) string {
	inputPath := fmt.Sprintf("../../input/day%d.txt", day)
	if len(os.Args) > 1 {
		inputPath = os.Args[1]
	}
	return inputPath
}

func ReadFileLines(path string, callback func(line string)) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()

	sc := bufio.NewScanner(f)

	for sc.Scan() {
		line := sc.Text()
		callback(line)
	}

	return sc.Err()
}
