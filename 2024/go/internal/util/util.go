package util

import (
	"aoc/internal/errors"
	"aoc/internal/iter"
	"fmt"
	"os"
	"strconv"
)

func AssertPuzzlePart[T comparable](part int, expected T, actual T) {
	fmt.Printf("Part %d: Expected: %v, Actual: %v, Success: %v\n", part, expected, actual, expected == actual)
}

func CollectInput[T any](path string, transform func(string) T) ([]T, error) {
	iter := iter.NewFileLineIter(path)
	result := make([]T, 0)
	for line := range iter.Run() {
		result = append(result, transform(line))
	}
	return result, iter.Err()
}

func GetInputPath(day int) string {
	if len(os.Args) > 1 {
		return os.Args[1]
	}
	return fmt.Sprintf("../input/day%d.txt", day)
}

func MustAtoi(s string) int {
	i, err := strconv.Atoi(s)
	errors.Assert(err == nil, "Bad parse: %s", s)
	return i
}

func MustParseInt(s string, base int, bitSize int) int64 {
	i, err := strconv.ParseInt(s, base, bitSize)
	errors.Assert(err == nil, "Bad parse: %s", s)
	return i
}
