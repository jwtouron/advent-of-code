package aoc

import (
	"bufio"
	"fmt"
	"os"
)

func PrintAnswer[T comparable](label string, expected T, actual T) {
	fmt.Printf("%s: Expected: %v, Actual: %v, Correct: %v\n", label, expected, actual, expected == actual)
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
	if len(os.Args) > 1 {
		return os.Args[1]
	}
	path := fmt.Sprintf("../../input/day%d.txt", day)
	if _, err := os.Stat(path); err == nil {
		return path
	}
	path = fmt.Sprintf("../input/day%d.txt", day)
	if _, err := os.Stat(path); err == nil {
		return path
	}
	panic("Could not determine input path")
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
