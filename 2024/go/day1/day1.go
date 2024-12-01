package main

import (
	"bufio"
	"fmt"
	"iter"
	"math"
	"os"
	"slices"
	"strconv"
	"strings"
)

type FileLineIter struct {
	path string
	err error
}

func NewFileLineIter(path string) FileLineIter {
	return FileLineIter{path: path}
}

func (iter *FileLineIter) Err() error {
	return iter.err
}

func (iter *FileLineIter) Run() iter.Seq[string] {
	iter.err = nil
	return func(yield func(string) bool) {
		file, err := os.Open(iter.path)
		if err != nil {
			iter.err = err
			return
		}

		defer file.Close()

		scanner := bufio.NewScanner(file)
		for scanner.Scan() {
			if !yield(scanner.Text()) {
				return
			}
		}

		if err := scanner.Err(); err != nil {
			iter.err = err
		}
	}
}

func Assert(cond bool, format string, a ...any) {
	if !cond {
		panic(fmt.Errorf(format, a...))
	}
}

func MustParseInt(s string, base int, bitSize int) int64 {
	i, err := strconv.ParseInt(s, base, bitSize)
	Assert(err == nil, "Bad parse: %s", s)
	return i
}

type Pair[A, B any] struct {
	a A
	b B
}

func Zip[A, B any](as []A, bs []B) iter.Seq[Pair[A, B]] {
	return func(yield func(Pair[A, B]) bool) {
		i := 0
		for i < len(as) && i < len(bs) {
			if !yield(Pair[A, B]{as[i], bs[i]}) {
				return
			}
			i++
		}
	}
}

func part1(lines []Pair[int64, int64]) {
	lefts := []int64{}
	rights := []int64{}

	for _, line := range lines {
		lefts = append(lefts, line.a)
		rights = append(rights, line.b)
	}

	slices.Sort(lefts)
	slices.Sort(rights)

	sum := 0

	for pair := range Zip(lefts, rights) {
		sum += int(math.Abs(float64(pair.a - pair.b)))
	}

	fmt.Println(sum)
}

func part2(lines []Pair[int64, int64]) {
	counts := make(map[int64]int64, len(lines))

	for _, line := range lines {
		counts[line.b]++
	}

	sum := int64(0)

	for _, line := range lines {
		sum += line.a * counts[line.a]
	}

	fmt.Println(sum)
}

func main() {
	path := "../input/day1.txt"
	if len(os.Args) > 1 {
		path = os.Args[1]
	}

	lines := []Pair[int64, int64]{}

	iter := NewFileLineIter(path)
	for line := range iter.Run() {
		parts := strings.Split(line, " ")
		left := MustParseInt(parts[0], 10, 64)
		right := MustParseInt(parts[len(parts)-1], 10, 64)
		lines = append(lines, Pair[int64, int64]{left, right})
	}

	part1(lines)
	part2(lines)
}
