package main

import (
	"aoc/internal/util"
	goiter "iter"
	"math"
	"slices"
	"strings"
)

type Pair[A, B any] struct {
	a A
	b B
}

func Zip[A, B any](as []A, bs []B) goiter.Seq[Pair[A, B]] {
	return func(yield func(Pair[A, B]) bool) {
		for i := 0; i < len(as) && i < len(bs); i++ {
			if !yield(Pair[A, B]{as[i], bs[i]}) {
				return
			}
		}
	}
}

func part1(lines []Pair[int64, int64]) int {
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

	return sum
}

func part2(lines []Pair[int64, int64]) int64 {
	counts := make(map[int64]int64, len(lines))

	for _, line := range lines {
		counts[line.b]++
	}

	sum := int64(0)

	for _, line := range lines {
		sum += line.a * counts[line.a]
	}

	return sum
}

func main() {
	path := util.GetInputPath(1)

	lines := util.CollectInput(path, func(line string) Pair[int64, int64] {
		parts := strings.Split(line, " ")
		left := util.MustParseInt(parts[0], 10, 64)
		right := util.MustParseInt(parts[len(parts)-1], 10, 64)
		return Pair[int64, int64]{left, right}
	})

	util.AssertPuzzlePart(1, 1646452, part1(lines))
	util.AssertPuzzlePart(2, 23609874, part2(lines))
}
