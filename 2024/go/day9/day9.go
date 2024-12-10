package main

import (
	"aoc/util"
	"slices"
)

func part1(input []int) {
	compacted := make([]int, 0, 20000)
	i, j := 0, len(input) - 1

	for {
		if i > j {
			break
		}

		if input[i] > 0 {
			if i % 2 == 0 {
				compacted = append(compacted, i / 2)
			} else {
				compacted = append(compacted, j / 2)
				input[j]--
				if input[j] == 0 {
					j -= 2
				}
			}
			input[i]--
		}

		if input[i] == 0 {
			i++
		}
	}

	checksum := 0
	for i, x := range compacted {
		checksum += i * x
	}

	util.AssertPuzzlePart(1, 6607511583593, checksum)
}

func nextFile(mem []int, idx int) (begin int, end int) {
	for end = idx; mem[end] == -1; end-- {
	}

	for begin = end; begin >= 0 && mem[begin] == mem[end]; begin-- {
	}
	begin++

	return
}

func findEmpty(mem []int, n int) int {
	for i := 0; i < len(mem) - n; i++ {
		if mem[i] == -1 {
			var j int
			for j = i; j < len(mem) && mem[j] == -1; j++ {
			}
			if j - i >= n {
				return i
			}
		}
	}
	return -1
}

func part2(input []int) {
	compacted := make([]int, 0, 200000)

	for i := range input {
		if i % 2 == 0 {
			for range input[i] {
				compacted = append(compacted, i / 2)
			}
		} else {
			for range input[i] {
				compacted = append(compacted, -1)
			}
		}
	}

	for i := len(compacted) - 1; i >= 0; {
		begin, end := nextFile(compacted, i)

		val := compacted[begin]

		emptyIdx := findEmpty(compacted, end - begin + 1)
		if emptyIdx > -1 && emptyIdx < begin {
			for j := range end - begin + 1 {
				compacted[emptyIdx + j] = val
				compacted[begin + j] = -1
			}
		}

		i = begin - 1
	}

	checksum := 0
	for i, x := range compacted {
		if x == -1 {
			continue
		}
		checksum += i * x
	}

	util.AssertPuzzlePart(2, 6636608781232, checksum)
}

func main() {
	path := util.GetInputPath(9)

	lines, _ := util.CollectInput(path, func(_ int, line string) []int {
		res := make([]int, 0, 20000)
		for _, c := range line {
			res = append(res, int(c) - 48)
		}
		return res
	})

	inputPart1 := lines[0]
	inputPart2 := slices.Clone(inputPart1)

	part1(inputPart1)
	part2(inputPart2)
}
