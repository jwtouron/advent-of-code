package main

import (
	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type input struct {
	startPos  pos
	splitters [][]bool
}

type pos struct {
	row, col int
}

func main() {
	input := input{}
	splitters := make([][]bool, 0, 200)
	aoc.Must0(aoc.ReadStdinLines(func(lineNum int, line string) {
		row := make([]bool, 0, 200)
		for col, char := range line {
			switch char {
			case 'S':
				input.startPos.row, input.startPos.col = lineNum, col
				row = append(row, false)
			case '^':
				row = append(row, true)
			default:
				row = append(row, false)
			}
		}
		splitters = append(splitters, row)
	}))
	input.splitters = splitters

	part1(input)
	part2(input)
}

func part1(input input) {
	splittersHit := make([][]bool, len(input.splitters))
	for r := range len(splittersHit) {
		splittersHit[r] = make([]bool, len(input.splitters[0]))
	}

	queue := make([]pos, 1, 1000)
	queue[0] = input.startPos

	splitCount := 0

	for len(queue) > 0 {
		p := queue[0]
		queue = queue[1:]

		for r := p.row; r < len(input.splitters); r++ {
			if input.splitters[r][p.col] {
				if splittersHit[r][p.col] {
					break
				}
				splittersHit[r][p.col] = true
				splitCount++
				if p.col-1 >= 0 {
					queue = append(queue, pos{r, p.col - 1})
				}
				if p.col+1 < len(input.splitters[0]) {
					queue = append(queue, pos{r, p.col + 1})
				}
				break
			}
		}
	}

	aoc.PrintAnswer("Part 1", 1672, splitCount)
}

func countPaths(splitters [][]bool, p pos, memo map[pos]int) int {
	if p.col < 0 || p.col >= len(splitters[0]) {
		return 0
	}
	if p.row >= len(splitters) {
		return 1
	}

	if splitters[p.row][p.col] {
		if val, ok := memo[p]; ok {
			return val
		}

		l := countPaths(splitters, pos{p.row, p.col - 1}, memo)
		r := countPaths(splitters, pos{p.row, p.col + 1}, memo)
		memo[p] = l + r
		return l + r
	}

	return countPaths(splitters, pos{p.row + 1, p.col}, memo)
}

func part2(input input) {
	memo := make(map[pos]int, len(input.splitters) * len(input.splitters[0]))
	count := countPaths(input.splitters, input.startPos, memo)
	aoc.PrintAnswer("Part 2", 231229866702355, count)
}
