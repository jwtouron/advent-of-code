package main

import (
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

var stringBuilder = strings.Builder{}

func main() {
	banks := [][]int{}

	aoc.Must0(aoc.ReadFileLines(aoc.InputPath(3), func(line string) {
		bank := []int{}
		for _, r := range line {
			n := aoc.Must1(strconv.Atoi(string(r)))
			bank = append(bank, n)
		}
		banks = append(banks, bank)
	}))

	part1(banks)
	part2(banks)
}

func solve(banks [][]int, n int) int {
	sum := 0
	for _, bank := range banks {
		sum += findBankMax(bank, n)
	}
	return sum
}

func part1(banks [][]int) {
	aoc.PrintAnswer("Part 1", 17301, solve(banks, 2))
}

func part2(banks [][]int) {
	aoc.PrintAnswer("Part 2", 172162399742349, solve(banks, 12))
}

func findBankMax(bank []int, n int) int {
	digits := make([]int, 0, n)
	startIndex := 0
	for range n {
		mx := -1
		for j := startIndex; j < len(bank) - (n - len(digits)) + 1; j++ {
			if bank[j] > mx {
				mx = bank[j]
				startIndex = j + 1
			}
		}
		digits = append(digits, mx)
	}
	return numsToNum(digits)
}

func numsToNum(nums []int) int {
	stringBuilder.Reset()
	for _, n := range nums {
		stringBuilder.WriteString(strconv.Itoa(n))
	}
	return aoc.Must1(strconv.Atoi(stringBuilder.String()))
}
