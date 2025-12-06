package main

import (
	"iter"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type opIface interface {
	init() int64
	call(x, y int64) int64
}

type opType int

const (
	add opType = iota
	mul
)

type operation struct {
	typ opType
}

func (op operation) init() int64 {
	if op.typ == add {
		return 0
	} else {
		return 1
	}
}

func (op operation) call(x, y int64) int64 {
	if op.typ == add {
		return x + y
	} else {
		return x * y
	}
}

type column struct {
	digits [][]rune
	op operation
}

func columnEnds(chars [][]rune) iter.Seq[int] {
	return func(yield func(int) bool) {
		outer:
		for i := range len(chars[0]) {
			for j := range len(chars) {
				if chars[j][i] != ' ' {
					continue outer
				}
			}
			if !yield(i) {
				return
			}
		}
		yield(len(chars[0]))
	}
}

func columns(chars [][]rune, ops []operation) iter.Seq[column] {
	return func(yield func(column) bool) {
		start, end := 0, 0
		for end = range columnEnds(chars) {
			digits := make([][]rune, 0, len(chars))
			for i := range len(chars) {
				digits = append(digits, chars[i][start:end])
			}
			op := ops[0]
			ops = ops[1:]
			if !yield(column{digits, op}) {
				return
			}
			start = end + 1
		}
	}
}

func main() {
	operations := make([]operation, 0, 500)
	chars := make([][]rune, 0, 100)
	aoc.Must0(aoc.ReadStdinLines(func(lineNum int, line string) {
		if line[0] == '+' || line[0] == '*' {
			for _, r := range line {
				if r == '+' {
					operations = append(operations, operation{add})
				} else if r == '*' {
					operations = append(operations, operation{mul})
				}
			}
		} else {
			chars = append(chars, []rune(line))
		}
	}))

	part1(chars, operations)
	part2(chars, operations)
}

func part1(chars [][]rune, operations []operation) {
	var total int64 = 0

	for col := range columns(chars, operations) {
		sum := col.op.init()

		for r := range len(col.digits) {
			num := int64(0)
			p := int64(1)
			for c := len(col.digits[0]) - 1; c >= 0; c-- {
				digit := col.digits[r][c]
				if digit == ' ' {
					continue
				}
				num += int64(digit - '0') * p
				p *= 10
			}
			sum = col.op.call(sum, num)
		}

		total += sum
	}

	aoc.PrintAnswer("Part 1", 5346286649122, total)
}

func part2(chars [][]rune, operations []operation) {
	var total int64 = 0

	for col := range columns(chars, operations) {
		sum := col.op.init()

		for c := len(col.digits[0]) - 1; c >= 0; c-- {
			var num int64
			p := int64(1)
			for r := len(col.digits) - 1; r >= 0; r-- {
				digit := col.digits[r][c]
				if digit == ' ' {
					continue
				}
				num += int64(digit - '0') * p
				p *= 10
			}
			sum = col.op.call(sum, num)
		}

		total += sum
	}

	aoc.PrintAnswer("Part 2", 10389131401929, total)
}
