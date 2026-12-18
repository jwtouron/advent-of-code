package main

import "aoc"
import "core:fmt"
import "core:os"

Color :: enum {
	Red = 'r',
	Orange = 'o',
	Yellow = 'y',
	Green = 'g',
	Blue = 'b',
	Violet = 'v',
}

main :: proc() {
	bfr: aoc.Buffered_File_Reader
	if err := aoc.buffered_file_reader_init("../input/day2.txt", &bfr); err != nil {
		fmt.eprintln(err)
		os.exit(1)
	}
	defer aoc.buffered_file_reader_destroy(&bfr)

	input: []byte

	for line in aoc.read_line(&bfr.reader) {
		switch value in line {
		case []byte:
			input = value
		case os.Error:
			fmt.eprintln(value)
			os.exit(1)
		}
	}


	part1(input)
	part2(input)
}

part1 :: proc(input: []byte) {
	color := 0
	dist := 0
	for b in input {
		d: int
		switch b {
		case 'r':
			dist += (5 + 0 - color) % 6 + 1
			color = 0
		case 'o':
			dist += (5 + 1 - color) % 6 + 1
			color = 1
		case 'y':
			dist += (5 + 2 - color) % 6 + 1
			color = 2
		case 'g':
			dist += (5 + 3 - color) % 6 + 1
			color = 3
		case 'b':
			dist += (5 + 4 - color) % 6 + 1
			color = 4
		case 'v':
			dist += (5 + 5 - color) % 6 + 1
			color = 5
		}
	}

	aoc.print_solution(1, 3714, dist)
}

part2 :: proc(input: []byte) {
	counts: [6]int
	for b in input {
		switch b {
		case 'r':
			counts[0] += 1
		case 'o':
			counts[1] += 1
		case 'y':
			counts[2] += 1
		case 'g':
			counts[3] += 1
		case 'b':
			counts[4] += 1
		case 'v':
			counts[5] += 1
		}
	}
	answer :=
		counts[0] * 6 +           // red
		5 + (counts[5] - 1) * 6 + // violet
		5 + (counts[4] - 1) * 6 + // blue
		5 + (counts[3] - 1) * 6 + // green
		4 + (counts[1] - 1) * 6   // orange, there's no yellow
	aoc.print_solution(2, 6097, answer)
}
