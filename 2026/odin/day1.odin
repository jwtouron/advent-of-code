package main

import "aoc"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"

Count :: struct {
	value: int,
	frequency: int,
}

Counts :: [1000]Count

main :: proc() {
	bfr: aoc.Buffered_File_Reader
	if err := aoc.buffered_file_reader_init("../input/day1.txt", &bfr); err != nil {
		fmt.eprintln(err)
		os.exit(1)
	}
	defer aoc.buffered_file_reader_destroy(&bfr)

	counts : Counts
	for line in aoc.read_line(&bfr.reader) {
		switch value in line {
		case []byte:
			n, ok := strconv.parse_int(string(value))
			assert(ok)
			counts[n].value = n
			counts[n].frequency += 1
		case os.Error:
			fmt.eprintln(value)
			os.exit(1)
		}
	}

	slice.sort_by(counts[:], proc(a, b: Count) -> bool {
		return a.frequency < b.frequency
	})

	part1(counts)
	part2(counts)
}

part1 :: proc(counts: Counts) {
	last := len(counts) - 1
	answer := counts[last-2].value * counts[last-1].value * counts[last].value
	aoc.print_solution(1, 294403265, answer)
}

part2 :: proc(counts: Counts) {
	first: int
	for _, i in counts {
		if counts[i].frequency != 0 {
			first = i
			break
		}
	}
	answer := counts[first].value * counts[first+1].value * counts[first+2].value
	aoc.print_solution(2, 27766011, answer)
}
