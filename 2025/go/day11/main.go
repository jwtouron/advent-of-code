package main

import (
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

var sb = strings.Builder{}

type device struct {
	name string
	outputs []string
}

func main() {
	devices := make(map[string]device, 1000)
	aoc.Must0(aoc.ReadStdinLines(func(lineNum int, line string) {
		parts := strings.Split(line, ": ")
		outputs := strings.Split(parts[1], " ")
		dev := device{parts[0], outputs}
		devices[dev.name] = dev
	}))
	devices["out"] = device{name: "out"}

	part1(devices)
	part2(devices)
}

func part1(devices map[string]device) {
	count := solvePart1(devices, devices["you"])
	aoc.PrintAnswer("Part 1", 662, count)
}

func solvePart1(devices map[string]device, current device) int {
	if current.name == "out" {
		return 1
	}

	count := 0

	for _, output := range current.outputs {
		count += solvePart1(devices, devices[output])
	}

	return count
}

func part2(devices map[string]device) {
	memo := make(map[string]int, 1000)
	count := solvePart2(devices, devices["svr"], 0, memo)
	aoc.PrintAnswer("Part 2", 429399933071120, count)
}

func solvePart2(devices map[string]device, current device, visited byte, memo map[string]int) int {
	if current.name == "out" {
		if visited == 3 {
			return 1
		} else {
			return 0
		}
	}

	sb.Reset()
	sb.WriteString(current.name)
	sb.WriteByte(visited)

	key := sb.String()

	if x, ok := memo[key]; ok {
		return x
	}

	count := 0

	v := visited
	if current.name == "dac" {
		v |= 1
	} else if current.name == "fft" {
		v |= 2
	}

	for _, output := range current.outputs {
		dev := devices[output]
		count += solvePart2(devices, dev, v, memo)
	}

	memo[key] = count

	return count
}
