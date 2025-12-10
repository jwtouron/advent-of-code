package main

import (
	"iter"
	"math"
	"slices"
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"

	"gonum.org/v1/gonum/stat/combin"
)


type machine struct {
	lightDiagram []int
	buttonWiring [][]int
	joltageReqs []int
}

func parseMachine(s string) machine {
	lightDiagram := make([]int, 0, 20)
	parts := strings.Split(s[1:], "] ")
	for _, c := range parts[0] {
		if c == '.' {
			lightDiagram = append(lightDiagram, 0)
		} else {
			lightDiagram = append(lightDiagram, 1)
		}
	}

	buttonWiring := make([][]int, 0, 20)
	parts = strings.Split(parts[1], " {")
	for x := range strings.SplitSeq(parts[0], " ") {
		x = x[1:len(x) - 1]
		nums := make([]int, 0, 100)
		for x := range strings.SplitSeq(x, ",") {
			nums = append(nums, aoc.Must1(strconv.Atoi(x)))
		}
		buttonWiring = append(buttonWiring, nums)
	}

	joltageReqs := make([]int, 0, 100)
	for x := range strings.SplitSeq(parts[1][:len(parts[1]) - 1], ",") {
		joltageReqs = append(joltageReqs, aoc.Must1(strconv.Atoi(x)))
	}

	return machine{
		lightDiagram: lightDiagram,
		buttonWiring: buttonWiring,
		joltageReqs: joltageReqs,
	}
}

func main() {
	machines := make([]machine, 0, 1000)

	aoc.Must0(aoc.ReadStdinLines(func(_ int, line string) {
		machines = append(machines, parseMachine(line))
	}))

	part1(machines)
	part2(machines)
}

func buttonCombos(buttonWiring [][]int) iter.Seq[[][]int] {
	return func(yield func([][]int) bool) {
		comboBuf := make([]int, 0, len(buttonWiring))
		buttons := make([][]int, len(buttonWiring))
		for i := 0; i <= len(buttonWiring); i++ {
			comboBuf = comboBuf[:i]
			buttons = buttons[:i]
			gen := combin.NewCombinationGenerator(len(buttonWiring), i)
			for gen.Next() {
				for i, x := range gen.Combination(comboBuf) {
					buttons[i] = buttonWiring[x]
				}
				if !yield(buttons) {
					return
				}
			}
		}
	}
}

func part1(machines []machine) {
	sum := 0

	machines:
	for _, machine := range machines {
		for combo := range buttonCombos(machine.buttonWiring) {
			buf := make([]int, len(machine.lightDiagram))
			for _, button := range combo {
				for _, i := range button {
					buf[i] ^= 1
				}
			}
			if slices.Equal(machine.lightDiagram, buf) {
				sum += len(combo)
				continue machines
			}
		}
	}

	aoc.PrintAnswer("Part 1", 486, sum)
}

type memoData struct {
	val int
	ok bool
}

func solvePart2(machine machine, currentJoltages []int, memo map[uint64]memoData) (int, bool) {
	solved := true
	for _, x := range currentJoltages {
		if x < 0 {
			return 0, false
		}
		solved = solved && x == 0
	}
	if solved {
		return 0, true
	}

	maxJ := slices.Max(currentJoltages)
	base := maxJ + 1
	key := uint64(0)
	for _, x := range currentJoltages {
		key = key*uint64(base) + uint64(x)
	}

	if d, ok := memo[key]; ok {
		return d.val, d.ok
	}

	best := math.MaxInt
	found := false

	for combo := range buttonCombos(machine.buttonWiring) {
		for _, btn := range combo {
			for _, idx := range btn {
				currentJoltages[idx] -= 1
			}
		}
		allEven := true
		valid := true
		for _, x := range currentJoltages {
			allEven = allEven && x % 2 == 0
			valid = valid && x >= 0
		}
		if valid && allEven {
			for i := range currentJoltages {
				currentJoltages[i] /= 2
			}
			x, ok := solvePart2(machine, currentJoltages, memo)
			for i := range currentJoltages {
				currentJoltages[i] *= 2
			}
			if ok {
				best = min(best, 2 * x + len(combo))
				found = true
			}
		}
		for _, btn := range combo {
			for _, idx := range btn {
				currentJoltages[idx] += 1
			}
		}
	}

	memo[key] = memoData{best, found}

	return best, found
}

func part2(machines []machine) {
	sum := 0

	for _, machine := range machines {
		memo := make(map[uint64]memoData)
		x, ok := solvePart2(machine, slices.Clone(machine.joltageReqs), memo)
		if !ok {
			panic("Couldn't find solution for machine")
		}
		sum += x
	}

	aoc.PrintAnswer("Part 2", 17820, sum)
}
