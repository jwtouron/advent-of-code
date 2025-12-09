package main

import (
	"fmt"

	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type indicatorLight int

const (
	off indicatorLight = iota
	on
)

type machine struct {
	indicatorLights []indicatorLight
	buttonWiring [][]int
	joltageReqs []int
}

func parseMachine(s string) machine {
	indicatorLights := make([]indicatorLight, 0, 100)
	parts := strings.Split(s[1:], "] ")
	for _, c := range parts[0] {
		if c == '.' {
			indicatorLights = append(indicatorLights, off)
		} else {
			indicatorLights = append(indicatorLights, on)
		}
	}

	buttonWiring := make([][]int, 0, 100)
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
		indicatorLights: indicatorLights,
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



	fmt.Println("done")
}

func lightsAreCorrect(correct []indicatorLight, current []indicatorLight) bool {
	for i := range current {
		if current[i] != correct[i] {
			return false
		}
	}
	return true
}

func toggleIndicatorLights(lights []indicatorLight, buttonPress []int) []indicatorLight {
	for _, pos := range buttonPress {
		if lights[pos] == off {
			lights[pos] = on
		} else {
			lights[pos] = off
		}
	}
	return lights
}

type part1BFSState struct {
	lights []indicatorLight
	presses int
}

type lightPool struct {
	lights [][]indicatorLight
}

func (lp *lightPool) get(size int) []indicatorLight {
	if len(lp.lights) == 0 {
		return make([]indicatorLight, size, 20)
	}
	ret := (*lp).lights[len((*lp).lights) - 1]
	if len(ret) < size {
		for range size - len(ret) {
			ret = append(ret, off)
		}
	}
	(*lp).lights = (*lp).lights[:len((*lp).lights) - 1]
	return ret[:size]
}

func (lp *lightPool) put(lights []indicatorLight) {
	(*lp).lights = append((*lp).lights, lights)
}

var sb = strings.Builder{}
func makeSeenString(lights []indicatorLight, presses []int) string {
	sb.Reset()
	for _, l := range lights {
		if l == off {
			sb.WriteRune('.')
		} else {
			sb.WriteRune('#')
		}
	}
	for _, p := range presses {
		sb.WriteString(strconv.Itoa(p))
	}
	return sb.String()
}

func part1(machines []machine) {
	sum := 0

	queue := make([]part1BFSState, 1, 1000)
	lp := &lightPool{}

	machines:
	for _, machine := range machines {
		queue[0] = part1BFSState{lights: make([]indicatorLight, len(machine.indicatorLights), 20)}
		seen := make(map[string]struct{}, 1000)

		for {
			state := queue[0]
			queue = queue[1:]
			lp.put(state.lights)

			if lightsAreCorrect(machine.indicatorLights, state.lights) {
				sum += state.presses
				for _, x := range queue {
					lp.put(x.lights)
				}
				queue = queue[:1]
				continue machines
			}

			for _, presses := range machine.buttonWiring {
				newLights := lp.get(len(machine.indicatorLights))
				copy(newLights, state.lights)
				newLights = toggleIndicatorLights(newLights, presses)
				seenString := makeSeenString(newLights, presses)
				if _, ok := seen[seenString]; !ok {
					queue = append(queue, part1BFSState{newLights, state.presses + 1})
					seen[seenString] = struct{}{}
				}
			}
		}
	}

	aoc.PrintAnswer("Part 1", 0, sum)
}
