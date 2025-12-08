package main

import (
	"maps"
	"slices"
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type coord struct {
	x, y, z int
}

func compareCoords(coord1, coord2 coord) int {
	if coord1.x < coord2.x {
		return -1
	} else if coord2.x < coord1.x {
		return 1
	}

	if coord1.y < coord2.y {
		return -1
	} else if coord2.y < coord1.y {
		return 1
	}

	if coord1.z < coord2.z {
		return -1
	} else if coord2.z < coord1.z {
		return 1
	}

	return 0
}

type coordDistance struct {
	coord1, coord2 coord
	distance int
}

func calcDistance(coord1, coord2 coord) int {
	x := coord1.x - coord2.x
	y := coord1.y - coord2.y
	z := coord1.z - coord2.z
	return x*x + y*y + z*z
}

func main() {
	coords := make([]coord, 0, 1000)

	aoc.Must0(aoc.ReadStdinLines(func(_ int, line string) {
		parts := strings.Split(line, ",")
		x := aoc.Must1(strconv.Atoi(parts[0]))
		y := aoc.Must1(strconv.Atoi(parts[1]))
		z := aoc.Must1(strconv.Atoi(parts[2]))
		coords = append(coords, coord{x, y, z})
	}))

	distances := make([]coordDistance, 0, 1000000)

	for _, coord1 := range coords {
		for _, coord2 := range coords {
			if compareCoords(coord1, coord2) >= 0 {
				continue
			}

			dist := coordDistance{
				coord1: coord1,
				coord2: coord2,
				distance: calcDistance(coord1, coord2),
			}

			distances = append(distances, dist)
		}
	}

	slices.SortFunc(distances, func(d1, d2 coordDistance) int {
		if d1.distance < d2.distance { return -1 }
		if d2.distance < d1.distance { return 1 }
		return 0
	})

	part1(distances, 1000)
	part2(distances, len(coords))
}

func part1(distances []coordDistance, n int) {
	circuits := make([]*map[coord]struct{}, 0, 100)

	for _, dist := range distances[:n] {
		coord1Index, coord2Index := findCoordIndices(dist.coord1, dist.coord2, circuits)
		addCoordsToCircuits(dist.coord1, dist.coord2, coord1Index, coord2Index, &circuits)
	}

	slices.SortFunc(circuits, func(a, b *map[coord]struct{}) int {
		return len(*b) - len(*a)
	})

	sum := 1

	for i := range 3 {
		sum *= len(*circuits[i])
	}

	aoc.PrintAnswer("Part 1", 81536, sum)
}

func part2(distances []coordDistance, n int) {
	circuits := make([]*map[coord]struct{}, 0, 100)

	lastDistance := coordDistance{}

	for len(circuits) == 0 || len(*circuits[0]) < n {
		dist := distances[0]
		distances = distances[1:]

		lastDistance = dist

		coord1Index, coord2Index := findCoordIndices(dist.coord1, dist.coord2, circuits)
		addCoordsToCircuits(dist.coord1, dist.coord2, coord1Index, coord2Index, &circuits)
	}

	aoc.PrintAnswer("Part 2", 7017750530, lastDistance.coord1.x * lastDistance.coord2.x)
}

func findCoordIndices(coord1, coord2 coord, circuits []*map[coord]struct{}) (coord1Index int, coord2Index int) {
	coord1Index = -1
	coord2Index = -1
	for i, circuit := range circuits {
		if _, ok := (*circuit)[coord1]; ok {
			coord1Index = i
		}
		if _, ok := (*circuit)[coord2]; ok {
			coord2Index = i
		}
		if coord1Index >= 0 && coord2Index >= 0 {
			break
		}
	}

	return
}

func addCoordsToCircuits(coord1, coord2 coord, coord1Index, coord2Index int, circuits *[]*map[coord]struct{}) {
	if coord1Index < 0 && coord2Index < 0 {
		circ := make(map[coord]struct{}, 100)
		circ[coord1] = struct{}{}
		circ[coord2] = struct{}{}
		*circuits = append(*circuits, &circ)
	} else if coord1Index >= 0 && coord2Index < 0 {
		(*(*circuits)[coord1Index])[coord2] = struct{}{}
	} else if coord1Index < 0 && coord2Index >= 0 {
		(*(*circuits)[coord2Index])[coord1] = struct{}{}
	} else if coord1Index == coord2Index {
		// Both already in same circuit -- do nothing
	} else {
		maps.Copy(*(*circuits)[coord1Index], *(*circuits)[coord2Index])
		(*circuits)[coord2Index] = nil
		(*circuits)[coord2Index] = (*circuits)[len(*circuits) - 1]
		*circuits = (*circuits)[:len(*circuits) - 1]
	}
}
