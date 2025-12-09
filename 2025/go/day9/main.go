package main

import (
	"fmt"
	"strconv"
	"strings"

	"gitlab.com/jwtouron/advent-of-code/2025/internal/aoc"
)

type position struct {
	row, col int
}

type horizontalEdge struct {
	row, col1, col2 int
}

type verticalEdge struct {
	row1, row2, col int
}

func main() {
	fmt.Println("running")
	positions := make([]position, 0, 500)

	aoc.Must0(aoc.ReadStdinLines(func(_ int, line string) {
		parts := strings.Split(line, ",")
		row := aoc.Must1(strconv.Atoi(parts[1]))
		col := aoc.Must1(strconv.Atoi(parts[0]))
		positions = append(positions, position{row, col})
	}))

	part1(positions)
	part2(positions)
}

func part1(positions []position) {
	largest := 0

	for _, pos1 := range positions {
		for _, pos2 := range positions {
			if pos1 == pos2 {
				continue
			}

			area := calcArea(pos1, pos2)
			largest = max(largest, area)
		}
	}

	aoc.PrintAnswer("Part 1", 4725826296, largest)
}

func part2(positions []position) {
	vertEdges, horizEdges := findEdges(positions)

	largest := 0

	for _, pos1 := range positions {
		for _, pos2 := range positions {
			if pos1 == pos2 {
				continue
			}
			if pos2.row < pos1.row {
				continue
			}

			pos3 := position{pos1.row, pos2.col}
			pos4 := position{pos2.row, pos1.col}

			ves := [2]verticalEdge{
				{pos3.row, pos2.row, pos2.col},
				{pos4.row, pos1.row, pos1.col},
			}
			hes := [2]horizontalEdge{
				{pos1.row, pos1.col, pos3.col},
				{pos2.row, pos2.col, pos4.col},
			}
			if allEdgesAreValid(ves, hes, vertEdges, horizEdges) {
				area := calcArea(pos1, pos2)
				largest = max(largest, area)
			}
		}
	}

	aoc.PrintAnswer("Part 2", 1637556834, largest)
}

func findEdges(positions []position) (vertEdges []verticalEdge, horizEdges []horizontalEdge) {
	vertEdges = make([]verticalEdge, 0, 250)
	horizEdges = make([]horizontalEdge, 0, 250)
	lastPos := positions[len(positions) - 1]

	for _, pos := range positions {
		if lastPos.col == pos.col {
			pos1, pos2 := lastPos, pos
			if pos1.row > pos2.row {
				pos1, pos2 = pos2, pos1
			}
			vertEdges = append(vertEdges, verticalEdge{pos1.row, pos2.row, pos2.col})
		}
		if lastPos.row == pos.row {
			pos1, pos2 := lastPos, pos
			if pos1.col > pos2.col {
				pos1, pos2 = pos2, pos1
			}
			horizEdges = append(horizEdges, horizontalEdge{pos1.row, pos1.col, pos2.col})
		}
		lastPos = pos
	}

	return
}

func pointIsInside(pos position, vertEdges []verticalEdge, horizEdges []horizontalEdge) bool {
    // 1. Boundary check: if the point lies on any polygon edge, it's "inside enough".
    for _, e := range vertEdges {
        if pos.col == e.col && pos.row >= e.row1 && pos.row <= e.row2 {
            return true
        }
    }
    for _, e := range horizEdges {
        if pos.row == e.row && pos.col >= e.col1 && pos.col <= e.col2 {
            return true
        }
    }

    // 2. Ray-cast: cast a ray to the RIGHT and count intersections with vertical edges.
    count := 0
    for _, e := range vertEdges {
        // Vertical edge at column e.col, spanning [e.row1, e.row2)
        // We want edges that cross the horizontal line at pos.row to the right of pos.col.
        if pos.col < e.col && pos.row >= e.row1 && pos.row < e.row2 {
            count++
        }
    }

    // Odd = inside, even = outside.
    return count%2 == 1
}

func calcArea(pos1, pos2 position) int {
	row1, row2 := pos1.row, pos2.row
	if row1 > row2 {
		row1, row2 = row2, row1
	}
	col1, col2 := pos1.col, pos2.col
	if col1 > col2 {
		col1, col2 = col2, col1
	}
	return (row2 - row1 + 1) * (col2 - col1 + 1)
}

func allEdgesAreValid(vertEdges [2]verticalEdge, horizEdges [2]horizontalEdge, allVertEdges []verticalEdge, allHorizEdges []horizontalEdge) bool {
	for _, ve := range vertEdges {
		if !pointIsInside(position{ve.row1, ve.col}, allVertEdges, allHorizEdges) {
			return false
		}

		for _, he := range allHorizEdges {
			if edgesIntersect(ve, he) {
				return false
			}
		}
	}

	for _, he := range horizEdges {
		if !pointIsInside(position{he.row, he.col1}, allVertEdges, allHorizEdges) {
			return false
		}

		for _, ve := range allVertEdges {
			if edgesIntersect(ve, he) {
				return false
			}
		}
	}

	return true
}

func edgesIntersect(vertEdge verticalEdge, horizEdge horizontalEdge) bool {
	vp1 := position{min(vertEdge.row1, vertEdge.row2), vertEdge.col}
	vp2 := position{row: max(vertEdge.row1, vertEdge.row2)}
	hp1 := position{horizEdge.row, min(horizEdge.col1, horizEdge.col2)}
	hp2 := position{col: max(horizEdge.col1, horizEdge.col2)}

	return hp1.col < vp1.col && hp2.col > vp1.col &&
		vp1.row < hp1.row && vp2.row > hp1.row
}
