package main

import (
	"bufio"
	"fmt"
	"os"
)

type pos struct {
	r, c int
}

var dirs = []pos{
	{-1, -1}, {-1, 0}, {-1, 1},
	{0, -1},           {0, 1},
	{1, -1},  {1, 0},  {1, 1},
}

func main() {
	grid := readGrid()
	h := len(grid)
	if h == 0 {
		fmt.Println("Part 1: 0")
		fmt.Println("Part 2: 0")
		return
	}
	w := len(grid[0])

	// hasPaper: which cells initially contain '@'
	hasPaper := make([][]bool, h)
	deg := make([][]int, h) // neighbor counts (degree in the 8-neighbor graph)
	for i := range hasPaper {
		hasPaper[i] = make([]bool, w)
		deg[i] = make([]int, w)
	}

	totalPaper := 0
	for r := 0; r < h; r++ {
		for c := 0; c < w; c++ {
			if grid[r][c] == '@' {
				hasPaper[r][c] = true
				totalPaper++
			}
		}
	}

	// Precompute degrees (number of neighboring '@')
	for r := 0; r < h; r++ {
		for c := 0; c < w; c++ {
			if !hasPaper[r][c] {
				continue
			}
			count := 0
			for _, d := range dirs {
				nr, nc := r+d.r, c+d.c
				if nr < 0 || nr >= h || nc < 0 || nc >= w {
					continue
				}
				if hasPaper[nr][nc] {
					count++
				}
			}
			deg[r][c] = count
		}
	}

	// Part 1: count papers with degree < 4
	part1 := 0
	for r := 0; r < h; r++ {
		for c := 0; c < w; c++ {
			if hasPaper[r][c] && deg[r][c] < 4 {
				part1++
			}
		}
	}

	// Part 2: iterative removal of nodes with degree < 4
	// This is basically computing the 4-core of the 8-neighbor graph.
	removed := make([][]bool, h)
	curDeg := make([][]int, h)
	for i := 0; i < h; i++ {
		removed[i] = make([]bool, w)
		curDeg[i] = make([]int, w)
		copy(curDeg[i], deg[i])
	}

	queue := make([]pos, 0)
	// Initialize queue with all initially accessible rolls
	for r := 0; r < h; r++ {
		for c := 0; c < w; c++ {
			if hasPaper[r][c] && curDeg[r][c] < 4 {
				queue = append(queue, pos{r, c})
			}
		}
	}

	removedCount := 0
	for len(queue) > 0 {
		// pop front
		p := queue[0]
		queue = queue[1:]

		r, c := p.r, p.c
		if !hasPaper[r][c] || removed[r][c] {
			continue
		}

		// Remove this roll
		removed[r][c] = true
		removedCount++

		// Update neighbors' degrees
		for _, d := range dirs {
			nr, nc := r+d.r, c+d.c
			if nr < 0 || nr >= h || nc < 0 || nc >= w {
				continue
			}
			if !hasPaper[nr][nc] || removed[nr][nc] {
				continue
			}
			curDeg[nr][nc]--
			if curDeg[nr][nc] == 3 { // just dropped below 4
				queue = append(queue, pos{nr, nc})
			}
		}
	}

	part2 := removedCount

	fmt.Println("Part 1:", part1)
	fmt.Println("Part 2:", part2)
}

func readGrid() []string {
	sc := bufio.NewScanner(os.Stdin)
	var lines []string
	for sc.Scan() {
		line := sc.Text()
		if line == "" {
			continue
		}
		lines = append(lines, line)
	}
	if err := sc.Err(); err != nil {
		panic(err)
	}
	return lines
}

