package aoc

import (
	"bufio"
	"fmt"
	"io"
	"log"
	"os"
	"runtime/pprof"
)

func PrintAnswer[T comparable](label string, expected T, actual T) {
	fmt.Printf("%s: Expected: %v, Actual: %v, Correct: %v\n", label, expected, actual, expected == actual)
}

func Must0(err error) {
	if err != nil {
		panic(err)
	}
}

func Must1[T any](x T, err error) T {
	if err != nil {
		panic(err)
	}
	return x
}

func InputPath(day int) string {
	if len(os.Args) > 1 {
		return os.Args[1]
	}
	path := fmt.Sprintf("../../input/day%d.txt", day)
	if _, err := os.Stat(path); err == nil {
		return path
	}
	path = fmt.Sprintf("../input/day%d.txt", day)
	if _, err := os.Stat(path); err == nil {
		return path
	}
	panic("Could not determine input path")
}

func ReadLines(r io.Reader, callback func(lineNum int, line string)) error {
	sc := bufio.NewScanner(r)
	lineNum := 0
	for sc.Scan() {
		callback(lineNum, sc.Text())
		lineNum++
	}
	return sc.Err()
}

func ReadStdinLines(callback func(lineNum int, line string)) error {
	return ReadLines(os.Stdin, callback)
}

func ReadFileLines(path string, callback func(lineNum int, line string)) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()
	return ReadLines(f, callback)
}


var profFile *os.File

func StartProfiling() {
	var err error
	profFile, err = os.Create("cpu.prof")
	if err != nil {
		log.Fatal(err)
	}

	if err := pprof.StartCPUProfile(profFile); err != nil {
		log.Fatal(err)
	}
}

func StopProfiling() {
	pprof.StopCPUProfile()
	// if profFile != nil {
	// 	log.Println("closing file")
	// 	profFile.Close()
	// 	profFile = nil
	// }
	log.Println("Profiling complete. View profile with: go tool pprof -top cpu.prof")
}
