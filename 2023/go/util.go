package main

import (
	"bufio"
	"fmt"
	"os"
)

func readFileLines(path string, callback func(string)) error {
	file, err := os.Open(path)
	if err != nil {
		return err
	}
	defer file.Close()

	scanner := bufio.NewScanner(file)

	for scanner.Scan() {
		line := scanner.Text()
		callback(line)
	}

	if err := scanner.Err(); err != nil {
		return err
	}

	return nil
}

func printEqualityTest[T comparable](expected, actual T) {
	fmt.Printf("Expected: %v, Actual: %v, Equal: %v\n", expected, actual, expected == actual)
}
