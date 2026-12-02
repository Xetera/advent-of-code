package main

import (
	"bufio"
	"fmt"
	"log"
	"os"
	"slices"
)

func next(at int, to int) int {
	if at >= to {
		n := 6 - (at - to)
		return n
	} else {
		return to - at
	}
}

func solve(tape []int) int {
	at := 0
	out := 0
	for _, to := range tape {
		moved := next(at, to)
		out += moved
		at = (at + moved) % 6
	}
	return out
}

func optimize(tape []int) {
	slices.SortFunc(tape, func(i, j int) int {
		if i == 0 {
			return -1
		}
		return j - i
	})
}

func main() {
	file, err := os.Open("inputs/day2.txt")
	if err != nil {
		log.Fatal(err)
	}
	scanner := bufio.NewScanner(file)
	tape := make([]int, 0, 1000)
	scanner.Scan()
	for _, byte := range scanner.Bytes() {
		var char int
		switch byte {
		case 'r':
			char = 0
			break
		case 'o':
			char = 1
			break
		case 'y':
			char = 2
			break
		case 'g':
			char = 3
			break
		case 'b':
			char = 4
			break
		case 'v':
			char = 5
			break
		}
		tape = append(tape, char)
	}
	if err := scanner.Err(); err != nil {
		log.Fatal(err)
	}
	// tape = []int{5, 4, 3, 2, 1, 0}
	// tape = []int{5, 0, 5, 3, 5, 4}

	one := solve(tape)
	fmt.Println("one", one)
	optimize(tape)
	two := solve(tape)
	fmt.Println("two", two)
}
