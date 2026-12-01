package main

import (
	"bufio"
	"cmp"
	"fmt"
	"log"
	"maps"
	"os"
	"slices"
	"strconv"
)

func main() {
	file, err := os.Open("inputs/day1.txt")
	if err != nil {
		log.Fatal(err)
	}
	scanner := bufio.NewScanner(file)
	freq := make(map[int]int)

	for scanner.Scan() {
		digit, err := strconv.Atoi(scanner.Text())
		if err != nil {
			log.Fatal(err)
		}
		freq[digit]++
	}

	if err := scanner.Err(); err != nil {
		log.Fatal(err)
	}

	keys := slices.SortedFunc(maps.Keys(freq), func(a, b int) int {
		return cmp.Compare(freq[b], freq[a])
	})
	one := keys[:3]
	fmt.Println(product(one))
	two := keys[len(keys)-3:]
	fmt.Println(product(two))
}

func product(arr []int) int {
	num := 1
	for _, kv := range arr {
		num *= kv
	}
	return num
}
