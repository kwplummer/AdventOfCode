package main

import (
	"bufio"
	"fmt"
	"log"
	"os"
	"slices"
	"strconv"
)

// lmao, no pair type?
type pair struct {
	Left  int
	Right int
}

func main() {
	file, err := os.Open("../input/day1-test.txt")
	if err != nil {
		log.Fatal(err)
	}
	defer file.Close()
	occur := make(map[int]int)
	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		line := scanner.Text()
		val, err := strconv.Atoi(line)
		if err != nil {
			log.Fatal(err)
		}
		occur[val]++
	}
	pairs := make([]pair, 0)
	for val, count := range occur {
		pairs = append(pairs, pair{Left: val, Right: count})
	}
	// Sort highest to lowest, using second part of pair
	slices.SortFunc(pairs, func(l, r pair) int {
		return r.Right - l.Right
	})
	fmt.Printf("Part 1: %d\n", pairs[0].Left*pairs[1].Left*pairs[2].Left)
	fmt.Printf("Part 2: %d\n", pairs[len(pairs)-1].Left*pairs[len(pairs)-2].Left*pairs[len(pairs)-3].Left)
}
