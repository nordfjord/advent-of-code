package main

import (
	"bufio"
	"fmt"
	"io"
	"os"
	"strings"
	"time"
)

const pattern = "roygbv"
const colorCount = len(pattern)

// distance counts forward steps, including a full turn for the same color.
func distance(from, to int) int {
	steps := to - from
	if steps <= 0 {
		steps += colorCount
	}
	return steps
}

func solve(line string) (int, int) {
	var counts [colorCount]int
	current := 0
	part1 := 0
	for i := 0; i < len(line); i++ {
		next := strings.IndexByte(pattern, line[i])
		part1 += distance(current, next)
		counts[next]++
		current = next
	}

	current = 0
	part2 := counts[current] * colorCount
	// The farthest forward match is the first available color going backward.
	// Once reached, all remaining copies of that color take a full turn each.
	for next := colorCount - 1; next > 0; next-- {
		if counts[next] == 0 {
			continue
		}
		part2 += distance(current, next) + (counts[next]-1)*colorCount
		current = next
	}
	return part1, part2
}

func main() {
	started := time.Now()
	reader := bufio.NewReader(os.Stdin)
	line, err := reader.ReadString('\n')
	if err != nil && err != io.EOF {
		panic(err)
	}
	part1, part2 := solve(line)

	fmt.Printf("Part 1: %d\n", part1)
	fmt.Printf("Part 2: %d\n", part2)

	ms := float64(time.Since(started)) / float64(time.Millisecond)
	fmt.Printf("Execution time: %.3fms\n", ms)
}
