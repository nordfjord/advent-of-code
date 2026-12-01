package main

import (
	"bufio"
	"fmt"
	"os"
	"slices"
	"strconv"
	"time"
)

type kv struct {
	k int
	v int
}

func mulk(kvs []kv) int {
	result := 1
	for _, x := range kvs {
		result = result * x.k
	}
	return result
}

func main() {
	started := time.Now()
	reader := bufio.NewScanner(os.Stdin)
	counts := make(map[int]int)
	for reader.Scan() {
		line := reader.Text()
		x, _ := strconv.Atoi(line)
		curr, ok := counts[x]
		if !ok {
			counts[x] = 1
		} else {
			counts[x] = curr + 1
		}
	}

	kvs := make([]kv, 0, len(counts))
	for k, v := range counts {
		kvs = append(kvs, kv{k, v})
	}

	slices.SortFunc(kvs, func(a, b kv) int {
		return b.v - a.v
	})

	fmt.Printf("Part 1: %d\n", mulk(kvs[0:3]))
	fmt.Printf("Part 2: %d\n", mulk(kvs[len(kvs)-3:]))
	ms := float64(time.Since(started)) / float64(time.Millisecond)
	fmt.Printf("Execution time: %.3fms\n", ms)
}
