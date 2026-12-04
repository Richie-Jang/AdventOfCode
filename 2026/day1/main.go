package main

import (
	"bufio"
	"fmt"
	"os"
	"slices"
)

type Counter struct {
	value int
	count int
}

func main() {
	f, er := os.Open("input.txt")
	if er != nil {
		panic(er.Error())
	}
	defer f.Close()
	br := bufio.NewReader(f)
	count_map := make(map[int]int)
	inp := 0
	for {
		_, er := fmt.Fscan(br, &inp)

		if er != nil {
			break
		}

		if v, ok := count_map[inp]; ok {
			count_map[inp] = v + 1
		} else {
			count_map[inp] = 1
		}
	}

	arr := make([]Counter, 0, len(count_map))
	for k, v := range count_map {
		arr = append(arr, Counter{k, v})
	}
	// sort
	slices.SortFunc(arr, func(a, b Counter) int {
		return b.count - a.count
	})
	candidates := arr[0:3]
	result := candidates[0].value * candidates[1].value * candidates[2].value
	fmt.Printf("part1: %d\n", result)

	// part2
	arr_part2 := arr[len(arr)-3:]
	result2 := arr_part2[0].value * arr_part2[1].value * arr_part2[2].value
	fmt.Printf("part2: %d\n", result2)
}
