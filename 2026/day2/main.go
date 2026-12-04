package main

import (
	"fmt"
	"os"
)

type Item struct {
	nextPos  rune
	distance int
}

// part2
func main() {

	line, er := os.ReadFile("input.txt")
	if er != nil {
		panic(er)
	}

	//line := "roygbvroygbvroygbv"

	inp_count_map := make(map[rune]int)
	for _, b := range string(line) {
		if _, ok := inp_count_map[b]; !ok {
			inp_count_map[b] = 0
		}
		inp_count_map[b]++
	}

	// "roygbv"
	order_map := make(map[rune][]Item)
	// r
	order_map['r'] = []Item{{'r', 6}, {'v', 5}, {'b', 4}, {'g', 3}, {'y', 2}, {'o', 1}}
	order_map['o'] = []Item{{'o', 6}, {'r', 5}, {'v', 4}, {'b', 3}, {'g', 2}, {'y', 1}}
	order_map['y'] = []Item{{'y', 6}, {'o', 5}, {'r', 4}, {'v', 3}, {'b', 2}, {'g', 1}}
	order_map['g'] = []Item{{'g', 6}, {'y', 5}, {'o', 4}, {'r', 3}, {'v', 2}, {'b', 1}}
	order_map['b'] = []Item{{'b', 6}, {'g', 5}, {'y', 4}, {'o', 3}, {'r', 2}, {'v', 1}}
	order_map['v'] = []Item{{'v', 6}, {'b', 5}, {'g', 4}, {'y', 3}, {'o', 2}, {'r', 1}}

	cur_pos := 'r'
	res := 0

	search_next_pos := func(p rune) (rune, int) {
		arr := order_map[p]
		for _, n := range arr {
			if count, ok := inp_count_map[n.nextPos]; ok {
				// minus
				if count == 0 {
					delete(inp_count_map, n.nextPos)
					continue
				}
				inp_count_map[n.nextPos]--
				return n.nextPos, n.distance
			}
		}
		return 0, 0
	}

	step := len(line)

	for step > 0 {
		n_pos, dist := search_next_pos(cur_pos)
		if dist == 0 {
			break
		}
		res += dist
		cur_pos = n_pos
		step--
	}
	fmt.Println(res)
}
