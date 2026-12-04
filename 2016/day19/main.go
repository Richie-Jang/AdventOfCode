package main

import "fmt"

func solve_part1(n int) int {
	if n == 1 {
		return 0
	}
	return (solve_part1(n-1) + 2) % n
}

func main() {
	v := solve_part1(3004953)
	fmt.Println("part1 solve: ", v)
}
