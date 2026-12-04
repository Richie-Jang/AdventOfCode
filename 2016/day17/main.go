package main

import "fmt"

const inp = ".^^..^...^..^^.^^^.^^^.^^^^^^.^.^^^^.^^.^^^^^^.^...^......^...^^^..^^^.....^^^^^^^^^....^^...^^^^..^"

//const inp = ".^^.^.^^^^"

func make_newline(s string) string {
	return "." + s + "."
}

func check_count(s string) int {
	res := 0
	for i := 0; i < len(s); i++ {
		if s[i] == '.' {
			res++
		}
	}
	return res
}

func solve_part1(row int) {
	line := inp
	sets := make(map[string]any)
	sets["^^."] = nil
	sets[".^^"] = nil
	sets["^.."] = nil
	sets["..^"] = nil
	nline := ""
	sum := 0
	for i := 0; i < row; i++ {
		//fmt.Println(line)
		line = make_newline(line)
		nline = ""
		for j := 0; j < len(line)-2; j++ {
			ck := line[j : j+3]
			if _, ok := sets[ck]; ok {
				nline += "^"
			} else {
				nline += "."
			}
		}
		sum += check_count(line) - 2
		line = nline
	}

	fmt.Println("Part 1: ", sum)
	clear(sets)
}

func main() {
	solve_part1(400_000)
}
