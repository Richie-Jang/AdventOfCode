module main

fn print_grid(g [][]i64) {
	for i in 0 .. g.len {
		println(g[i])
	}
}

fn find_value(gr int, gc int) ?i64 {
	mut r := 1
	mut c := 1
	mut st := i64(20151125)
	for {
		if r == gr && c == gc {
			return st
		}
		st = (st * 252533) % 33554393
		r--
		c++
		if r <= 0 {
			r = c
			c = 1
		}
	}
	return none
}

fn solve_part1() {	
	row := 3010
	col := 3019
	v := find_value(row, col) or {panic(err)}
	println(v)
}

fn main() {
	solve_part1()
}
