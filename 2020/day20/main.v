module main

import os

struct LoadOpt {
	istest bool = true
}

struct Tile {
	num   int
	data  [10]string
	edges []string
}

fn load_data(opt LoadOpt) []Tile {
	filename := if opt.istest { 'test.txt' } else { 'input.txt' }
	lines := os.read_file(filename) or { panic(err) }.split('\r\n\r\n')

	mut res := []Tile{}

	get_num := fn (s string) int {
		v := s.split(' ')[1]
		return v[..(v.len - 1)].int()
	}

	for ls in lines.map(it.trim_space_right()) {
		l1 := ls.split('\n').map(it.trim_space_right())
		mut ndata := [10]string{}
		for i in 0 .. 10 {
			ndata[i] = l1[i + 1]
		}
		res << Tile{
			num:   get_num(l1[0])
			data:  ndata
			edges: make_edges(ndata[..])
		}
	}
	return res
}

fn make_edges(ds []string) []string {
	mut res := []string{}
	res << ds[0]
	mut a1 := []u8{}
	mut a2 := []u8{}
	for i in 0 .. 10 {
		a1 << ds[i][0]
		a2 << ds[i][9]
	}
	res << a1.bytestr()
	res << a2.bytestr()
	res << ds[9]
	// rotate and flip
	res << res[0].reverse()
	res << res[1].reverse()
	res << res[2].reverse()
	res << res[3].reverse()
	return res
}

fn check_matching(t1 Tile, t2 Tile) []string {
	mut res := []string{}
	for e1 in t1.edges {
		for e2 in t2.edges {
			if e1 == e2 {
				res << e1
			}
		}
	}
	return res
}

fn solve_part1(istest bool) {
	tiles := load_data(istest: istest)

	mut mnums := map[int][]string{}
	for i, t1 in tiles {
		for j := i + 1; j < tiles.len; j++ {
			t2 := tiles[j]
			mats := check_matching(t1, t2)
			if mats.len > 0 {
				mnums[t1.num] << mats[0]
				mnums[t2.num] << mats[0]
			}
		}
	}
	mut sum := u64(1)
	for k, v in mnums {
		if v.len == 2 {
			sum *= u64(k)
		}
	}
	println('solve part1: ${sum}')
}

fn main() {
	solve_part1(false)
}
