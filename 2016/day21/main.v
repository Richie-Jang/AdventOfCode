module main

import math
import os
import io
import regex
import toml.input

fn swap_pos(mut dl []u8, a int, b int) {
	dl[a], dl[b] = dl[b], dl[a]
}

fn swap_letter(mut dl []u8, a u8, b u8) {
	a1 := dl.index(a)
	b1 := dl.index(b)
	swap_pos(mut dl, a1, b1)
}

fn reverse(mut dl []u8, a int, b int) {
	if a == b {
		return
	}
	swap_pos(mut dl, a, b)
	reverse(mut dl, a+1, b-1)
}

fn rotate_shift(mut dl []u8, n int) {
	if n == 0 {
		return
	}
	mut ndl := []u8{}
	n2 := math.abs(n) % (dl.len)
	if n < 0 {
		ndl << dl[n2..]
		ndl << dl[0..n2]
	} else {
		ndl << dl[dl.len-n2..]
		ndl << dl[0..dl.len-n2]
	}
	dl = unsafe { ndl }
}

fn move_pos(mut dl []u8, a int, b int) {
	mut ndl := []u8{}
	mover := dl[a]
	if a < b {
		ndl << dl[0..a]
		ndl << dl[a+1..b+1]
		ndl << mover
		ndl << dl[b+1..]
	} else {
		ndl << dl[0..b]
		ndl << mover
		ndl << dl[b..a]
		ndl << dl[a+1..]
	}
	dl = unsafe { ndl }
}

fn rotate_letter(mut dl []u8, n u8) {
	mut v := dl.index(n)
	if v >= 4 {
		v += 2
	} else {
		v += 1
	}
	rotate_shift(mut dl, v)
}

enum Oper {
	swap_pos
	swap_letter
	reverse
	rotate_shift
	move_pos
	rotate_letter
}

fn test_part1() {
	input := 'abcde'
	mut dl  := input.bytes()

	swap_pos(mut dl, 4, 0)
	swap_letter(mut dl, 'd'[0], 'b'[0])
	reverse(mut dl, 0, 4)
	rotate_shift(mut dl, -1)
	move_pos(mut dl, 1, 4)
	move_pos(mut dl, 3, 0)
	rotate_letter(mut dl, 'b'[0])
	rotate_letter(mut dl, 'd'[0])
	print_dl(dl)
}

struct Inp {
	oper Oper
	is_index bool
	a int
	b int
}

struct RegexCollect {

}

fn parse_line(s string) Inp {
	mut rot1 := regex.regex_opt(r'rotate base on position of leter (\w)') or { panic(err)}
	mut swap1 := regex.regex_opt()
}

fn solve_part1() {
	f := os.open('input.txt') or { panic(err)}
	mut bf := io.new_buffered_reader(reader: f)
	mut l := ''
	for {
		l = bf.read_line() or { break }

	}
}

fn print_dl(dl []u8) {
	println(dl.bytestr())
}

fn main() {
	solve_part1()
}
