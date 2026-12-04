module main

import math

struct Disc {
	index int
	count int
mut:
	is_start bool 
	pos int
}

fn (mut d Disc)turn() {
	if !d.is_start {
		d.pos += d.index + 1
		d.is_start = true		
	} else {
		d.pos += 1
	}
	d.pos = int(math.mod(d.pos, d.count))
}

fn main() {
	mut slots := [
		Disc{0, 17, false, 1},
		Disc{1, 7,  false, 0 },
		Disc{2, 19, false, 2},
		Disc{3, 5,  false, 0},
		Disc{4, 3,  false, 0},
		Disc{5, 13, false, 5},
		Disc{6, 11, false, 0}	
	]

	mut count := 0
	for {
		for i in 0..slots.len {
			slots[i].turn()
		}
		//println("${slots.map(it.pos.str()).join(" ")}")
		if slots.all(|x| x.pos == 0) {
			break
		}
		count += 1
	}

	println(count)
}
