module main

import crypto.md5
import datatypes

type DoorSet = datatypes.Set[u8]

fn make_doorset() DoorSet {
	mut res := DoorSet{}
	ar := ['b','c','d','e','f'].map(|x| x[0])
	res.add_all(ar)
	return res
}

fn get_pass(v string) string {
	return md5.hexhash(v)[0..4]
}

struct Pos {
mut:
	x i32
	y i32
}

fn (p Pos)hash() int {
	return p.x * 13 ^ 3 + p.y
}

struct Posv {
	pos Pos
	v string
}

fn (p Posv)to_str() string {
	return 'x:${p.pos.x} y:${p.pos.y} add:${p.v}'
}

// up, down, left, right
fn check_dirs(v string, doorset DoorSet, p Pos, adstr string) []Posv {	
	mut res := []Posv{} 
	for i in 0 .. 4 {
		mut pp := p
		mut astr := ''
		vv := v[i]
		is_in := doorset.exists(vv)
		if !is_in {
			continue
		}
		match i {
			0 {
				pp.y -= 1
				astr = 'U'
			}
			1 {
				pp.y += 1
				astr ='D'
			}
			2 {
				pp.x -= 1
				astr = 'L'
			}
			else {
				pp.x += 1
				astr = 'R'
			}
		}
		if pp.x < 0 || pp.x > 3 || pp.y < 0 || pp.y > 3 { continue }
		res << Posv{pos: pp, v: adstr + astr}
	}
	return res
}


fn solve_part1() {
	starter := 'pvhmgsws'
	mut q := datatypes.DoublyLinkedList[Posv]{}
	ds := make_doorset()
	q.push_back(Posv{pos: Pos{x:0, y:0}, v:''})
	//mut vs := datatypes.Set[int]{}
	//vs.add(Pos{x:0, y:0}.hash())
	mut shortpathcount := max_i32 
	for q.len() > 0 {
		p := q.pop_front() or { println('empty'); return }
		if p.v.len >= shortpathcount {
			continue
		}
		println('Out: ${p.to_str()}')
		if p.pos.x == 3 && p.pos.y == 3 {
			if shortpathcount > p.v.len {
				println('Found : ${p.v}')
			}
			break
		}
		code := get_pass(starter+p.v)
		println('code: $code')
		dirs := 
			check_dirs(code, ds, p.pos, p.v)
		for d in dirs { 
			q.push_back(d)
			println('	in: ${d.to_str()}')
			//vs.add(d.pos.hash())
		}
	}
}

fn solve_part2() {
	starter := 'pvhmgsws'
	mut q := datatypes.DoublyLinkedList[Posv]{}
	ds := make_doorset()
	q.push_back(Posv{pos: Pos{x:0, y:0}, v:''})
	//mut vs := datatypes.Set[int]{}
	//vs.add(Pos{x:0, y:0}.hash())
	mut res := 0
	for q.len() > 0 {
		p := q.pop_front() or { println('empty'); return }
		if p.pos.x == 3 && p.pos.y == 3 {
			if res < p.v.len {
				res = p.v.len
			}
			continue
		}
		code := get_pass(starter+p.v)
		dirs := 
			check_dirs(code, ds, p.pos, p.v)
		for d in dirs { 
			q.push_back(d)
		}
	}
	println("res: $res")
}

struct T2[X,Y] {
	a X
	b Y
}

fn gen_t2(a int, b string) (int, string) {
	return a,b
}

fn main() {

	solve_part2()
}