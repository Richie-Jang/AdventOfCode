module main

fn dragon_curve(mut a []u8) {
	mut b := a.clone().reverse()
	b = b.map(if it == u8(1) { u8(0) } else { u8(1) })
	a << u8(0)
	a << b
}

fn convert_bytes(s string) []u8 {
	return s.bytes().map(it - '0'[0])
}

fn check_sum(arr []u8) []u8 {
	mut res := []u8{}
	for i := 0; i < arr.len; i += 2 {
		a := arr[i]
		b := arr[i+1]
		if a == b {
			res << u8(1)
		} else {
			res << u8(0)
		}
	}
	return res
}

fn solve_part1(target int, initstr string) {
	mut arr := convert_bytes(initstr)
	for arr.len < target {
		dragon_curve(mut arr)		
	}
	println('out : ${arr.map(it.str()).join('')}')
	arr = arr[0..target].clone()
	for {
		cs := check_sum(arr)
		if cs.len % 2 == 0 {
			arr = cs.clone()			
		} else {
			println('out : ${cs.map(it.str()).join('')}')
			break
		}
	}
}

fn main() {
	input := '00111101111101000'
	solve_part1(35651584, input)
}
