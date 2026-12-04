module main

import datatypes

fn solve_part1(n int) {
	mut dq := datatypes.DoublyLinkedList[int]{}
	for i in 1 .. n + 1 {
		dq.push_back(i)
	}
	for {
		l := dq.len()
		if l == 1 {
			break
		}
		p := dq.pop_front() or { panic(err) }
		_ = dq.pop_front() or { panic(err) }
		dq.push_back(p)
	}
	println('solve part1 : ${dq.pop_front() or { panic(err) }}')
}

fn solve_part2(n int) {
	mut leftq := datatypes.DoublyLinkedList[int]{}
	mut rightq := datatypes.DoublyLinkedList[int]{}
	half := n / 2 + 1
	for i in 1 .. half + 1 {
		leftq.push_back(i)
	}
	for i in half + 1 .. n + 1 {
		rightq.push_front(i)
	}

	mut res := 0
	for {
		mut ll := leftq.len()
		mut lr := rightq.len()
		if ll == 0 {
			res = rightq.pop_back() or { panic(err) }
			break
		}
		if lr == 0 {
			res = leftq.pop_back() or { panic(err) }
			break
		}
		if ll > lr {
			_ = leftq.pop_back() or { panic(err) }
			ll--
		} else {
			_ = rightq.pop_back() or { panic(err) }
			lr--
		}

		if ll == 0 {
			res = rightq.pop_back() or { panic(err) }
			break
		}
		if lr == 0 {
			res = leftq.pop_back() or { panic(err) }
			break
		}

		leftq.push_back(rightq.pop_back() or { panic(err) })
		rightq.push_front(leftq.pop_front() or { panic(err) })
	}

	println('solve part2 : ${res}')
}

fn main() {
	my_input := 3004953
	solve_part1(my_input)
	solve_part2(my_input)
}
