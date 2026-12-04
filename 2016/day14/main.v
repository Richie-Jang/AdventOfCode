module main

import crypto.md5

fn get_hash(s string) string {
	return md5.hexhash(s)
}

fn get_hash2(inp string) string {
	mut k := inp
	for _ in 1..2017+1 {
		k = get_hash(k)
	}
	return k
}

fn check_3times(s string) (bool, u8) {
	mut st := s[0]
	mut idx := 1
	mut mcount := 1
	for idx < s.len {
		v := s[idx]
		if st == v {
			mcount++
		} else {
			/*if mcount == 3 {
				return true, st
			}*/
			mcount = 1
			st = v
		}
		if mcount == 3 {
			return true, st
		}
		
		idx++
	}
	return mcount == 3, st
}

fn check_5times(s string, v u8) bool {
	mut st := s[0]
	mut idx := 0
	mut mcount := 0
	for idx < s.len {
		st = s[idx]
		if st != v {
			mcount = 0
		} else {
			mcount++
		}
		if mcount == 5 {
			return true
		}
		idx++
	}
	return false
}

fn solve_part1(inp string) {
	mut count1 := 0
	mut res_index := 0
	mut cache := map[int]string{}
	defer {
		cache.clear()
	}
	for {
		se := inp+count1.str()
		mut hash := ''
		if count1 !in cache {
			cache[count1] = get_hash(se)
		}
		hash = cache[count1]
		ok, v := check_3times(hash)
		if !ok {
			count1++
			continue
		}
		//println('search[$count1]: $hash, 3times : ${v.ascii_str()}')
		// next search
		mut hash2 := ''
		for i := 1; i <= 1000; i++ {
			c2 := count1 + i
			if c2 !in cache {
				cache[c2] = get_hash(inp+c2.str())
			}
			hash2 = cache[c2]
			if check_5times(hash2, v) {
				res_index++
				println('found ==> [$res_index] : $count1, $c2, $hash, [${v.ascii_str()}], $hash2')
				break
			}
		}

		if res_index == 64 {
			println('part1 Result found: $count1')
			return
		}
		count1++
	}
	println('not found')
}

fn solve_part2(inp string) {
	mut count1 := 0
	mut res_index := 0
	mut cache := map[int]string{}
	defer {
		cache.clear()
	}
	for {
		se := inp+count1.str()
		mut hash := ''
		if count1 !in cache {
			cache[count1] = get_hash2(se)
		}
		hash = cache[count1]
		ok, v := check_3times(hash)
		if !ok {
			count1++
			continue
		}
		//println('search[$count1]: $hash, 3times : ${v.ascii_str()}')
		// next search
		mut hash2 := ''
		for i := 1; i <= 1000; i++ {
			c2 := count1 + i
			if c2 !in cache {
				cache[c2] = get_hash2(inp+c2.str())
			}
			hash2 = cache[c2]
			if check_5times(hash2, v) {
				res_index++
				println('found ==> [$res_index] : $count1, $c2, $hash, $hash2')
				break
			}
		}

		if res_index == 64 {
			println('part2 Result found: $count1')
			return
		}
		count1++
	}
	println('not found')
}

fn main() {
	//solve_part1('abc')
	//solve_part1('ihaygndm')
	//println(get_hash2('abc'))
	//solve_part2('abc')
	solve_part2('ihaygndm')
}
