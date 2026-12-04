module main

import os
import regex

fn load_data(istest bool) (map[int][][]int, map[int]string) {
	filename := if istest {'test.txt'} else {'input.txt'}
	lines := os.read_lines(filename) or { panic(err) }

	mut nmap := map[int][][]int{}
	mut basemap := map[int]string{}

	mut inmap := &nmap
	mut ibasemap := &basemap

	parse_line := fn [mut inmap, mut ibasemap] (s string) {
		s1 := s.split(': ')
		num := s1[0].int()
		s2 := s1[1].trim_space()
		if s2.contains('"') {
			mut rg := regex.regex_opt(r'(\w)') or { panic(err) }
			vr := rg.find_all_str(s2)
			if vr.len > 0 {				
				unsafe { ibasemap[num] = vr[0] }
			}
		} else {
			s3 := s2.split('|')
			mut rg := regex.regex_opt(r'(\d+)') or { panic(err)}
			for s4  in s3 {
				vr := rg.find_all_str(s4.trim_space())	
				unsafe {
					inmap[num] << vr.map(it.int())
				}
			}
		}
		
	}

	mut isheader := true
	for l in lines {
		if l == '' {
			isheader = false
			continue
		}		
		if isheader {
			parse_line(l)
		} else {

		}
	}

	return nmap, basemap
}

fn solve_part1(mut imap map[int][][]int, mut bmap map[int]string) {
	mut vals := imap[0][0]
	for {
		if vals.len == 0 {
			break
		}
		cur := vals.pop()
		if cur in bmap {
			g := bmap[cur]
			
		} else {
			vals.prepend(cur) 
		}
	}
}

fn main() {

	mut a, mut b := load_data(true)
	println(a)
	println(b)


}
