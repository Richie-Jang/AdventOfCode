import std/strutils
import std/sequtils
import std/algorithm
import std/math

let input = """1
2
3
7
11
13
17
19
23
31
37
41
43
47
53
59
61
67
71
73
79
83
89
97
101
103
107
109
113"""

proc combination(arr: seq[int64], count: int): seq[seq[int64]] = 
    if count == 0:
        return @[newSeq[int64]()] 
    if arr.len == 0:
        return @[]
    let x = arr[0]
    let t = arr[1..^1]
    let withhead = combination(t, count-1)
        .mapIt(concat(@[x], it))
    let without = combination(t, count)
    return withhead & without

let inp = block: 
    let v = input.split("\n").map(proc(x: string): int64 = 
        let a = x.strip(leading = false)
        result = parseInt(a))
    sorted(v, Descending)

proc solve_part1() =
    echo "part 1"
    let total = inp.foldl(a + b)
    echo "total ", total
    let target = total div 3
    echo "target ", target
    let maxlen = int(inp.len / 3)

    var count = 4
    var min_eq = high(int64)
    while true:
        let v = combination(inp, count)
        for a in v.filterIt(sum(it) == target):
            let g = prod(a)
            if g >= min_eq: continue
            if g < min_eq:
                min_eq = g
        inc(count)
        if count >= maxlen: 
            break
    #
    echo "result: ", min_eq

proc solve_part2() =
    echo "part 2"
    let total = sum(inp)
    echo "total ", total
    let target = total div 4
    echo "target ", target
    let maxlen = int(inp.len / 4)
    echo "maxlen ", maxlen
    var count = 4
    var min_eq = high(int64)

    while true:
        let v = combination(inp, count)
        for a in v.filterIt(sum(it) == target):
            let g = prod(a)
            if g >= min_eq: continue
            if g < min_eq:
                min_eq = g
        inc(count)
        if count >= maxlen: 
            break
    #
    echo "result: ", min_eq

solve_part1()
solve_part2()
