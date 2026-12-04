val input_line = """1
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

def combination(list: List[Long], n: Int): List[List[Long]] = {
    if n == 0 then List(Nil)
    else list match {
        case Nil => Nil
        case x::t =>
            combination(t, n-1).map(y => x::y) ++ combination(t, n)
    }
}

@main def solve_part1(): Unit = {
    val inp = input_line.split("\n").map(a => a.trim.toLong).reverse.toList
    val total = inp.sum
    val target: Long = total / 3
    val max_chose = inp.length / 3
    var select_num = 2
    val bk = scala.util.control.Breaks()
    var res: Long = Long.MaxValue
    bk.breakable {
        while true do {
            val comb = combination(inp, select_num).filter(a => a.sum == target)
                .filter{ a => 
                    val v = a.product
                    if v < res then {
                        res = v
                        true
                    } else {
                        false
                    } 
                }
            select_num += 1
            if select_num >= max_chose then bk.break()
        }
    }
    println(res)
}

@main def solve_part2(): Unit = {
    val inp = input_line.split("\n").map(a => a.trim.toLong).reverse.toList
    val total = inp.sum
    val target: Long = total / 4
    val max_chose = inp.length / 4
    var select_num = 4
    println(s"total: $total, target: $target, max_chose: $max_chose") 
    val bk = scala.util.control.Breaks()
    var res: Long = Long.MaxValue
    bk.breakable {
        while true do {
            val comb = combination(inp, select_num).filter(a => a.sum == target)
                .filter{ a => 
                    val v = a.product
                    if v < res then {
                        res = v
                        true
                    } else {
                        false
                    } 
                }
            select_num += 1
            if select_num >= max_chose then bk.break()
        }
    }
    println(res)
}
