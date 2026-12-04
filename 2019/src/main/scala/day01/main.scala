package day01

val input = raw"src/main/resources/day01/input.txt"
def get_inputs(): List[Int] = scala.io.Source.fromFile(input).getLines()
    .map(_.toInt).toList

@main def solve_part1(): Unit = {
    val inputs = get_inputs()
    val res = inputs.map{ v => v / 3 - 2 }
        .foldLeft(0L)((acc,v) => acc + v) 
    println(res)
}

@main def solve_part2(): Unit = {
    def get_fule_all(v: Long, acc: Long):Long = {
        val g = v / 3 - 2L
        if g <= 0 then acc
        else get_fule_all(g, acc + g)
    }

    println(s"14 => ${get_fule_all(14, 0)}")
    println(s"1969 => ${get_fule_all(1969, 0)}")
    println(s"100756 => ${get_fule_all(100756, 0)}")

    val inputs = get_inputs()
    val res = inputs.map{ v => get_fule_all(v.toLong, 0) }
        .foldLeft(0L)((acc,v) => acc + v) 
    println(res)
}