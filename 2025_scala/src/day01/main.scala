package day01

import io.Source

def load_file(): List[Int] = {
    val stream = classOf[input.LoaderObj.type].getResourceAsStream("input01.txt")
    val lines = Source.fromInputStream(stream).getLines()
    lines.map{ x => 
        val g = if x.head == 'L' then -1 else 1 
        g * x.tail.toInt
    }.toList
}

@main def part1(): Unit = {
    val data = load_file()
    var pointer = 50
    var res = 0
    for i <- data do {
        pointer += i
        pointer = pointer % 100
        if pointer < 0 then pointer = 100 + pointer
        if pointer == 0 then {
            res += 1
        }
    }
    println(res)
}

import scala.math

@main def part2(): Unit = {
    val data = load_file()

    def mod2(n: Int, modulo: Int): Int = {
        val res = n % modulo
        res + (if res < 0 then modulo else 0)
    }

    def loop(data: List[Int], pointer: Int, started_zero: Boolean,acc: Long): Long = {
        data match {
            case h::t =>
                val npoint = mod2((pointer + h), 100)
                val click_to_zero = 
                    if h < 0 then
                        if pointer == 0 then 100 else pointer
                    else 100 - pointer
                val round_trips = (math.abs(h) - click_to_zero) / 100
                val pass_zero_atleast_once = math.abs(h) >= click_to_zero 
                val npass = acc + (if pass_zero_atleast_once then round_trips + 1 else 0)
                loop(t, npoint, pass_zero_atleast_once, npass)
            case Nil => acc                    
        }
    }

    println(loop(data, 50, false, 0))
}