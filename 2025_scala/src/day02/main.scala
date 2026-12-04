package day02

case class RangeLong(starter: Long, ender: Long)

def load_data(): List[RangeLong] = {
  val istm = classOf[input.LoaderObj.type].getResourceAsStream("input02.txt")
  scala.io.Source.fromInputStream(istm).getLines().flatMap{ a =>
    a.split(',').map{ case s"$a1-$a2" => RangeLong(a1.toLong, a2.toLong)}
  }.toList
}

def invalid_part1(l: Long): Boolean = {
  val r = """(\d+)\1""".r
  r.matches(l.toString)
}

def range_invalid_acc(r: RangeLong, fnc: Long => Boolean): Long = {
  var res = 0L
  var cur = r.starter
  while cur <= r.ender do {
    if fnc(cur) then res += cur
    cur += 1L
  }
  res
}

def invalid_part2(l: Long): Boolean = {
  val r = """(\d+)\1+""".r
  r.matches(l.toString)
}

@main def solve_day02(): Unit = ox.supervised {
  // part1
  val data = ox.fork {
    load_data()
  }.join()

  val (r1, r2) = ox.par(
      data.foldLeft(0L) { (a, b) => range_invalid_acc(b, invalid_part1) + a },
      data.foldLeft(0L) { (a, b) => range_invalid_acc(b, invalid_part2) + a }
  )

  println(s"part1: $r1")
  println(s"part2: $r2")
}