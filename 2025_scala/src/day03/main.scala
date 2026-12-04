package day03

import scala.util.boundary as bk

def load_data(): List[String] = {
  val istm = classOf[input.LoaderObj.type].getResourceAsStream("input03.txt")
  scala.io.Source.fromInputStream(istm).getLines().toList
}

def get_max_2_vals(s: String): Int = {
  var mv = s.head.asDigit * 10 + s(1).asDigit

  for p1 <- 0 until s.length - 1 do
    bk { ot ?=>
      {
        for p2 <- p1 + 1 until s.length do {

          val mv1 = s(p1).asDigit
          val f1 = s(p1).asDigit
          if mv1 > f1 then {
            // no need to check
            bk.break()(using ot)
          }
          val f2 = s(p2).asDigit
          val v = f1 * 10 + f2
          if v > mv then mv = v
        }
      }
    }
  mv
}

def get_max_values(s: String, remaining: Int): String = {
  val r = 0 until s.length - remaining + 1
  val max_idx = r.maxBy(i => s.charAt(i))
  val rest =
    if remaining > 1 then
      get_max_values(s.substring(max_idx + 1), remaining - 1)
    else ""
  s"${s.charAt(max_idx)}$rest"
}

@main def day03_solve(): Unit = {
  val data = load_data()

  ox.supervised {
    // part 1
    ox.forkUser {
      val part1 = data.foldLeft(0) { (acc, item) => acc + get_max_2_vals(item) }
      println(s"part1: $part1")
    }

    ox.forkUser {
      val part2 = data.foldLeft(0L) { (acc, item) =>
        val g = get_max_values(item, 12)
        acc + g.toLong
      }
      println(s"part2: $part2")
    }
  }
}
