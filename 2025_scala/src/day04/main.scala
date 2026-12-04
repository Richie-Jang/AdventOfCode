package day04

import ox.*

val test_input = """..@@.@@@@.
@@@.@.@.@@
@@@@@.@.@@
@.@@@@..@.
@@.@@@@.@@
.@@@@@@@.@
.@.@.@.@@@
@.@@@.@@@@
.@@@@@@@@.
@.@.@@@.@.""".stripMargin

val dirs =
  List((0, 1), (1, 0), (0, -1), (-1, 0), (1, 1), (1, -1), (-1, 1), (-1, -1))

def get_neighbors(
    x: Int,
    y: Int,
    lx: Int,
    ly: Int
): List[(Int, Int)] =
  dirs.view
    .map { (dx, dy) => (x + dx, y + dy) }
    .filter { (dx, dy) =>
      dx >= 0 && dx < lx && dy >= 0 && dy < ly
    }
    .toList

def make_grid: Array[Array[Char]] = {
  val istrm = classOf[input.LoaderObj.type].getResourceAsStream("input04.txt")
  val src = scala.io.Source.fromInputStream(istrm)
  src.getLines().map { a => a.trim.pipe(_.toCharArray()) }.toArray
}

def make_test_grid: Array[Array[Char]] = {
  test_input.split("\n").map { a => a.trim.pipe(_.toCharArray()) }.toArray
}

def part1(is_test: Boolean): Unit = supervised {
  val grid = if is_test then make_test_grid else make_grid
  val lx = grid.head.length
  val ly = grid.length
  var res = 0
  for
    y <- 0 until ly
    x <- 0 until lx
  do {
    val nexts = get_neighbors(x, y, lx, ly)
    val count = nexts.count { (nx, ny) => grid(ny)(nx) == '@' }
    if count < 4 && grid(y)(x) == '@' then res += 1
  }
  println(s"part1: $res")
}

def part2(is_test: Boolean): Unit = supervised {
  val grid = if is_test then make_test_grid else make_grid
  val lx = grid.head.length
  val ly = grid.length
  var res = 0
  var checked = true
  while checked do {
    checked = false
    for
      y <- 0 until ly
      x <- 0 until lx
    do {
      val nexts = get_neighbors(x, y, lx, ly)
      val count = nexts.count { (nx, ny) => grid(ny)(nx) == '@' }
      if count < 4 && grid(y)(x) == '@' then {
        res += 1
        checked = true
        grid(y)(x) = '.'
      }
    }
  }
  println(s"part2: $res")
}

@main def day04_solve(): Unit = {
  part1(false)
  part2(false)
}
