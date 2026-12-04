import scala.collection.mutable as mut

@main def solve_part2(): Unit = {
  val n = 3004953
  val circle = mut.ArrayDeque.empty[Int]
  circle.addAll((1 to n).toList)

  while circle.length > 1 do {
    val size = circle.length
    circle.prepend(circle.removeLast())
    circle.removeHead()
    if size % 2 == 1 then circle.prepend(circle.removeLast())

  }
  println(circle.head)
}
